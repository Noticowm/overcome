# Save this script as UTF-8. Run in RStudio with Source.
# install.packages(c("readxl", "writexl", "car", "detectseparation"))

folder <- "C:/Users/rgdti/OneDrive - INS - Instituto Nacional de Saúde/INS/Artigos/Escrita/Inovação digital (Chibuto)/Overcome"
input <- file.path(folder, "Data.xlsx")
output <- file.path(folder, "Logistic_regression_results")
packages <- c("readxl", "writexl", "car", "detectseparation")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these packages first: ", paste(missing, collapse = ", "))
if (!file.exists(input)) stop("Workbook not found: ", input)
raw <- readxl::read_excel(input, sheet = "base")

outcomes <- c(Diarrhea = "q2_2_1_Diarreia", Malaria = "q2_2_6_Malária")
sources <- c(Cyclones = "q1_1_8_Ciclones/ ventos e chuvas fortes",
             Droughts = "q1_1_5_Secas", Age_group = "faixa_etaria",
             Sex = "Sexo", Education = "Nível de Escolardade",
             Administrative_post = "Posto_administrativo")
required <- c(outcomes, sources)
absent <- setdiff(required, names(raw))
if (length(absent)) stop("Missing columns: ", paste(absent, collapse = ", "))

clean <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & x == ""] <- NA_character_
  x
}
binary <- function(x, column) {
  x <- tolower(iconv(clean(x), to = "ASCII//TRANSLIT", sub = "?"))
  yes <- c("1", "sim", "yes", "true")
  no <- c("0", "nao", "no", "false")
  unknown <- setdiff(unique(x[!is.na(x)]), c(yes, no))
  if (length(unknown)) stop("Review binary coding for ", column, ": ",
                            paste(unknown, collapse = ", "))
  ifelse(is.na(x), NA_integer_, as.integer(x %in% yes))
}

predictors <- as.data.frame(lapply(sources, function(column) clean(raw[[column]])))
for (v in c("Cyclones", "Droughts")) {
  predictors[[v]] <- factor(binary(raw[[sources[[v]]]], sources[[v]]),
                            levels = 0:1, labels = c("No", "Yes"))
}
controls <- setdiff(names(sources), c("Cyclones", "Droughts"))
for (v in controls) predictors[[v]] <- factor(predictors[[v]])
# Optional reference overrides. NULL uses the first observed factor level.
references <- list(Age_group = NULL, Sex = NULL, Education = NULL,
                   Administrative_post = NULL)

fit_logistic <- function(formula, data) {
  design <- model.matrix(formula, data)
  if (qr(design)$rank < ncol(design)) {
    stop("Rank-deficient design: ", paste(deparse(formula), collapse = " "))
  }
  sep <- glm(formula, data = data, family = binomial(),
             method = detectseparation::detect_separation)
  separated <- any(is.infinite(coef(sep)))
  warnings <- character()
  fit <- withCallingHandlers(
    glm(formula, data = data, family = binomial()),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(fit = fit, separated = separated, warnings = paste(unique(warnings), collapse = " | "),
       reliable = !separated && fit$converged && !fit$boundary && !length(warnings))
}

extract_or <- function(result, variable) {
  fit <- result$fit
  term <- match(variable, attr(terms(fit), "term.labels"))
  design <- model.matrix(fit)
  keys <- colnames(design)[attr(design, "assign") == term]
  estimates <- summary(fit)$coefficients[keys, , drop = FALSE]
  beta <- estimates[, 1]
  se <- estimates[, 2]
  values <- data.frame(OR = exp(beta), Lower_95_CI = exp(beta - qnorm(.975) * se),
                       Upper_95_CI = exp(beta + qnorm(.975) * se),
                       P_value = estimates[, 4], row.names = NULL)
  if (!result$reliable) values[] <- NA_real_
  rbind(data.frame(OR = 1, Lower_95_CI = NA_real_, Upper_95_CI = NA_real_,
                   P_value = NA_real_), values)
}

draw_diagnostics <- function(path, diagnostic, calibration, disease) {
  png(path, width = 2400, height = 1800, res = 250)
  on.exit(dev.off())
  par(mfrow = c(2, 2), mar = c(4.3, 4.5, 3, 1), oma = c(0, 0, 2, 0))
  with(diagnostic, {
    plot(Predicted_probability, Standardized_deviance, pch = 19, col = "#2D6488",
         xlab = "Predicted probability", ylab = "Standardized deviance residual",
         main = "Residuals versus fitted values")
    abline(h = 0, lty = 2)
    plot(Excel_row, Cooks_distance, type = "h", col = "#2D6488",
         xlab = "Excel row", ylab = "Cook's distance", main = "Influence")
    abline(h = 4 / nrow(diagnostic), lty = 2)
    plot(Leverage, Standardized_deviance, pch = 19, col = "#2D6488",
         xlab = "Leverage", ylab = "Standardized deviance residual",
         main = "Residuals versus leverage")
    abline(h = c(-2, 2), lty = 2)
  })
  with(calibration, {
    plot(Mean_predicted, Observed_proportion, xlim = c(0, 1), ylim = c(0, 1),
         pch = 19, col = "#2D6488", cex = 0.7 + sqrt(N / max(N)),
         xlab = "Mean predicted probability", ylab = "Observed proportion",
         main = "Apparent calibration")
    abline(0, 1, lty = 2)
  })
  mtext(disease, outer = TRUE, font = 2)
}

dir.create(output, recursive = TRUE, showWarnings = FALSE)
tables <- list()
for (disease in names(outcomes)) {
  model_data <- cbind(Outcome = binary(raw[[outcomes[[disease]]]], outcomes[[disease]]),
                      predictors)
  keep <- complete.cases(model_data)
  data <- droplevels(model_data[keep, , drop = FALSE])
  for (v in names(references)) {
    if (!is.null(references[[v]])) data[[v]] <- relevel(data[[v]], ref = references[[v]])
  }
  if (length(unique(data$Outcome)) != 2L) stop(disease, ": both outcome levels are required.")
  constant <- names(sources)[vapply(data[names(sources)], nlevels, integer(1)) < 2L]
  if (length(constant)) stop(disease, ": predictors with fewer than two levels: ",
                             paste(constant, collapse = ", "))

  adjusted <- fit_logistic(reformulate(names(sources), "Outcome"), data)
  fit <- adjusted$fit
  crude <- lapply(setNames(names(sources), names(sources)), function(v) {
    fit_logistic(reformulate(v, "Outcome"), data)
  })
  tables[[disease]] <- do.call(rbind, lapply(names(sources), function(v) {
    u <- extract_or(crude[[v]], v)
    a <- extract_or(adjusted, v)
    names(u) <- paste0("Crude_", names(u))
    names(a) <- paste0("Adjusted_", names(a))
    data.frame(Outcome = disease, Predictor = gsub("_", " ", v),
               Level = levels(data[[v]]), Reference = seq_len(nrow(u)) == 1L,
               N = nrow(data), u, a)
  }))

  all_models <- c(list(Adjusted = adjusted), crude)
  status <- do.call(rbind, lapply(names(all_models), function(model) {
    result <- all_models[[model]]
    data.frame(Model = model, Converged = result$fit$converged,
               Separation = result$separated, Boundary = result$fit$boundary,
               Wald_results_reported = result$reliable, Warnings = result$warnings)
  }))
  n <- nrow(data)
  events <- sum(data$Outcome)
  fit_summary <- data.frame(Total = nrow(raw), Included = n, Excluded = sum(!keep),
                            Events = events, Non_events = n - events,
                            Slope_parameters = fit$rank - 1L,
                            Smaller_class_per_parameter = min(events, n - events) / (fit$rank - 1L),
                            AIC = if (adjusted$reliable) AIC(fit) else NA_real_,
                            BIC = if (adjusted$reliable) BIC(fit) else NA_real_)
  assumptions <- data.frame(
    Check = c("Binary outcome", "Independent observations", "Linearity in the logit",
              "Collinearity", "Separation", "Influence and calibration"),
    Assessment = c("Both levels present: 0 = No, 1 = Yes",
                   "Verify one independent observation per sampling unit and review survey clustering",
                   "Not applicable: all predictors are categorical",
                   "See adjusted GVIF when the adjusted fit is usable",
                   "See Model_status",
                   "See diagnostics when the adjusted fit is usable"))
  cells <- do.call(rbind, lapply(names(sources), function(v) {
    counts <- table(data[[v]], factor(data$Outcome, levels = 0:1))
    data.frame(Predictor = v, Level = rownames(counts), Non_events = counts[, 1],
               Events = counts[, 2], row.names = NULL)
  }))
  sheets <- list(Sample_and_fit = fit_summary, Assumptions = assumptions,
                 Model_status = status, Outcome_counts = cells)
  if (adjusted$reliable) {
    gvif <- car::vif(fit)
    if (is.null(dim(gvif))) {
      gvif <- cbind(GVIF = gvif, Df = 1, Adjusted_GVIF = sqrt(gvif))
    }
    sheets$Collinearity <- data.frame(Predictor = rownames(gvif), GVIF = gvif[, 1],
                                      Df = gvif[, 2], Adjusted_GVIF = gvif[, 3],
                                      row.names = NULL)
    probability <- fitted(fit)
    residual <- rstandard(fit, type = "deviance")
    leverage <- hatvalues(fit)
    cook <- cooks.distance(fit)
    diagnostic <- data.frame(Excel_row = which(keep) + 1L, Observed = data$Outcome,
                             Predicted_probability = probability,
                             Standardized_deviance = residual, Leverage = leverage,
                             Cooks_distance = cook,
                             Large_residual = abs(residual) > 2,
                             High_leverage = leverage > 2 * fit$rank / n,
                             High_Cook = cook > 4 / n)
    breaks <- unique(quantile(probability, seq(0, 1, by = .1), names = FALSE))
    group <- if (length(breaks) > 1L) {
      cut(probability, breaks, include.lowest = TRUE, labels = FALSE)
    } else rep(1L, n)
    calibration <- do.call(rbind, lapply(sort(unique(group)), function(g) {
      idx <- group == g
      data.frame(Group = g, N = sum(idx), Mean_predicted = mean(probability[idx]),
                 Observed_proportion = mean(data$Outcome[idx]))
    }))
    sheets$Apparent_calibration <- calibration
    sheets$Influence <- diagnostic[order(cook, decreasing = TRUE, na.last = TRUE), ]
    sheets$Sample_and_fit$Apparent_Brier <- mean((data$Outcome - probability)^2)
    draw_diagnostics(file.path(output, paste0(disease, "_Diagnostics.png")),
                     diagnostic, calibration, disease)
  }
  writexl::write_xlsx(sheets, file.path(output, paste0(disease, "_Diagnostics.xlsx")))
}

combined <- do.call(rbind, tables)
print(combined, row.names = FALSE)
writexl::write_xlsx(list(Crude_and_adjusted_OR = combined),
                    file.path(output, "Logistic_regression_OR.xlsx"))
message("Results saved in: ", output)
