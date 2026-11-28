setwd("C:/Users/rgdti/OneDrive - INS - Instituto Nacional de Saúde/INS/Artigos/Escrita/Inovação digital (Chibuto)/Overcome")
rm(list = ls())


library(readxl)
Data <- read_excel("Data.xlsx", sheet = "base")
#View(Data)
library(tidyverse)
library(gtsummary)
table(Data$Posto_administrativo)

tal=as.numeric(Data$q5_8_total)
summary(tal)
table(tal)
round(100*prop.table(table(tal)),0)
# Secção 0 ----

length(Data$faixa_etaria)
round(100*prop.table(table(Data$Sexo)),0)

# Secção 1 ----
## Tabela de grafico 1 ----


Data %>% 
  dplyr::select(q1_1_1_Inundações_fluviais, `q1_1_2_Cheias no campo`, 
                `q1_1_3_Inundações urbanas /cheias nas cidades`,
                `q1_1_4_Inundações costeiras/maré-alta`,
                q1_1_5_Secas,q1_1_6_Mau_tempo,
                `q1_1_7_Incêndios /queimadas no  mato`,
                `q1_1_8_Ciclones/ ventos e chuvas fortes`,
                `q1_1_9_Ondas de calor/forte calor`) %>% 
  tbl_summary()


# tabela 1:
# Eventos vs PA
Data %>% 
  dplyr::select(q1_1_1_Inundações_fluviais, `q1_1_2_Cheias no campo`, 
                `q1_1_3_Inundações urbanas /cheias nas cidades`,
                `q1_1_4_Inundações costeiras/maré-alta`,
                q1_1_5_Secas,q1_1_6_Mau_tempo,
                `q1_1_7_Incêndios /queimadas no  mato`,
                `q1_1_8_Ciclones/ ventos e chuvas fortes`,
                `q1_1_9_Ondas de calor/forte calor`,Posto_administrativo) %>% 
  tbl_summary(by=Posto_administrativo)%>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))

#tabela 2:
Data %>% 
  dplyr::select(q1_1_1_Inundações_fluviais, `q1_1_2_Cheias no campo`, 
                `q1_1_3_Inundações urbanas /cheias nas cidades`,
                `q1_1_4_Inundações costeiras/maré-alta`,
                q1_1_5_Secas,q1_1_6_Mau_tempo,
                `q1_1_7_Incêndios /queimadas no  mato`,
                `q1_1_8_Ciclones/ ventos e chuvas fortes`,
                `q1_1_9_Ondas de calor/forte calor`, q1_2) %>% 
  tbl_summary(by=q1_2)%>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))

# tabela 3 
# infra estrutura
Data %>% 
  dplyr::select(q2_1_1_Destruição_de_Propriedades,	q2_1_2_Destruição_de_infraestruturas,
                q2_1_3_Destruição_de_culturas,Posto_administrativo) %>% 
  tbl_summary(by=Posto_administrativo)%>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))

# agua
Data %>% 
  dplyr::select(q2_1_Exstencia_de_Agua_potavel	,q2_1_Parou_o_abastecimento_agua,
                Posto_administrativo) %>% 
  tbl_summary(by=Posto_administrativo)%>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))

# saude
Data %>% 
  dplyr::select(q2_1_ss_option1,	q2_1_ss_option2,	q2_1_ss_option3,	q2_1_ss_option4,Posto_administrativo) %>% 
  tbl_summary(by=Posto_administrativo)%>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))








# mapas de risco
# Pacotes
library(sf)
library(dplyr)
library(ggplot2)
library(sp)
library(gstat)
library(raster)

# Pasta que contém o shapefile — ajuste ao seu computador

# Limites dos postos administrativos de Chibuto
B_utm <- read_sf("moz_admbnda_adm3_ine_20190607.shp") %>%
  filter(ADM2_PT == "Chibuto") %>%
  st_transform(32736)

# Níveis de risco originais: 1 = muito baixo; 5 = muito alto
riscos <- data.frame(
  ADM3_PT = c(
    "Chibuto", "Alto Changane", "Chaimite",
    "Changanine", "Godide", "Malehice"
  ),
  malaria = c(5, 5, 3, 2, 1, 4),
  diarreia = c(5, 5, 4, 3, 1, 2)
)

B_utm <- left_join(B_utm, riscos, by = "ADM3_PT")

if (anyNA(B_utm$malaria) || anyNA(B_utm$diarreia)) {
  stop("Existem postos administrativos sem nível de risco. Verifique ADM3_PT.")
}

# Grelha de interpolação
B_sp <- as(B_utm, "Spatial")

grid <- spsample(B_sp, type = "regular", n = 2500)
gridded(grid) <- TRUE
proj4string(grid) <- proj4string(B_sp)

# Modelo usado nos gráficos originais
modelo <- vgm(
  psill = 1,
  model = "Sph",
  range = 20000,
  nugget = 0.1
)

# Função para produzir cada mapa
criar_mapa <- function(variavel, titulo) {
  
  pontos <- B_utm
  pontos$risco_num <- pontos[[variavel]]
  pontos_sp <- as(st_centroid(pontos), "Spatial")
  
  krig <- krige(
    risco_num ~ 1,
    locations = pontos_sp,
    newdata = grid,
    model = modelo
  )
  
  # Recortar a superfície aos limites de Chibuto
  r <- raster::mask(
    raster::raster(krig["var1.pred"]),
    B_sp
  )
  
  dados <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(dados) <- c("x", "y", "predicao")
  
  # Cinco classes com intervalos iguais
  limites <- seq(
    min(dados$predicao),
    max(dados$predicao),
    length.out = 6
  )
  
  dados$Risk <- cut(
    dados$predicao,
    breaks = limites,
    labels = c("Very Low", "Low", "Moderate", "High", "Very High"),
    include.lowest = TRUE,
    ordered_result = TRUE
  )
  
  ggplot() +
    geom_raster(
      data = dados,
      aes(x = x, y = y, fill = Risk)
    ) +
    geom_sf(
      data = B_utm,
      fill = NA,
      color = "black",
      linewidth = 0.8
    ) +
    scale_fill_manual(
      values = c(
        "Very Low"  = "#2c7bb6",
        "Low"       = "#abd9e9",
        "Moderate"  = "#ffffbf",
        "High"      = "#fdae61",
        "Very High" = "#d7191c"
      ),
      drop = FALSE
    ) +
    coord_sf(crs = st_crs(B_utm)) +
    labs(
      title = titulo,
      fill = "Risk Level",
      x = "Easting",
      y = "Northing"
    ) +
    theme_minimal()
}

# Apenas os dois gráficos finais
mapa_malaria  <- criar_mapa("malaria", "Malaria Risk")
mapa_diarreia <- criar_mapa("diarreia", "Diarrhea Risk")

print(mapa_malaria)
print(mapa_diarreia)





# 1. PACOTES -------------------------------------------------
library(readxl)
library(dplyr)
library(tidyr)
library(lubridate)
library(mgcv)
library(ggplot2)
library(gt)

# 2. IMPORTAR E PREPARAR --------------------------------------
ficheiro <- paste0(
  "C:/Users/rgdti/Downloads/Osvaldo/",
  "Dados_FINAC_2017_2025_limpa28082025.xlsx"
)
if (!file.exists(ficheiro)) ficheiro <- file.choose()

dados <- read_excel(ficheiro, sheet = "Sheet1") %>%
  filter(tolower(trimws(as.character(Distrito))) == "chibuto")

if (nrow(dados) < 4) stop("Dados insuficientes para Chibuto.")

if (inherits(dados$data_inicio, "POSIXt")) {
  dados$data_inicio <- as.Date(dados$data_inicio)
} else if (is.numeric(dados$data_inicio)) {
  dados$data_inicio <- as.Date(dados$data_inicio, origin = "1899-12-30")
} else if (!inherits(dados$data_inicio, "Date")) {
  dados$data_inicio <- as.Date(parse_date_time(
    dados$data_inicio, orders = c("ymd", "dmy", "mdy"), quiet = TRUE
  ))
}

dados <- arrange(dados, data_inicio)

if (anyNA(dados$data_inicio)) stop("Existem datas inválidas.")
if (anyDuplicated(dados$data_inicio)) stop("Existem semanas duplicadas.")

calendario <- tibble(
  data_inicio = seq(
    min(dados$data_inicio), max(dados$data_inicio), by = "7 days"
  )
)
if (!all(dados$data_inicio %in% calendario$data_inicio)) {
  stop("As datas não seguem intervalos de 7 dias.")
}

dados <- calendario %>%
  left_join(dados, by = "data_inicio") %>%
  mutate(
    diarreia_menos5 = diarreia_0_4,
    diarreia_5mais = diarreia_5_14 + diarreia_15mais,
    malaria_menos5 = malaria_0_4,
    semana_SPI = pmin(isoweek(data_inicio), 52),
    tempo = as.numeric(data_inicio - min(data_inicio)) / 7,
    fase_ano = (yday(data_inicio) - 0.5) /
      ifelse(leap_year(data_inicio), 366, 365),
    treino = row_number() <= floor(0.8 * n())
  )

# 3. CALCULAR SPI ---------------------------------------------
dados$chuva4 <- vapply(seq_len(nrow(dados)), function(i) {
  if (i < 4) return(NA_real_)
  chuva <- dados$tp[(i - 3):i]
  if (all(is.finite(chuva))) sum(chuva) else NA_real_
}, numeric(1))

# SPI semanal exploratório; calibração apenas nos primeiros 80%
dados$SPI <- NA_real_

for (s in 1:52) {
  distancia <- abs(dados$semana_SPI - s)
  distancia <- pmin(distancia, 52 - distancia)
  
  referencia <- dados$chuva4[
    dados$treino & distancia <= 2 & is.finite(dados$chuva4)
  ]
  positivos <- referencia[referencia > 0]
  if (length(positivos) < 10) next
  
  media <- mean(positivos)
  variancia <- var(positivos)
  if (!is.finite(variancia) || variancia <= 0) next
  
  pos <- which(dados$semana_SPI == s & is.finite(dados$chuva4))
  p_zero <- mean(referencia == 0)
  
  prob <- p_zero + (1 - p_zero) * pgamma(
    dados$chuva4[pos],
    shape = media^2 / variancia,
    scale = variancia / media
  )
  dados$SPI[pos] <- qnorm(pmin(pmax(prob, 1e-6), 1 - 1e-6))
}

if (sum(is.finite(dados$SPI)) < 100) {
  stop("Dados insuficientes para calcular o SPI.")
}

lags <- paste0("SPI_lag", 0:12)
for (k in 0:12) {
  dados[[lags[k + 1]]] <- dplyr::lag(dados$SPI, k)
}

series <- tibble(
  desfecho = c(
    "diarreia_menos5", "diarreia_5mais",
    "malaria_menos5", "malaria_5mais"
  ),
  Disease = rep(c("Diarrhoea", "Malaria"), each = 2),
  Age_group = rep(c("<5 years", "≥5 years"), 2)
)

# 4. CORRELAÇÃO, IC E EFEITO -----------------------------------
set.seed(2026)
B <- 2000L
bloco <- 8L

spearman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  if (length(x) < 10 || length(unique(x)) < 2 ||
      length(unique(y)) < 2) return(NA_real_)
  unname(cor(x, y, method = "spearman"))
}

resultados <- list()

for (j in seq_len(nrow(series))) {
  tabela <- dados
  tabela$casos <- tabela[[series$desfecho[j]]]
  
  # Mesmas semanas para todos os modelos de efeito
  treino <- tabela[
    tabela$treino &
      complete.cases(tabela[, c("casos", "tempo", "fase_ano", lags)]),
  ]
  
  if (nrow(treino) < 100) {
    stop("Treino insuficiente: ", series$desfecho[j])
  }
  if (any(!is.finite(treino$casos)) ||
      any(treino$casos < 0) ||
      any(abs(treino$casos - round(treino$casos)) > 1e-6)) {
    stop("Contagens inválidas: ", series$desfecho[j])
  }
  
  for (k in 0:12) {
    x <- tabela[[lags[k + 1]]]
    y <- tabela$casos
    rho <- spearman(x, y)
    p <- NA_real_
    ic <- c(NA_real_, NA_real_)
    
    if (is.finite(rho)) {
      ok <- is.finite(x) & is.finite(y)
      p <- cor.test(
        x[ok], y[ok], method = "spearman", exact = FALSE
      )$p.value
      
      # Bootstrap em blocos, preservando as posições das semanas
      n <- length(x)
      if (n > bloco) {
        boot <- replicate(B, {
          inicios <- sample.int(
            n - bloco + 1L, ceiling(n / bloco), replace = TRUE
          )
          indices <- unlist(lapply(
            inicios, function(i) seq.int(i, length.out = bloco)
          ), use.names = FALSE)[seq_len(n)]
          spearman(x[indices], y[indices])
        })
        
        if (sum(is.finite(boot)) >= 0.9 * B) {
          ic <- quantile(
            boot, c(0.025, 0.975), na.rm = TRUE, names = FALSE
          )
        } else {
          warning("IC indisponível: ", series$desfecho[j], ", lag ", k)
        }
      }
    }
    
    treino$spi <- treino[[lags[k + 1]]]
    modelo <- gam(
      casos ~ spi +
        s(fase_ano, bs = "cc", k = 10) +
        s(tempo, bs = "tp", k = 8),
      family = nb(link = "log"),
      data = treino,
      method = "ML",
      knots = list(fase_ano = c(0, 1))
    )
    
    if (!isTRUE(modelo$converged)) {
      stop("Modelo sem convergência: ", series$desfecho[j], ", lag ", k)
    }
    
    coeficientes <- summary(modelo)$p.table
    beta <- coeficientes["spi", 1]
    erro <- coeficientes["spi", 2]
    
    resultados[[length(resultados) + 1L]] <- tibble(
      Disease = series$Disease[j],
      Age_group = series$Age_group[j],
      Lag = k,
      rho = rho,
      rho_lower = ic[1],
      rho_upper = ic[2],
      P_value = p,
      CR = exp(beta),
      CR_lower = exp(beta - 1.96 * erro),
      CR_upper = exp(beta + 1.96 * erro)
    )
  }
}

resultados <- bind_rows(resultados) %>%
  mutate(
    Disease = factor(Disease, levels = c("Diarrhoea", "Malaria")),
    Age_group = factor(Age_group, levels = c("<5 years", "≥5 years"))
  ) %>%
  arrange(Disease, Age_group, Lag)

cores <- c("Diarrhoea" = "#0072B2", "Malaria" = "#D55E00")

# 5. GRÁFICO DE CORRELAÇÃO ------------------------------------
grafico_correlacao <- ggplot(
  resultados, aes(Lag, rho, colour = Disease, group = Disease)
) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey50") +
  geom_ribbon(
    aes(ymin = rho_lower, ymax = rho_upper, fill = Disease),
    alpha = 0.15, colour = NA, show.legend = FALSE, na.rm = TRUE
  ) +
  geom_line(aes(linetype = Disease), linewidth = 0.75, na.rm = TRUE) +
  geom_point(aes(shape = Disease), size = 2.5, na.rm = TRUE) +
  facet_wrap(~ Age_group, ncol = 2) +
  scale_colour_manual(values = cores) +
  scale_fill_manual(values = cores) +
  scale_shape_manual(values = c("Diarrhoea" = 18, "Malaria" = 16)) +
  scale_linetype_manual(
    values = c("Diarrhoea" = "solid", "Malaria" = "dashed")
  ) +
  scale_x_continuous(breaks = 0:12) +
  labs(
    x = "Lag (weeks)",
    y = expression("Spearman correlation (" * rho * ")"),
    colour = NULL, shape = NULL, linetype = NULL,
    caption = "Shading: pointwise 95% block-bootstrap confidence intervals."
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

# 6. GRÁFICO DE EFEITO ----------------------------------------
grafico_efeito <- ggplot(
  resultados,
  aes(Lag, CR, ymin = CR_lower, ymax = CR_upper, colour = Disease)
) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(linewidth = 0.4) +
  facet_grid(Disease ~ Age_group) +
  scale_colour_manual(values = cores) +
  scale_x_continuous(breaks = 0:12) +
  scale_y_log10() +
  labs(
    x = "Lag (weeks)",
    y = "Expected case count ratio per 1-unit SPI increase (95% CI)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold")
  )

# 7. TABELA DOS P-VALORES DE SPEARMAN ---------------------------
tabela_p <- resultados %>%
  transmute(
    Lag,
    Series = paste(Disease, Age_group, sep = " | "),
    P_value
  ) %>%
  pivot_wider(names_from = Series, values_from = P_value) %>%
  arrange(Lag) %>%
  gt() %>%
  tab_header(title = "Spearman correlation: p-values by lag") %>%
  cols_label(Lag = "Lag (weeks)") %>%
  fmt(
    columns = -Lag,
    fns = function(x) {
      ifelse(
        is.na(x), "—",
        ifelse(x < 0.001, "<0.001", sprintf("%.3f", x))
      )
    }
  ) %>%
  tab_source_note(
    source_note = paste(
      "Nominal Spearman p-values;",
      "not adjusted for serial dependence or multiple testing."
    )
  )

# APENAS DOIS GRÁFICOS E UMA TABELA ----------------------------
print(grafico_correlacao)
print(grafico_efeito)
print(tabela_p)





library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Variáveis e respectivos nomes em inglês ------------------------

doencas <- c(
  "q2_2_1_Diarreia"                    = "Diarrhea",
  "q2_2_2_Intoxicação alimentar"       = "Food poisoning",
  "q2_2_3_Cólera"                      = "Cholera",
  "q2_2_4_Hepatite"                    = "Hepatitis",
  "q2_2_5_Febre_tifóide"               = "Typhoid fever",
  "q2_2_6_Malária"                     = "Malaria",
  "q2_2_8_Leptospirose"                = "Leptospirosis",
  "q2_2_9_Febre_de_causa_desconhecida" = "Unknown fever",
  "q2_2_11_Artralgia_ou_dor_na"        = "Arthralgia or back pain",
  "q2_2_12_Dor_Cef"                    = "Headache",
  "q2_2_13_Toss"                       = "Cough",
  "q2_2_14_Covid19"                    = "Covid-19",
  "q2_2_15_TB"                         = "Tuberculosis"
)

eventos <- c(
  "q1_1_1_Inundações_fluviais"                    = "Floods",
  "q1_1_2_Cheias no campo"                        = "Field floods",
  "q1_1_3_Inundações urbanas /cheias nas cidades" = "Urban floods",
  "q1_1_4_Inundações costeiras/maré-alta"         = "Coastal floods",
  "q1_1_5_Secas"                                  = "Droughts",
  "q1_1_6_Mau_tempo"                              = "Storms",
  "q1_1_7_Incêndios /queimadas no  mato"           = "Fire",
  "q1_1_8_Ciclones/ ventos e chuvas fortes"        = "Cyclones",
  "q1_1_9_Ondas de calor/forte calor"              = "Heat waves"
)

# 2. Conferir os nomes das colunas ----------------------------------
# Aceita diferenças de espaços, incluindo o espaço duplo em "no  mato".

normalizar_nome <- function(x) {
  trimws(gsub("\\s+", " ", x))
}

variaveis <- c(names(doencas), names(eventos))

indices <- match(
  normalizar_nome(variaveis),
  normalizar_nome(names(Data))
)

if (anyNA(indices)) {
  stop(
    "Estas variáveis não foram encontradas na base:\n",
    paste(variaveis[is.na(indices)], collapse = "\n")
  )
}

dados <- as.data.frame(Data[, indices, drop = FALSE])
names(dados) <- variaveis

# 3. Converter as respostas para TRUE/FALSE -------------------------
# Valores ausentes continuam ausentes.
# Categorias não reconhecidas geram uma mensagem de erro.

normalizar_resposta <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- chartr("áàâãéêíóôõúüç", "aaaaeeiooouuc", x)
  gsub("\\s+", " ", x)
}

sim_nao <- function(x) {
  
  resposta <- normalizar_resposta(x)
  
  positivos <- c(
    "sim", "yes", "1", "true",
    "intoxicacao alimentar",
    "artralgia ou dor na coluna",
    "cefaleia", "tosse"
  )
  
  negativos <- c("nao", "no", "0", "false")
  
  ausentes <- is.na(resposta) | resposta == ""
  
  desconhecidos <- unique(
    resposta[
      !ausentes &
        !resposta %in% c(positivos, negativos)
    ]
  )
  
  if (length(desconhecidos) > 0) {
    stop(
      "Categorias não reconhecidas: ",
      paste(desconhecidos, collapse = ", "),
      ". Confirme a codificação antes de continuar."
    )
  }
  
  resultado <- resposta %in% positivos
  resultado[ausentes] <- NA
  resultado
}

dados <- dados %>%
  mutate(across(everything(), sim_nao))

# 4. Calcular as frequências directamente da base -------------------
# Conta participantes com evento = Sim E doença = Sim.

base <- bind_rows(
  lapply(names(eventos), function(evento) {
    
    tibble(
      Eventos = unname(eventos[evento]),
      Doenca = unname(doencas),
      freq = vapply(
        names(doencas),
        function(doenca) {
          sum(
            dados[[evento]] & dados[[doenca]],
            na.rm = TRUE
          )
        },
        numeric(1)
      )
    )
  })
) %>%
  mutate(
    Eventos = factor(Eventos, levels = unname(eventos)),
    Doenca = factor(Doenca, levels = unname(doencas))
  ) %>%
  group_by(Eventos) %>%
  mutate(
    total_relatos = sum(freq),
    proporcao = if_else(
      total_relatos > 0,
      freq / total_relatos,
      NA_real_
    )
  ) %>%
  ungroup()

# Consultar as frequências usadas no gráfico
print(base)

library(dplyr)
library(ggplot2)

# Nomes e ordem dos eventos, conforme a imagem
base <- base %>%
  mutate(
    Eventos = dplyr::recode(
      as.character(Eventos),
      "Coastal floods" = "Coastal floods",
      "Cyclones"      = "Cyclones",
      "Droughts"      = "Droughts",
      "Field floods"  = "Field floods",
      "Fire"          = "Wildfires",
      "Floods"        = "River floods",
      "Heat waves"    = "Heatwaves",
      "Storms"        = "Severe weather",
      "Urban floods"  = "Urban floods"
    ),
    Eventos = factor(
      Eventos,
      levels = c(
        "Coastal floods", "Cyclones", "Droughts",
        "Field floods", "Wildfires", "River floods",
        "Heatwaves", "Severe weather", "Urban floods"
      )
    ),
    Doenca = factor(
      as.character(Doenca),
      levels = c(
        "Arthralgia or back pain",
        "Cholera",
        "Cough",
        "Covid-19",
        "Diarrhea",
        "Food poisoning",
        "Headache",
        "Hepatitis",
        "Leptospirosis",
        "Malaria",
        "Tuberculosis",
        "Typhoid fever",
        "Unknown fever"
      )
    )
  )

# Mesmas cores e associação às doenças do gráfico original
minha_paleta <- c(
  "Arthralgia or back pain" = "#1F77B4",
  "Cholera"                = "#FF7F0E",
  "Cough"                  = "#2CA02C",
  "Covid-19"               = "#D62728",
  "Diarrhea"               = "#9467BD",
  "Food poisoning"         = "#8C564B",
  "Headache"               = "#E377C2",
  "Hepatitis"              = "#7F7F7F",
  "Leptospirosis"          = "#BCBD22",
  "Malaria"                = "#17BECF",
  "Tuberculosis"           = "#AEC7E8",
  "Typhoid fever"          = "#FFBB78",
  "Unknown fever"          = "#98DF8A"
)

# Gráfico com o estilo da imagem
grafico <- ggplot(
  base,
  aes(x = Eventos, y = freq, fill = Doenca)
) +
  geom_col(
    position = "fill",
    col = "black",
    alpha = 0.7
  ) +
  scale_fill_manual(
    values = minha_paleta,
    drop = FALSE,
    guide = guide_legend(ncol = 2, nrow = 7)
  ) +
  scale_x_discrete(
    labels = c(
      "Coastal floods" = "Coastal\nfloods",
      "Cyclones"      = "Cyclones",
      "Droughts"      = "Droughts",
      "Field floods"  = "Field\nfloods",
      "Wildfires"     = "Wildfires",
      "River floods"  = "River\nfloods",
      "Heatwaves"     = "Heatwaves",
      "Severe weather" = "Severe\nweather",
      "Urban floods"  = "Urban\nfloods"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.25),
    expand = expansion(mult = c(0, 0.05)),
    labels = scales::percent_format(
      accuracy = 0.1,
      decimal.mark = "."
    )
  ) +
  theme_test() +
  labs(
    x = "Extreme weather event",
    y = NULL,
    fill = "Diseases"
  ) +
  theme(
    legend.position = "right"
  )+scale_fill_manual(
    values = minha_paleta,
    labels = c(
      "Arthralgia or back pain" = "Joint or back pain",
      "Cholera"                = "Cholera",
      "Cough"                  = "Cough",
      "Covid-19"               = "COVID-19",
      "Diarrhea"               = "Diarrhoea",
      "Food poisoning"         = "Food poisoning",
      "Headache"               = "Headache",
      "Hepatitis"              = "Hepatitis",
      "Leptospirosis"          = "Leptospirosis",
      "Malaria"                = "Malaria",
      "Tuberculosis"           = "Tuberculosis",
      "Typhoid fever"          = "Typhoid fever",
      "Unknown fever"          = "Fever of unknown cause"
    ),
    drop = FALSE,
    guide = guide_legend(ncol = 2, nrow = 7)
  )

print(grafico)





library(dplyr)
library(ggplot2)
library(scales)

# 1. Variáveis e nomes dos eventos ----------------------------------

eventos <- c(
  "q1_1_1_Inundações_fluviais" =
    "River floods",
  "q1_1_2_Cheias no campo" =
    "Field floods",
  "q1_1_3_Inundações urbanas /cheias nas cidades" =
    "Urban floods",
  "q1_1_4_Inundações costeiras/maré-alta" =
    "Coastal floods / high tide",
  "q1_1_5_Secas" =
    "Droughts",
  "q1_1_6_Mau_tempo" =
    "Storms",
  "q1_1_7_Incêndios /queimadas no  mato" =
    "Bush/forest fires",
  "q1_1_8_Ciclones/ ventos e chuvas fortes" =
    "Cyclones / strong winds & rain",
  "q1_1_9_Ondas de calor/forte calor" =
    "Heatwaves / extreme heat"
)

servicos <- c(
  "q2_6_cs"        = "Health center",
  "q2_6_hospitais" = "Hospital",
  "q2_6_farmacias" = "Pharmacy",
  "q2_6_medT"      = "Traditional healer"
)

# 2. Localizar colunas, tolerando diferenças de espaços --------------

normalizar_nome <- function(x) {
  trimws(gsub("\\s+", " ", x))
}

variaveis <- c(names(eventos), names(servicos))

indices <- match(
  normalizar_nome(variaveis),
  normalizar_nome(names(Data))
)

if (anyNA(indices)) {
  stop(
    "Variáveis não encontradas na base:\n",
    paste(variaveis[is.na(indices)], collapse = "\n")
  )
}

dados <- as.data.frame(Data[, indices, drop = FALSE])
names(dados) <- variaveis

# 3. Converter respostas -------------------------------------------
# Sim = TRUE; Não/n_o = FALSE; Unknown/NA = ausente.

sim_nao <- function(x) {
  
  resposta <- tolower(trimws(as.character(x)))
  resposta <- chartr(
    "ãáàâéêíóôõúç",
    "aaaaeeiooouc",
    resposta
  )
  
  positivos <- c("sim", "yes", "1", "true")
  negativos <- c("nao", "n_o", "no", "0", "false")
  
  ausentes <- is.na(resposta) |
    resposta %in% c("", "unknown", "na", "n/a")
  
  desconhecidos <- unique(
    resposta[
      !ausentes &
        !resposta %in% c(positivos, negativos)
    ]
  )
  
  if (length(desconhecidos) > 0) {
    stop(
      "Categorias não reconhecidas: ",
      paste(desconhecidos, collapse = ", ")
    )
  }
  
  resultado <- rep(NA, length(resposta))
  resultado[!ausentes & resposta %in% positivos] <- TRUE
  resultado[!ausentes & resposta %in% negativos] <- FALSE
  
  resultado
}

dados <- dados %>%
  mutate(across(everything(), sim_nao))

# 4. Calcular frequências directamente de Data ----------------------
# Conta participantes com evento = Sim E serviço = Sim.

bb <- bind_rows(
  lapply(names(servicos), function(servico) {
    
    tibble(
      access = unname(servicos[servico]),
      events = unname(eventos),
      freq = vapply(
        names(eventos),
        function(evento) {
          sum(
            dados[[evento]] & dados[[servico]],
            na.rm = TRUE
          )
        },
        numeric(1)
      )
    )
  })
)

# 5. Ordenar eventos pela soma das frequências ----------------------

ordem_eventos <- bb %>%
  group_by(events) %>%
  summarise(total = sum(freq), .groups = "drop") %>%
  arrange(desc(total)) %>%
  pull(events)

bb <- bb %>%
  mutate(
    events = factor(events, levels = ordem_eventos),
    access = factor(
      access,
      levels = unname(servicos)
    )
  )

# Eventos sem relatos ficam sem barra, mantendo o nome no eixo
bb_grafico <- bb %>%
  group_by(events) %>%
  filter(sum(freq) > 0) %>%
  ungroup()

if (nrow(bb_grafico) == 0) {
  stop("Não existem cruzamentos positivos entre eventos e serviços.")
}

# 6. Gráfico vertical em tons de cinzento ----------------------------

p_black_vertical_angle <- ggplot(
  bb_grafico,
  aes(x = events, y = freq, fill = access)
) +
  geom_col(
    position = "fill",
    width = 0.85,
    color = "white"
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_fill_grey(
    start = 0.3,
    end = 0.8,
    drop = FALSE
  ) +
  labs(
    x = "Extreme weather events",
    y = "Proportion (%)",
    fill = "Type of health service accessed"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.y = element_text(face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(angle = 20, hjust = 1),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(p_black_vertical_angle)





library(readxl)
Dados1 <- read_excel("OVERCOME_DATA_N.xlsx", 
                     sheet = "Folha1")

library(tidyverse)
library(gtsummary)
# Geral
Dados1 %>% 
  dplyr::select(11:17) %>% 
  tbl_summary()

# Por Posto Admnistrativo
Dados1 %>% 
  dplyr::select(11:17,Posto_administrativo) %>% 
  tbl_summary(by=Posto_administrativo) %>% 
  add_p(pvalue_fun = ~style_pvalue(.x, digits = 3))



Data %>% 
  mutate(NN=case_when(
    `Nível de Escolardade`=="Nenhuma" ~ "None",
    `Nível de Escolardade`=="Nível básico" ~ "Basic",
    `Nível de Escolardade`=="Nível médio" ~ "Middle",
    `Nível de Escolardade`=="Nível primário" ~ "Primary",
    `Nível de Escolardade`=="Nível superior" ~ "Higher",
    
  ),
  Posto_administrativo= ifelse(Posto_administrativo=="Cidade de Chibuto","City of Chibuto",Posto_administrativo),
  NN=factor(NN, levels=c("None","Primary","Basic","Middle","Higher"))) %>% 
  ggplot( aes(x=NN, y=(..count..)/sum(..count..)))+
  geom_bar(fill="skyblue4", col="black")+theme_bw()+
  labs(y=NULL, x = "Education Level")+
  scale_y_continuous(expand = expansion(mult = c(0,0.05)),
                     labels = scales::percent_format(accuracy = 0.1,
                                                     decimal.mark = ","))+
  facet_wrap(~Posto_administrativo)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 0.1,
      decimal.mark = "."
    )
  )

















# ============================================================
# 1. PACOTES
# ============================================================

# Executar apenas se os pacotes não estiverem instalados:
# install.packages(c(
#   "readxl", "dplyr", "tidyr", "ggplot2",
#   "zoo", "SPEI", "patchwork"
# ))

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# ============================================================
# 2. IMPORTAR A BASE
# ============================================================

dados <- readxl::read_excel("Overcome_clima_doenca.xlsx")
dados <- dados %>%
  dplyr::filter(
    tolower(trimws(as.character(Provincia))) == "gaza",
    tolower(trimws(as.character(Distrito))) == "chibuto"
  )
# Manter NA quando todos os valores estiverem ausentes
soma <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

# ============================================================
# 3. AGREGAR OS DADOS POR ANO E SEMANA
# ============================================================

semanal <- dados %>%
  dplyr::group_by(Ano, Semana) %>%
  dplyr::summarise(
    diarreia_menos5 = soma(diarreia_0_4),
    diarreia_mais5  = soma(diarreia_5_14) +
      soma(diarreia_15mais),
    
    malaria_menos5 = soma(malaria_0_4),
    malaria_mais5  = soma(malaria_5mais),
    
    pop_menos5 = soma(Pop_menos_5),
    pop_mais5  = soma(Pop_mais_de_5),
    
    precipitacao = soma(tp),
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(Ano, Semana)

# ============================================================
# 4. CALCULAR SPI — ACUMULAÇÃO DE 4 SEMANAS
# ============================================================

if (any(!is.finite(semanal$precipitacao))) {
  stop("Existem semanas sem precipitação. Verifique a coluna tp.")
}

spi_4 <- SPEI::spi(
  stats::ts(semanal$precipitacao, frequency = 52),
  scale = 4,
  verbose = FALSE
)

semanal$SPI <- as.numeric(spi_4$fitted)

# ============================================================
# 5. CALCULAR INCIDÊNCIAS POR 100.000 HABITANTES
# ============================================================

dados_plot <- semanal %>%
  dplyr::mutate(
    diarreia_menos5 = ifelse(
      pop_menos5 > 0,
      diarreia_menos5 / pop_menos5 * 100000,
      NA_real_
    ),
    diarreia_mais5 = ifelse(
      pop_mais5 > 0,
      diarreia_mais5 / pop_mais5 * 100000,
      NA_real_
    ),
    malaria_menos5 = ifelse(
      pop_menos5 > 0,
      malaria_menos5 / pop_menos5 * 100000,
      NA_real_
    ),
    malaria_mais5 = ifelse(
      pop_mais5 > 0,
      malaria_mais5 / pop_mais5 * 100000,
      NA_real_
    )
  ) %>%
  tidyr::pivot_longer(
    cols = c(
      diarreia_menos5, diarreia_mais5,
      malaria_menos5, malaria_mais5
    ),
    names_to = c("doenca", "grupo"),
    names_sep = "_",
    values_to = "incidencia"
  ) %>%
  dplyr::mutate(
    grupo = factor(
      grupo,
      levels = c("menos5", "mais5"),
      labels = c("<5 years", "≥5 years")
    )
  ) %>%
  dplyr::group_by(doenca, grupo, Ano) %>%
  dplyr::arrange(Semana, .by_group = TRUE) %>%
  dplyr::mutate(
    incidencia_mm4 = zoo::rollapply(
      incidencia,
      width = 4,
      FUN = mean,
      align = "center",
      fill = NA_real_,
      partial = FALSE
    )
  ) %>%
  dplyr::ungroup()

# ============================================================
# 6. FAIXAS E CORES DO SPI
# ============================================================

faixas <- data.frame(
  ymin = c(2, 1.5, 1, -1, -1.5, -2, -Inf),
  ymax = c(Inf, 2, 1.5, 1, -1, -1.5, -2),
  
  classe = c(
    "Extreme humidity",
    "Very humidity",
    "Moderate humidity",
    "Normal",
    "Moderate drought",
    "Severe drought",
    "Extreme drought"
  ),
  
  cor = c(
    "#08519C",
    "#4292C6",
    "#9ECAE1",
    "#D9D9D9",
    "#FB6A4A",
    "#CB181D",
    "#67000D"
  )
)

faixas$classe <- factor(
  faixas$classe,
  levels = faixas$classe
)

# ============================================================
# 7. FUNÇÃO PARA CRIAR CADA GRÁFICO
# ============================================================

criar_grafico <- function(nome_doenca, titulo_eixo) {
  
  df <- dados_plot %>%
    dplyr::filter(
      doenca == nome_doenca,
      Ano %in% 2017:2021
    )
  
  anos <- sort(unique(df$Ano))
  
  if (length(anos) == 0) {
    stop("Não existem dados entre 2017 e 2021.")
  }
  
  paineis <- lapply(anos, function(ano_atual) {
    
    df_ano <- df %>%
      dplyr::filter(Ano == ano_atual)
    
    spi_ano <- semanal %>%
      dplyr::filter(Ano == ano_atual) %>%
      dplyr::arrange(Semana)
    
    inc_validas <- df_ano$incidencia_mm4[
      is.finite(df_ano$incidencia_mm4)
    ]
    
    if (length(inc_validas) == 0) {
      stop(paste("Sem incidências válidas em", ano_atual))
    }
    
    # Limites visuais do SPI, como no modelo
    spi_min <- -2.3
    spi_max <-  2.5
    
    # Escala própria de incidência para cada ano
    inc_max <- max(inc_validas)
    
    if (inc_max <= 0) inc_max <- 1
    
    fator <- (spi_max - spi_min) / inc_max
    
    df_ano <- df_ano %>%
      dplyr::mutate(
        incidencia_scaled =
          incidencia_mm4 * fator + spi_min
      )
    
    ggplot() +
      
      # Fundo com as classes do SPI
      geom_rect(
        data = faixas,
        aes(
          xmin = -Inf,
          xmax = Inf,
          ymin = ymin,
          ymax = ymax,
          fill = classe
        ),
        alpha = 0.95
      ) +
      
      # SPI: linha preta
      geom_line(
        data = spi_ano,
        aes(x = Semana, y = SPI),
        colour = "black",
        linetype = "dotdash",
        linewidth = 0.65,
        na.rm = TRUE
      ) +
      
      # Incidência: linhas por grupo etário
      geom_line(
        data = df_ano,
        aes(
          x = Semana,
          y = incidencia_scaled,
          colour = grupo,
          group = grupo
        ),
        linewidth = 0.9,
        na.rm = TRUE
      ) +
      
      scale_x_continuous(
        breaks = seq(0, 50, 10),
        expand = expansion(mult = c(0.02, 0.02))
      ) +
      
      scale_y_continuous(
        name = NULL,
        breaks = -2:2,
        sec.axis = sec_axis(
          ~ (. - spi_min) / fator,
          name = NULL
        ),
        expand = expansion(mult = 0)
      ) +
      
      scale_colour_manual(
        name = "Age group",
        values = c(
          "<5 years" = "#F8766D",
          "≥5 years" = "#00BFC4"
        ),
        drop = FALSE
      ) +
      
      scale_fill_manual(
        name = "SPI class",
        values = setNames(faixas$cor, faixas$classe),
        drop = FALSE
      ) +
      
      coord_cartesian(
        ylim = c(spi_min, spi_max)
      ) +
      
      labs(
        title = as.character(ano_atual),
        x = NULL
      ) +
      
      guides(
        colour = guide_legend(order = 1),
        fill = guide_legend(order = 2)
      ) +
      
      theme_minimal(base_size = 9) +
      
      theme(
        panel.grid = element_blank(),
        
        plot.title = element_text(
          face = "bold",
          hjust = 0.5,
          size = 10,
          margin = margin(b = 3)
        ),
        
        axis.text = element_text(
          colour = "black",
          size = 8
        ),
        
        legend.title = element_text(size = 10),
        legend.text = element_text(size = 8),
        
        legend.key.height = grid::unit(0.4, "cm"),
        legend.key.width = grid::unit(0.45, "cm"),
        
        plot.margin = margin(4, 5, 4, 5)
      )
  })
  
  # Anos organizados em três colunas
  grelha <- patchwork::wrap_plots(
    paineis,
    ncol = 3,
    guides = "collect"
  ) &
    theme(legend.position = "right")
  
  # Título do eixo esquerdo
  eixo_esquerdo <- patchwork::wrap_elements(
    full = grid::textGrob(
      "SPI (Standardized Precipitation Index)",
      rot = 90,
      gp = grid::gpar(fontsize = 10)
    )
  )
  
  # Título do eixo direito
  eixo_direito <- patchwork::wrap_elements(
    full = grid::textGrob(
      titulo_eixo,
      rot = 270,
      gp = grid::gpar(fontsize = 10)
    )
  )
  
  # Colocar o título direito entre os painéis e a legenda
  grelha <- grelha +
    patchwork::plot_layout(
      guides = "collect"
    )
  
  corpo <- patchwork::wrap_plots(
    eixo_esquerdo,
    grelha,
    eixo_direito,
    nrow = 1,
    widths = c(0.045, 1, 0.045)
  )
  
  eixo_inferior <- patchwork::wrap_elements(
    full = grid::textGrob(
      "Epidemiological week",
      gp = grid::gpar(fontsize = 10)
    )
  )
  
  patchwork::wrap_plots(
    corpo,
    eixo_inferior,
    ncol = 1,
    heights = c(1, 0.05)
  )
}

# ============================================================
# 8. CRIAR OS DOIS GRÁFICOS
# ============================================================

grafico_diarreia <- criar_grafico(
  "diarreia",
  "Diarrhea incidence (per 100,000)"
)

grafico_malaria <- criar_grafico(
  "malaria",
  "Malaria incidence (per 100,000)"
)

# ============================================================
# 9. APRESENTAR JUNTOS, COMO NA IMAGEM
# ============================================================


print(grafico_diarreia)
print(grafico_malaria)
