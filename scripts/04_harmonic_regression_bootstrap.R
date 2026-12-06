
library(data.table)
library(dplyr)
library(tidyr)

# Input data

dengue_clima_ign <- readRDS(
  "data/processed/dengue_clima_ign.rds"
)

ruta_resultados <- "data/processed"

# Annual notifications by climatic regime

resumen_anual_ign <- dengue_clima_ign |>
  group_by(climate_regime, ano) |>
  summarise(
    notificaciones = n(),
    .groups = "drop"
  ) |>
  arrange(climate_regime, ano)

elegibilidad_anual_ign <- resumen_anual_ign |>
  group_by(climate_regime) |>
  summarise(
    anios_disponibles = n_distinct(ano),
    primer_anio = min(ano),
    ultimo_anio = max(ano),
    minimo_anual = min(notificaciones),
    mediana_anual = median(notificaciones),
    maximo_anual = max(notificaciones),
    anios_menos_100 = sum(notificaciones < 100),
    .groups = "drop"
  )

print(elegibilidad_anual_ign, width = Inf)

# Weekly aggregation

weekly_counts_ign <- dengue_clima_ign |>
  mutate(
    epi_week = if_else(
      semana == 53L, 52L, semana
    )
  ) |>
  group_by(climate_regime, ano, epi_week) |>
  summarise(
    notifications = n(),
    .groups = "drop"
  )

weekly_counts_ign <- weekly_counts_ign |>
  group_by(climate_regime, ano) |>
  complete(
    epi_week = 1:52,
    fill = list(notifications = 0L)
  ) |>
  ungroup()

# Annual normalization

weekly_normalized_ign <- weekly_counts_ign |>
  group_by(climate_regime, ano) |>
  mutate(
    annual_total = sum(notifications),
    weekly_percent =
      100 * notifications / annual_total
  ) |>
  ungroup()

# Mean seasonal profiles

seasonal_profile_ign <- weekly_normalized_ign |>
  group_by(climate_regime, epi_week) |>
  summarise(
    mean_percent = mean(weekly_percent),
    n_years = n_distinct(ano),
    .groups = "drop"
  )

diagnostico_perfil_ign <- seasonal_profile_ign |>
  group_by(climate_regime) |>
  summarise(
    semanas = n(),
    anios_minimo = min(n_years),
    anios_maximo = max(n_years),
    proporcion_minima = min(mean_percent),
    proporcion_maxima = max(mean_percent),
    semanas_con_cero = sum(mean_percent == 0),
    suma_porcentajes = sum(mean_percent),
    .groups = "drop"
  )

print(diagnostico_perfil_ign, width = Inf)

resumen_ceros_ign <- weekly_normalized_ign |>
  group_by(climate_regime) |>
  summarise(
    observaciones = n(),
    semanas_con_cero = sum(notifications == 0),
    porcentaje_ceros =
      100 * mean(notifications == 0),
    .groups = "drop"
  )

print(resumen_ceros_ign, width = Inf)

# Seasonal profile validation

stopifnot(
  nrow(resumen_anual_ign) == 130,
  all(resumen_anual_ign$notificaciones > 0),
  nrow(weekly_normalized_ign) == 6760,
  sum(weekly_normalized_ign$notifications) == 1065274,
  sum(weekly_normalized_ign$notifications == 0) == 463,
  nrow(seasonal_profile_ign) == 260,
  all(seasonal_profile_ign$mean_percent > 0),
  all(seasonal_profile_ign$n_years == 26),
  all(abs(diagnostico_perfil_ign$suma_porcentajes - 100) < 1e-8)
)

# First-order harmonic Gamma regression

modelos_gamma_ign <- seasonal_profile_ign |>
  group_by(climate_regime) |>
  group_modify(~ {
    
    modelo <- glm(
      mean_percent ~
        sin(2 * pi * epi_week / 52) +
        cos(2 * pi * epi_week / 52),
      family = Gamma(link = "log"),
      data = .x
    )
    
    .x |>
      mutate(
        predicted_percent = predict(
          modelo,
          type = "response"
        ),
        residual = mean_percent -
          predicted_percent,
        convergencia = modelo$converged
      )
    
  }) |>
  ungroup()

# Peak timing and model fit

resultados_gamma_ign <- modelos_gamma_ign |>
  arrange(climate_regime, epi_week) |>
  group_by(climate_regime) |>
  summarise(
    pico_observado =
      epi_week[which.max(mean_percent)],
    
    pico_estimado =
      epi_week[which.max(predicted_percent)],
    
    maximo_observado = max(mean_percent),
    
    maximo_estimado = max(predicted_percent),
    
    RMSE = sqrt(mean(
      (mean_percent - predicted_percent)^2
    )),
    
    MAE = mean(
      abs(mean_percent - predicted_percent)
    ),
    
    convergencia = all(convergencia),
    
    .groups = "drop"
  )

print(resultados_gamma_ign, n = Inf, width = Inf)

stopifnot(all(resultados_gamma_ign$convergencia))

# Annual matrices for synchronized bootstrap

regimenes_ign <- c(
  "Rainy",
  "Very rainy",
  "Semidry",
  "Arid",
  "Semiarid"
)

anios_ign <- 2000:2025

matrices_ign <- setNames(
  lapply(regimenes_ign, function(r) {
    
    datos <- weekly_normalized_ign |>
      filter(climate_regime == r) |>
      arrange(ano, epi_week)
    
    stopifnot(
      nrow(datos) == 52 * 26,
      all(datos$ano == rep(anios_ign, each = 52)),
      all(datos$epi_week == rep(1:52, times = 26))
    )
    
    matrix(
      datos$weekly_percent,
      nrow = 52,
      ncol = 26,
      dimnames = list(
        semana = 1:52,
        anio = anios_ign
      )
    )
    
  }),
  regimenes_ign
)

# Harmonic peak estimation

estimar_pico_gamma <- function(perfil) {
  
  if (any(!is.finite(perfil)) ||
      any(perfil <= 0)) {
    return(NA_integer_)
  }
  
  datos <- data.frame(
    epi_week = 1:52,
    mean_percent = perfil
  )
  
  modelo <- glm(
    mean_percent ~
      sin(2 * pi * epi_week / 52) +
      cos(2 * pi * epi_week / 52),
    family = Gamma(link = "log"),
    data = datos
  )
  
  if (!modelo$converged) {
    return(NA_integer_)
  }
  
  predicciones <- predict(
    modelo,
    type = "response"
  )
  
  which.max(predicciones)
}

picos_principales_ign <- sapply(
  matrices_ign,
  function(m) {
    estimar_pico_gamma(rowMeans(m))
  }
)

print(picos_principales_ign)

# Synchronized annual bootstrap

set.seed(123)

B <- 2000

cat("Running synchronized annual bootstrap...\n")

bootstrap_conjunto_ign <- t(
  replicate(B, {
    
    indices <- sample(
      seq_along(anios_ign),
      size = length(anios_ign),
      replace = TRUE
    )
    
    sapply(
      matrices_ign,
      function(m) {
        
        perfil_boot <- rowMeans(
          m[, indices, drop = FALSE]
        )
        
        estimar_pico_gamma(perfil_boot)
      }
    )
    
  })
)

colnames(bootstrap_conjunto_ign) <- regimenes_ign

names(picos_principales_ign) <- regimenes_ign

stopifnot(
  nrow(bootstrap_conjunto_ign) == 2000,
  ncol(bootstrap_conjunto_ign) == 5,
  all(complete.cases(bootstrap_conjunto_ign))
)

cat(
  "Valid bootstrap iterations:",
  sum(complete.cases(bootstrap_conjunto_ign)),
  "\n"
)

# Circular differences

diferencia_circular <- function(x, y) {
  ((x - y + 26) %% 52) - 26
}

# Peak confidence intervals

IC_picos_ign <- bind_rows(
  lapply(regimenes_ign, function(r) {
    
    pico <- picos_principales_ign[[r]]
    
    diferencias <- diferencia_circular(
      bootstrap_conjunto_ign[, r],
      pico
    )
    
    limites <- quantile(
      diferencias,
      probs = c(0.025, 0.975),
      type = 1
    )
    
    tibble::tibble(
      climate_regime = r,
      pico_estimado = pico,
      IC95_inf = ((pico + limites[1] - 1) %% 52) + 1,
      IC95_sup = ((pico + limites[2] - 1) %% 52) + 1,
      iteraciones_validas = length(diferencias)
    )
    
  })
)

print(IC_picos_ign, width = Inf)

# Pairwise comparisons

pares_regimenes <- combn(
  regimenes_ign,
  2,
  simplify = FALSE
)

comparaciones_boot_ign <- bind_rows(
  lapply(pares_regimenes, function(par) {
    
    r1 <- par[1]
    r2 <- par[2]
    
    diferencia_estimada <- diferencia_circular(
      picos_principales_ign[[r2]],
      picos_principales_ign[[r1]]
    )
    
    diferencias_boot <- diferencia_circular(
      bootstrap_conjunto_ign[, r2],
      bootstrap_conjunto_ign[, r1]
    )
    
    desviaciones <- diferencia_circular(
      diferencias_boot,
      diferencia_estimada
    )
    
    limites <- quantile(
      desviaciones,
      probs = c(0.025, 0.975),
      type = 1
    )
    
    tibble::tibble(
      regimen_1 = r1,
      regimen_2 = r2,
      diferencia_semanas = diferencia_estimada,
      IC95_inf = diferencia_estimada + limites[1],
      IC95_sup = diferencia_estimada + limites[2]
    )
    
  })
)

print(
  comparaciones_boot_ign,
  n = Inf,
  width = Inf
)

# Save results

saveRDS(
  resumen_anual_ign,
  file.path(ruta_resultados, "resumen_anual_ign.rds")
)

saveRDS(
  weekly_counts_ign,
  file.path(ruta_resultados, "weekly_counts_ign.rds")
)

saveRDS(
  weekly_normalized_ign,
  file.path(ruta_resultados, "weekly_normalized_ign.rds")
)

saveRDS(
  seasonal_profile_ign,
  file.path(ruta_resultados, "seasonal_profile_ign.rds")
)

saveRDS(
  modelos_gamma_ign,
  file.path(ruta_resultados, "modelos_gamma_ign.rds")
)

saveRDS(
  resultados_gamma_ign,
  file.path(ruta_resultados, "resultados_gamma_ign.rds")
)

saveRDS(
  matrices_ign,
  file.path(ruta_resultados, "matrices_ign.rds")
)

saveRDS(
  picos_principales_ign,
  file.path(ruta_resultados, "picos_principales_ign.rds")
)

saveRDS(
  bootstrap_conjunto_ign,
  file.path(ruta_resultados, "bootstrap_conjunto_ign.rds")
)

saveRDS(
  IC_picos_ign,
  file.path(ruta_resultados, "IC_picos_ign.rds")
)

saveRDS(
  comparaciones_boot_ign,
  file.path(ruta_resultados, "comparaciones_boot_ign.rds")
)

# Export peak estimates and comparisons

fwrite(
  IC_picos_ign,
  "outputs/tables/Table_3_seasonal_peaks.csv"
)

fwrite(
  comparaciones_boot_ign,
  "outputs/tables/Table_3_pairwise_comparisons.csv"
)

cat("Harmonic regression and bootstrap completed.\n")
