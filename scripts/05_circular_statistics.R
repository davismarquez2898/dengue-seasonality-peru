
library(data.table)
library(dplyr)

# Input data

weekly_normalized_ign <- readRDS(
  "data/processed/weekly_normalized_ign.rds"
)

ruta_resultados <- "data/processed"

# Observed annual peaks

picos_anuales_observados_ign <- weekly_normalized_ign |>
  group_by(climate_regime, ano) |>
  filter(
    notifications == max(notifications)
  ) |>
  ungroup() |>
  arrange(climate_regime, ano, epi_week)

# Identification of tied annual peaks

empates_picos_ign <- picos_anuales_observados_ign |>
  group_by(climate_regime, ano) |>
  summarise(
    n_picos = n(),
    semanas_pico = paste(
      epi_week,
      collapse = ", "
    ),
    max_notificaciones = max(notifications),
    .groups = "drop"
  ) |>
  filter(n_picos > 1)

print(
  empates_picos_ign,
  n = Inf,
  width = Inf
)

resumen_empates_ign <- picos_anuales_observados_ign |>
  count(
    climate_regime,
    ano,
    name = "n_picos"
  ) |>
  group_by(climate_regime) |>
  summarise(
    total_anios = n(),
    anios_pico_unico = sum(n_picos == 1),
    anios_con_empates = sum(n_picos > 1),
    porcentaje_empates = 100 *
      anios_con_empates / total_anios,
    .groups = "drop"
  )

print(
  resumen_empates_ign,
  width = Inf
)

# Circular representation of annual peaks

picos_anuales_circulares_ign <-
  picos_anuales_observados_ign |>
  group_by(climate_regime, ano) |>
  summarise(
    n_picos = n(),
    max_notificaciones = max(notifications),
    
    seno_medio = mean(
      sin(2 * pi * (epi_week - 1) / 52)
    ),
    
    coseno_medio = mean(
      cos(2 * pi * (epi_week - 1) / 52)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    angulo = atan2(seno_medio, coseno_medio),
    
    semana_pico_circular =
      1 + (angulo %% (2 * pi)) * 52 / (2 * pi),
    
    R_intraanual = sqrt(
      seno_medio^2 + coseno_medio^2
    )
  )

# Circular resolution of ties

picos_anuales_circulares_ign |>
  filter(n_picos > 1) |>
  select(
    climate_regime,
    ano,
    n_picos,
    semana_pico_circular,
    R_intraanual
  ) |>
  print(n = Inf, width = Inf)

# Interannual circular statistics

resultados_circulares_ign <-
  picos_anuales_circulares_ign |>
  group_by(climate_regime) |>
  summarise(
    n_years = n(),
    
    S = mean(sin(angulo)),
    
    C = mean(cos(angulo)),
    
    .groups = "drop"
  ) |>
  mutate(
    mean_angle = atan2(S, C),
    
    circular_mean_week =
      1 + (mean_angle %% (2 * pi)) *
      52 / (2 * pi),
    
    R = sqrt(C^2 + S^2),
    
    circular_variance = 1 - R
  ) |>
  select(
    climate_regime,
    n_years,
    circular_mean_week,
    R,
    circular_variance
  )

print(
  resultados_circulares_ign,
  n = Inf,
  width = Inf
)

# Data validation

stopifnot(
  nrow(picos_anuales_circulares_ign) == 130,
  nrow(empates_picos_ign) == 9,
  nrow(resultados_circulares_ign) == 5,
  all(resultados_circulares_ign$n_years == 26),
  all(picos_anuales_circulares_ign$R_intraanual > 1e-8),
  all(resultados_circulares_ign$R >= 0),
  all(resultados_circulares_ign$R <= 1),
  all(is.finite(resultados_circulares_ign$circular_mean_week))
)

# Save results

saveRDS(
  picos_anuales_observados_ign,
  file.path(
    ruta_resultados,
    "picos_anuales_observados_ign.rds"
  )
)

saveRDS(
  empates_picos_ign,
  file.path(
    ruta_resultados,
    "empates_picos_ign.rds"
  )
)

saveRDS(
  resumen_empates_ign,
  file.path(
    ruta_resultados,
    "resumen_empates_ign.rds"
  )
)

saveRDS(
  picos_anuales_circulares_ign,
  file.path(
    ruta_resultados,
    "picos_anuales_circulares_ign.rds"
  )
)

saveRDS(
  resultados_circulares_ign,
  file.path(
    ruta_resultados,
    "resultados_circulares_ign.rds"
  )
)

# Export circular statistics

fwrite(
  resultados_circulares_ign,
  "outputs/tables/Table_4_circular_statistics.csv"
)

cat("Circular statistics completed.\n")
