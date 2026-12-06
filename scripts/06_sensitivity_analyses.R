library(data.table)
library(dplyr)
library(tidyr)

# Input data
ruta_resultados <- "data/processed"

dengue_clima_ign <- readRDS(file.path(ruta_resultados, "dengue_clima_ign.rds"))

tabla_climas_ign <- readRDS(file.path(ruta_resultados, "tabla_climas_ign.rds"))

predominio_climatico_ign <- readRDS(file.path(ruta_resultados, "predominio_climatico_ign.rds"))

cobertura_ign_corregida <- readRDS(file.path(ruta_resultados, "cobertura_ign_corregida.rds"))

seasonal_profile_ign <- readRDS(file.path(ruta_resultados, "seasonal_profile_ign.rds"))

modelos_gamma_ign <- readRDS(file.path(ruta_resultados, "modelos_gamma_ign.rds"))

matrices_ign <- readRDS(file.path(ruta_resultados, "matrices_ign.rds"))

picos_principales_ign <- readRDS(file.path(ruta_resultados, "picos_principales_ign.rds"))

IC_picos_ign <- readRDS(file.path(ruta_resultados, "IC_picos_ign.rds"))

comparaciones_boot_ign <- readRDS(file.path(ruta_resultados, "comparaciones_boot_ign.rds"))

tabla_mapa_ign <- readRDS(file.path(ruta_resultados, "clasificacion_climatica_ign.rds"))
regimenes_ign <- c("Rainy", "Very rainy", "Semidry", "Arid", "Semiarid")
anios_ign <- 2000:2025
B <- 2000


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

diferencia_circular <- function(x, y) ((x - y + 26) %% 52) - 26


# Alternative climatic assignment
cat("Script 06 - no table printing\n")
cat("Alternative climatic assignment...\n")
categorias_especiales <- c("Lago Junín", "Lago Titicaca", "Glaciar", "Loma")
tabla_climas_reales_ign <- tabla_climas_ign |>
  filter(!codigo %in% categorias_especiales, area_km2 > 0)

areas_regimen_ign <- tabla_climas_reales_ign |>
  mutate(
    climate_regime = case_when(
      grepl("^A", codigo) ~ "Very rainy",
      grepl("^B", codigo) ~ "Rainy",
      grepl("^C", codigo) ~ "Semidry",
      grepl("^D", codigo) ~ "Semiarid",
      grepl("^E", codigo) ~ "Arid",
      TRUE ~ NA_character_
    )
  ) |>
  group_by(UBIGEO, climate_regime) |>
  summarise(
    area_regimen_km2 = sum(area_km2),
    .groups = "drop"
  ) 
regimen_dominante_ign <- areas_regimen_ign |>
  group_by(UBIGEO) |>
  arrange(