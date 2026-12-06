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
    desc(area_regimen_km2),
    climate_regime,
    .by_group = TRUE
  ) |>
  slice_head(n = 1) |>
  ungroup() |>
  rename(
    regimen_alternativo = climate_regime
  )

comparacion_criterios_ign <- tabla_mapa_ign |>
  left_join(
    regimen_dominante_ign,
    by = c("ubigeo" = "UBIGEO")
  ) |>
  mutate(
    concordancia =
      climate_regime == regimen_alternativo
  )

ubigeos_discordantes <- comparacion_criterios_ign |>
  filter(!concordancia) |>
  pull(ubigeo)

resumen_concordancia_ign <- tibble::tibble(
  distritos_concordantes = sum(comparacion_criterios_ign$concordancia),
  distritos_discordantes = sum(!comparacion_criterios_ign$concordancia),
  porcentaje_concordancia = 100 * mean(comparacion_criterios_ign$concordancia),
  notificaciones_afectadas = sum(dengue_clima_ign$ubigeo %in% ubigeos_discordantes),
  porcentaje_afectado = 100 * mean(dengue_clima_ign$ubigeo %in% ubigeos_discordantes)
)


dengue_sens_regimen <- dengue_clima_ign |>
  select(-climate_regime) |>
  left_join(
    regimen_dominante_ign |>
      transmute(
        ubigeo = UBIGEO,
        climate_regime = regimen_alternativo
      ),
    by = "ubigeo"
  ) 
ubigeos_50 <- predominio_climatico_ign |>
  filter(porcentaje_dominante_clasificado >= 50) |>
  pull(UBIGEO)

dengue_sens_50 <- dengue_clima_ign |>
  filter(ubigeo %in% ubigeos_50) 

resumen_predominio50 <- tibble::tibble(
  distritos = n_distinct(dengue_sens_50$ubigeo),
  notificaciones = nrow(dengue_sens_50),
  porcentaje_distritos = 100 * distritos / 662,
  porcentaje_notificaciones = 100 * notificaciones / 1065274
)


# Spatial coverage and predominance
resumen_cobertura_ign <- cobertura_ign_corregida |>
  summarise(districts = n(),
    mean_coverage = mean(porcentaje_climatico),
    median_coverage = median(porcentaje_climatico),
    minimum_coverage = min(porcentaje_climatico),
    coverage_95 = sum(porcentaje_climatico >= 95),
    coverage_90 = sum(porcentaje_climatico >= 90),
    coverage_80 = sum(porcentaje_climatico >= 80))
resumen_predominio_ign <- predominio_climatico_ign |>
  group_by(climate_regime) |>
  summarise(distritos = n(),
    media = mean(porcentaje_dominante_clasificado),
    mediana = median(porcentaje_dominante_clasificado),
    minimo = min(porcentaje_dominante_clasificado),
    maximo = max(porcentaje_dominante_clasificado),
    predominio_menor_50 = sum(porcentaje_dominante_clasificado < 50),
    .groups = "drop")



# Second-order harmonic regression
cat("Second-order harmonic regression...\n")

modelos_gamma2_ign <- seasonal_profile_ign |>
  group_by(climate_regime) |>
  group_modify(~ {

    modelo <- glm(
      mean_percent ~
        sin(2 * pi * epi_week / 52) +
        cos(2 * pi * epi_week / 52) +
        sin(4 * pi * epi_week / 52) +
        cos(4 * pi * epi_week / 52),
      family = Gamma(link = "log"),
      data = .x
    )

    .x |>
      mutate(
        predicted_percent_2 = predict(
          modelo,
          type = "response"
        ),
        convergencia = modelo$converged
      )

  }) |>
  ungroup() 
comparacion_armonicos_ign <- modelos_gamma_ign |>
  select(
    climate_regime,
    epi_week,
    mean_percent,
    predicted_percent
  ) |>
  left_join(
    modelos_gamma2_ign |>
      select(
        climate_regime,
        epi_week,
        predicted_percent_2
      ),
    by = c("climate_regime", "epi_week")
  ) |>
  arrange(climate_regime, epi_week) |>
  group_by(climate_regime) |>
  summarise(
    pico_observado =
      epi_week[which.max(mean_percent)],
    
    pico_armonico1 =
      epi_week[which.max(predicted_percent)],
    
    pico_armonico2 =
      epi_week[which.max(predicted_percent_2)],
    
    diferencia_semanas = abs(
      ((pico_armonico2 -
          pico_armonico1 + 26) %% 52) - 26
    ),
    
    RMSE_armonico1 = sqrt(mean(
      (mean_percent - predicted_percent)^2
    )),
    
    RMSE_armonico2 = sqrt(mean(
      (mean_percent - predicted_percent_2)^2
    )),
    
    reduccion_RMSE = 100 * (
      1 - RMSE_armonico2 / RMSE_armonico1
    ),
    
    .groups = "drop"
  )

datos_comparacion_armonicos <- modelos_gamma_ign |>
  select(
    climate_regime,
    epi_week,
    mean_percent,
    predicted_percent
  ) |>
  left_join(
    modelos_gamma2_ign |>
      select(
        climate_regime,
        epi_week,
        predicted_percent_2
      ),
    by = c("climate_regime", "epi_week")
  )

# Interannual temporal dependence

dependencia_interanual_ign <- bind_rows(
  lapply(regimenes_ign, function(r) {
    
    m <- matrices_ign[[r]]
    
    angulos <- 2 * pi * (1:52) / 52
    
    componente_seno <- colSums(
      m * sin(angulos)
    ) / 100
    
    componente_coseno <- colSums(
      m * cos(angulos)
    ) / 100
    
    tibble::tibble(
      climate_regime = r,
      n_years = ncol(m),
      
      ACF1_seno = as.numeric(
        acf(
          componente_seno,
          lag.max = 1,
          plot = FALSE
        )$acf[2]
      ),
      
      ACF1_coseno = as.numeric(
        acf(
          componente_coseno,
          lag.max = 1,
          plot = FALSE
        )$acf[2]
      )
    )
    
  })
)

limite_acf <- 1.96 / sqrt(26)

# Synchronized moving-block bootstrap
cat("Moving-block bootstrap...\n")

longitud_bloque <- 3

n_anios <- length(anios_ign)

bloques_anuales <- lapply(
  seq_len(n_anios - longitud_bloque + 1),
  function(i) {
    i:(i + longitud_bloque - 1)
  }
)

set.seed(123)

B <- 2000

bootstrap_bloques_ign <- t(
  replicate(B, {
    
    bloques_seleccionados <- sample(
      seq_along(bloques_anuales),
      size = ceiling(n_anios / longitud_bloque),
      replace = TRUE
    )
    
    indices <- unlist(
      bloques_anuales[bloques_seleccionados],
      use.names = FALSE
    )[seq_len(n_anios)]
    
    sapply(
      matrices_ign,
      function(m) {
        
        perfil_boot <- rowMeans(
          m[, indices, drop = FALSE]
        )
        
        unname(estimar_pico_gamma(perfil_boot))
      }
    )
    
  })
)

colnames(bootstrap_bloques_ign) <- regimenes_ign 

stopifnot(all(complete.cases(bootstrap_bloques_ign)))
pares_regimenes <- combn(regimenes_ign, 2, simplify = FALSE)

IC_picos_bloques_ign <- bind_rows(
  lapply(regimenes_ign, function(r) {
    
    pico <- picos_principales_ign[[r]]
    
    diferencias <- diferencia_circular(
      bootstrap_bloques_ign[, r],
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

comparaciones_bloques_ign <- bind_rows(
  lapply(pares_regimenes, function(par) {
    
    r1 <- par[1]
    r2 <- par[2]
    
    diferencia_estimada <- diferencia_circular(
      picos_principales_ign[[r2]],
      picos_principales_ign[[r1]]
    )
    
    diferencias_boot <- diferencia_circular(
      bootstrap_bloques_ign[, r2],
      bootstrap_bloques_ign[, r1]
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


comparacion_IC_picos_ign <- IC_picos_ign |>
  select(
    climate_regime,
    pico_estimado,
    IC95_inf,
    IC95_sup
  ) |>
  left_join(
    IC_picos_bloques_ign |>
      select(
        climate_regime,
        IC95_inf,
        IC95_sup
      ),
    by = "climate_regime",
    suffix = c("_individual", "_bloques")
  )

comparacion_IC_diferencias_ign <-
  comparaciones_boot_ign |>
  left_join(
    comparaciones_bloques_ign,
    by = c(
      "regimen_1",
      "regimen_2",
      "diferencia_semanas"
    ),
    suffix = c("_individual", "_bloques")
  )

# Sensitivity analysis function

analizar_sensibilidad <- function(
    base,
    escenario,
    B = 2000,
    minimo_anual = 1
) {
  
  cat("Scenario:", escenario, "\n")
  # Weekly aggregation
  datos_semanales <- base |>
    mutate(
      epi_week = if_else(
        semana == 53L, 52L, semana
      )
    ) |>
    group_by(climate_regime, ano, epi_week) |>
    summarise(
      notifications = n(),
      .groups = "drop"
    ) |>
    group_by(climate_regime, ano) |>
    tidyr::complete(
      epi_week = 1:52,
      fill = list(notifications = 0L)
    ) |>
    mutate(
      annual_total = sum(notifications)
    ) |>
    filter(annual_total >= minimo_anual) |>
    mutate(
      weekly_percent =
        100 * notifications / annual_total
    ) |>
    ungroup()
  
  # Annual matrices
  matrices <- setNames(
    lapply(regimenes_ign, function(r) {
      
      datos <- datos_semanales |>
        filter(climate_regime == r) |>
        arrange(ano, epi_week)
      
      anios <- sort(unique(datos$ano))
      
      stopifnot(
        length(anios) > 0,
        nrow(datos) == 52 * length(anios)
      )
      
      matrix(
        datos$weekly_percent,
        nrow = 52,
        ncol = length(anios),
        dimnames = list(
          semana = 1:52,
          anio = anios
        )
      )
      
    }),
    regimenes_ign
  )
  
  # Shared years
  anios_comunes <- Reduce(
    intersect,
    lapply(matrices, colnames)
  )
  
  # Common eligibility
  stopifnot(
    length(anios_comunes) > 0,
    all(
      sapply(matrices, ncol) ==
        length(anios_comunes)
    )
  )
  
  matrices <- lapply(
    matrices,
    function(m) {
      m[, anios_comunes, drop = FALSE]
    }
  )
  
  # Peak estimation
  picos <- sapply(
    matrices,
    function(m) {
      unname(
        estimar_pico_gamma(rowMeans(m))
      )
    }
  )
  
  # Synchronized bootstrap
  set.seed(123)
  
  bootstrap <- t(
    replicate(B, {
      
      indices <- sample(
        seq_along(anios_comunes),
        size = length(anios_comunes),
        replace = TRUE
      )
      
      sapply(
        matrices,
        function(m) {
          
          perfil <- rowMeans(
            m[, indices, drop = FALSE]
          )
          
          unname(
            estimar_pico_gamma(perfil)
          )
        }
      )
      
    })
  )
  
  colnames(bootstrap) <- regimenes_ign
  
  # Confidence intervals
  resultados <- bind_rows(
    lapply(regimenes_ign, function(r) {
      
      pico <- picos[[r]]
      
      valores <- bootstrap[, r]
      
      valores <- valores[is.finite(valores)]
      
      diferencias <- diferencia_circular(
        valores,
        pico
      )
      
      limites <- quantile(
        diferencias,
        probs = c(0.025, 0.975),
        type = 1
      )
      
      tibble::tibble(
        escenario = escenario,
        climate_regime = r,
        n_years = length(anios_comunes),
        pico_estimado = pico,
        IC95_inf =
          ((pico + limites[1] - 1) %% 52) + 1,
        IC95_sup =
          ((pico + limites[2] - 1) %% 52) + 1,
        diferencia_principal =
          diferencia_circular(
            pico,
            picos_principales_ign[[r]]
          ),
        iteraciones_validas = length(valores)
      )
      
    })
  )
  
  return(resultados)
} 

validacion_funcion_ign <- analizar_sensibilidad(
  base = dengue_clima_ign,
  escenario = "Primary analysis"
)

resultados_sens_regimen <- analizar_sensibilidad(
  base = dengue_sens_regimen,
  escenario = "Alternative climatic assignment"
)

resultados_sens_50 <- analizar_sensibilidad(
  base = dengue_sens_50,
  escenario = "Climatic predominance >=50%"
)

sensibilidad_espacial_ign <- bind_rows(
  validacion_funcion_ign,
  resultados_sens_regimen,
  resultados_sens_50
)


dengue_sens_2024 <- dengue_clima_ign |>
  filter(ano <= 2024) 

resultados_sens_2024 <- analizar_sensibilidad(
  base = dengue_sens_2024,
  escenario = "Excluding 2025"
)

dengue_sens_confirmados <- dengue_clima_ign |>
  filter(tipo_dx == "C") 

resultados_sens_confirmados <- analizar_sensibilidad(
  base = dengue_sens_confirmados,
  escenario = "Confirmed notifications only"
)

cat("Scenario: Week 53 separated\n")

resumen_semana53 <- dengue_clima_ign |>
  group_by(climate_regime) |>
  summarise(
    total_notificaciones = n(),
    notificaciones_semana53 = sum(semana == 53),
    porcentaje_semana53 = 100 *
      notificaciones_semana53 / total_notificaciones,
    .groups = "drop"
  )


weekly_sens53 <- dengue_clima_ign |>
  group_by(climate_regime, ano, semana) |>
  summarise(
    notifications = n(),
    .groups = "drop"
  ) |>
  group_by(climate_regime, ano) |>
  tidyr::complete(
    semana = 1:53,
    fill = list(notifications = 0L)
  ) |>
  mutate(
    annual_total = sum(notifications),
    weekly_percent = 100 * notifications / annual_total
  ) |>
  filter(semana <= 52) |>
  ungroup() |>
  rename(epi_week = semana) 
matrices_sens53 <- setNames(
  lapply(regimenes_ign, function(r) {
    
    datos <- weekly_sens53 |>
      filter(climate_regime == r) |>
      arrange(ano, epi_week)
    
    matrix(
      datos$weekly_percent,
      nrow = 52,
      ncol = 26,
      dimnames = list(
        semana = 1:52,
        anio = 2000:2025
      )
    )
    
  }),
  regimenes_ign
) 
picos_sens53 <- sapply(
  matrices_sens53,
  function(m) {
    unname(estimar_pico_gamma(rowMeans(m)))
  }
)

set.seed(123)

bootstrap_sens53 <- t(replicate(2000, {
  
  indices <- sample(
    seq_along(anios_ign),
    size = length(anios_ign),
    replace = TRUE
  )
  
  sapply(matrices_sens53, function(m) {
    
    unname(
      estimar_pico_gamma(
        rowMeans(m[, indices, drop = FALSE])
      )
    )
    
  })
  
}))

colnames(bootstrap_sens53) <- regimenes_ign 
resultados_sens53 <- bind_rows(
  lapply(regimenes_ign, function(r) {
    
    pico <- picos_sens53[[r]]
    
    valores <- bootstrap_sens53[, r]
    valores <- valores[is.finite(valores)]
    
    diferencias <- diferencia_circular(
      valores,
      pico
    )
    
    limites <- quantile(
      diferencias,
      probs = c(0.025, 0.975),
      type = 1
    )
    
    tibble::tibble(
      escenario = "Week 53 separated",
      climate_regime = r,
      n_years = length(anios_ign),
      pico_estimado = pico,
      IC95_inf = ((pico + limites[1] - 1) %% 52) + 1,
      IC95_sup = ((pico + limites[2] - 1) %% 52) + 1,
      diferencia_principal = diferencia_circular(
        pico,
        picos_principales_ign[[r]]
      ),
      iteraciones_validas = length(valores)
    )
    
  })
)


cat("Scenario: Minimum 100 annual notifications\n")

totales_anuales_sens100 <- dengue_clima_ign |>
  count(
    climate_regime,
    ano,
    name = "annual_total"
  ) |>
  tibble::as_tibble() 
anios_excluidos_sens100 <- totales_anuales_sens100 |>
  filter(annual_total < 100) |>
  arrange(climate_regime, ano)

elegibilidad_sens100 <- totales_anuales_sens100 |>
  group_by(climate_regime) |>
  summarise(
    total_anios = n(),
    anios_excluidos = sum(annual_total < 100),
    anios_elegibles = sum(annual_total >= 100),
    .groups = "drop"
  )

matriz_sens100 <- matrices_ign[["Semiarid"]]

matriz_sens100 <- matriz_sens100[
  ,
  !colnames(matriz_sens100) %in% c(
    "2002", "2003", "2018"
  ),
  drop = FALSE
]

dim(matriz_sens100) 
pico_sens100 <- unname(
  estimar_pico_gamma(
    rowMeans(matriz_sens100)
  )
)

set.seed(123)

bootstrap_sens100 <- replicate(2000, {
  
  indices <- sample(
    seq_len(ncol(matriz_sens100)),
    size = ncol(matriz_sens100),
    replace = TRUE
  )
  
  unname(
    estimar_pico_gamma(
      rowMeans(
        matriz_sens100[, indices, drop = FALSE]
      )
    )
  )
  
}) 
valores_sens100 <- bootstrap_sens100[
  is.finite(bootstrap_sens100)
]

diferencias_sens100 <- diferencia_circular(
  valores_sens100,
  pico_sens100
)

limites_sens100 <- quantile(
  diferencias_sens100,
  probs = c(0.025, 0.975),
  type = 1
)

resultado_semiarid_sens100 <- tibble::tibble(
  escenario = "Minimum 100 annual notifications",
  climate_regime = "Semiarid",
  n_years = ncol(matriz_sens100),
  pico_estimado = pico_sens100,
  IC95_inf = (
    (pico_sens100 + limites_sens100[1] - 1) %% 52
  ) + 1,
  IC95_sup = (
    (pico_sens100 + limites_sens100[2] - 1) %% 52
  ) + 1,
  diferencia_principal = diferencia_circular(
    pico_sens100,
    picos_principales_ign[["Semiarid"]]
  ),
  iteraciones_validas = length(valores_sens100)
)


stopifnot(nrow(anios_excluidos_sens100) == 3,
  all(anios_excluidos_sens100$climate_regime == "Semiarid"),
  setequal(anios_excluidos_sens100$ano, c(2002, 2003, 2018)))
resultados_sens100 <- bind_rows(
  validacion_funcion_ign |> filter(climate_regime != "Semiarid") |>
    mutate(escenario = "Minimum 100 annual notifications"),
  resultado_semiarid_sens100)

dengue_sens_sin2023 <- dengue_clima_ign |>
  filter(ano != 2023)

dengue_sens_sin2024 <- dengue_clima_ign |>
  filter(ano != 2024) 
resultados_sens_sin2023 <- analizar_sensibilidad(
  base = dengue_sens_sin2023,
  escenario = "Excluding 2023"
)

resultados_sens_sin2024 <- analizar_sensibilidad(
  base = dengue_sens_sin2024,
  escenario = "Excluding 2024"
)


resultados_sens_epidemicos <- bind_rows(
  resultados_sens_sin2023,
  resultados_sens_sin2024
)

distribucion_arid_departamento <- dengue_clima_ign |>
  filter(climate_regime == "Arid") |>
  group_by(departamento) |>
  summarise(
    notifications = n(),
    districts = n_distinct(ubigeo),
    .groups = "drop"
  ) |>
  mutate(
    percentage = 100 * notifications / sum(notifications)
  ) |>
  arrange(desc(notifications)) |>
  tibble::as_tibble()


dengue_arid <- dengue_clima_ign |>
  filter(climate_regime == "Arid")

dengue_arid_sin_lima <- dengue_arid |>
  filter(toupper(departamento) != "LIMA")

dengue_arid_sin_piura <- dengue_arid |>
  filter(toupper(departamento) != "PIURA")

dengue_arid_sin_lima_piura <- dengue_arid |>
  filter(
    !toupper(departamento) %in% c("LIMA", "PIURA")
  ) 
bases_sens_arid <- list(
  "Excluding Lima" = dengue_arid_sin_lima,
  "Excluding Piura" = dengue_arid_sin_piura,
  "Excluding Lima and Piura" = dengue_arid_sin_lima_piura
)

analizar_sensibilidad_arid <- function(
    base, escenario, B = 2000) {
  
  cat("Arid regime:", escenario, "\n")
  datos <- base |>
    mutate(
      epi_week = if_else(
        semana == 53L, 52L, semana
      )
    ) |>
    group_by(ano, epi_week) |>
    summarise(
      notifications = n(),
      .groups = "drop"
    ) |>
    group_by(ano) |>
    tidyr::complete(
      epi_week = 1:52,
      fill = list(notifications = 0L)
    ) |>
    mutate(
      annual_total = sum(notifications),
      weekly_percent = 100 *
        notifications / annual_total
    ) |>
    ungroup() |>
    arrange(ano, epi_week)
  
  anios <- sort(unique(datos$ano))
  
  stopifnot(
    nrow(datos) == 52 * length(anios),
    all(datos$annual_total > 0)
  )
  
  matriz <- matrix(
    datos$weekly_percent,
    nrow = 52,
    ncol = length(anios),
    dimnames = list(
      semana = 1:52,
      anio = anios
    )
  )
  
  pico <- unname(
    estimar_pico_gamma(rowMeans(matriz))
  )
  
  set.seed(123)
  
  bootstrap <- replicate(B, {
    
    indices <- sample(
      seq_len(ncol(matriz)),
      size = ncol(matriz),
      replace = TRUE
    )
    
    unname(
      estimar_pico_gamma(
        rowMeans(
          matriz[, indices, drop = FALSE]
        )
      )
    )
    
  })
  
  valores <- bootstrap[is.finite(bootstrap)]
  
  diferencias <- diferencia_circular(
    valores, pico
  )
  
  limites <- quantile(
    diferencias,
    probs = c(0.025, 0.975),
    type = 1
  )
  
  tibble::tibble(
    escenario = escenario,
    climate_regime = "Arid",
    n_years = length(anios),
    pico_estimado = pico,
    IC95_inf = ((pico + limites[1] - 1) %% 52) + 1,
    IC95_sup = ((pico + limites[2] - 1) %% 52) + 1,
    diferencia_principal = diferencia_circular(
      pico,
      picos_principales_ign[["Arid"]]
    ),
    iteraciones_validas = length(valores)
  )
  
} 
resultados_sens_arid <- bind_rows(
  lapply(names(bases_sens_arid), function(e) {
    
    analizar_sensibilidad_arid(
      base = bases_sens_arid[[e]],
      escenario = e,
      B = 2000
    )
    
  })
)


# Combined sensitivity results
resultados_sensibilidad_ign <- bind_rows(
  sensibilidad_espacial_ign, resultados_sens_confirmados,
  resultados_sens53, resultados_sens100, resultados_sens_2024,
  resultados_sens_epidemicos, resultados_sens_arid)


# Data validation
stopifnot(
  nrow(comparacion_criterios_ign) == 662,
  !anyNA(comparacion_criterios_ign$concordancia),
  sum(comparacion_criterios_ign$concordancia) == 639,
  length(ubigeos_discordantes) == 23,
  resumen_concordancia_ign$notificaciones_afectadas == 11467,
  length(ubigeos_50) == 567,
  nrow(dengue_sens_50) == 1013369,
  nrow(dengue_sens_regimen) == 1065274,
  !anyNA(dengue_sens_regimen$climate_regime),
  all(modelos_gamma2_ign$convergencia),
  nrow(bootstrap_bloques_ign) == 2000,
  nrow(comparaciones_bloques_ign) == 10,
  all(resultados_sensibilidad_ign$iteraciones_validas == 2000),
  all(abs(resultados_sensibilidad_ign$diferencia_principal) <= 1),
  all(validacion_funcion_ign$pico_estimado == IC_picos_ign$pico_estimado),
  all(validacion_funcion_ign$IC95_inf == IC_picos_ign$IC95_inf),
  all(validacion_funcion_ign$IC95_sup == IC_picos_ign$IC95_sup))

# Save results

objetos_guardar <- c(
  "comparacion_criterios_ign",
  "resumen_concordancia_ign",
  "resumen_predominio50",
  "resumen_cobertura_ign",
  "resumen_predominio_ign",
  "modelos_gamma2_ign",
  "comparacion_armonicos_ign",
  "datos_comparacion_armonicos",
  "dependencia_interanual_ign",
  "bootstrap_bloques_ign",
  "IC_picos_bloques_ign",
  "comparaciones_bloques_ign",
  "comparacion_IC_picos_ign",
  "comparacion_IC_diferencias_ign",
  "sensibilidad_espacial_ign",
  "resultados_sens_2024",
  "resultados_sens_confirmados",
  "resultados_sens53",
  "resultado_semiarid_sens100",
  "resultados_sens100",
  "resultados_sens_epidemicos",
  "distribucion_arid_departamento",
  "resultados_sens_arid",
  "resultados_sensibilidad_ign"
)
for (objeto in objetos_guardar) {
  saveRDS(get(objeto), file.path(ruta_resultados, paste0(objeto, ".rds")))
}
# Export supplementary tables

fwrite(resumen_cobertura_ign, "outputs/tables/S2_Table_climatic_coverage.csv")

fwrite(resumen_predominio_ign, "outputs/tables/S2_Table_climatic_predominance.csv")

fwrite(resumen_concordancia_ign, "outputs/tables/S2_Table_assignment_agreement.csv")

fwrite(resumen_predominio50, "outputs/tables/S2_Table_predominance_threshold.csv")

fwrite(comparacion_armonicos_ign, "outputs/tables/S3_Table_harmonic_comparison.csv")

fwrite(dependencia_interanual_ign, "outputs/tables/S4_Table_interannual_dependence.csv")

fwrite(comparacion_IC_picos_ign, "outputs/tables/S4_Table_bootstrap_peaks.csv")

fwrite(comparacion_IC_diferencias_ign, "outputs/tables/S4_Table_bootstrap_comparisons.csv")

fwrite(resultados_sensibilidad_ign, "outputs/tables/S5_Table_sensitivity_analyses.csv")

cat("Sensitivity analyses completed.\n")
