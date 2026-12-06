
library(data.table)
library(dplyr)
library(tidyr)

# Input data

dengue_clima_ign <- readRDS(
  "data/processed/dengue_clima_ign.rds"
)

ruta_resultados <- "data/processed"

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# Notifications by department and period (Table 1)

tabla1_ign <- dengue_clima_ign |>
  mutate(
    period = case_when(
      ano <= 2009 ~ "2000-2009",
      ano <= 2019 ~ "2010-2019",
      ano <= 2022 ~ "2020-2022",
      ano <= 2025 ~ "2023-2025"
    )
  ) |>
  count(departamento, period, tipo_dx, name = "notifications") |>
  complete(
    departamento,
    period,
    tipo_dx = c("C", "P"),
    fill = list(notifications = 0)
  ) |>
  arrange(departamento, period, tipo_dx)

print(tabla1_ign, n = Inf)

# Notifications by climatic regime (Table 2)

verificacion_tabla2_ign <- dengue_clima_ign |>
  group_by(climate_regime) |>
  summarise(
    distritos = n_distinct(ubigeo),
    notificaciones = n(),
    .groups = "drop"
  )

print(verificacion_tabla2_ign, width = Inf)

# Diagnostic classification

verificacion_diagnostico_ign <- dengue_clima_ign |>
  group_by(climate_regime, tipo_dx) |>
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  group_by(climate_regime) |>
  mutate(
    porcentaje = round(100 * n / sum(n), 1)
  ) |>
  ungroup()

print(
  verificacion_diagnostico_ign,
  n = Inf,
  width = Inf
)

# Clinical classification

verificacion_clinica_ign <- dengue_clima_ign |>
  group_by(climate_regime, diagnostic) |>
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  group_by(climate_regime) |>
  mutate(
    porcentaje = round(100 * n / sum(n), 1)
  ) |>
  ungroup()

print(
  verificacion_clinica_ign,
  n = Inf,
  width = Inf
)

# National diagnostic and clinical distribution

diagnostico_nacional <- dengue_clima_ign |>
  count(tipo_dx) |>
  mutate(
    porcentaje = round(100 * n / sum(n), 1)
  )

clinica_nacional <- dengue_clima_ign |>
  count(diagnostic) |>
  mutate(
    porcentaje = round(100 * n / sum(n), 1)
  )

print(diagnostico_nacional)
print(clinica_nacional)

# Annual clinical distribution (Figure 2)

datos_fig2 <- dengue_clima_ign |>
  mutate(
    clinical_classification = case_when(
      diagnostic == "A97.0" ~ "Without warning signs",
      diagnostic == "A97.1" ~ "With warning signs",
      diagnostic == "A97.2" ~ "Severe dengue"
    )
  ) |>
  group_by(ano, clinical_classification) |>
  summarise(
    notifications = n(),
    .groups = "drop"
  ) |>
  complete(
    ano = 2000:2025,
    clinical_classification,
    fill = list(notifications = 0)
  )

# Proportion of notifications in 2023-2024

porcentaje_2023_2024 <- 100 *
  sum(datos_fig2$notifications[
    datos_fig2$ano %in% c(2023, 2024)
  ]) /
  sum(datos_fig2$notifications)

print(porcentaje_2023_2024)

# Weekly diagnostic distribution (Figure 3)

datos_fig3 <- dengue_clima_ign |>
  filter(tipo_dx %in% c("C", "P")) |>
  mutate(
    epi_week = ifelse(semana == 53, 52, semana),
    diagnosis = ifelse(tipo_dx == "C", "Confirmed", "Probable")
  ) |>
  group_by(ano, epi_week, diagnosis) |>
  summarise(
    notifications = n(),
    .groups = "drop"
  ) |>
  complete(
    ano = 2000:2025,
    epi_week = 1:52,
    diagnosis = c("Confirmed", "Probable"),
    fill = list(notifications = 0)
  ) |>
  mutate(
    period = case_when(
      ano <= 2009 ~ "A   2000-2009",
      ano <= 2019 ~ "B   2010-2019",
      ano <= 2022 ~ "C   2020-2022",
      ano <= 2025 ~ "D   2023-2025"
    ),
    period = factor(
      period,
      levels = c(
        "A   2000-2009",
        "B   2010-2019",
        "C   2020-2022",
        "D   2023-2025"
      )
    )
  )

perfil_fig3 <- datos_fig3 |>
  group_by(period, epi_week, diagnosis) |>
  summarise(
    mean_notifications = mean(notifications),
    n_years = n_distinct(ano),
    .groups = "drop"
  )

# Assessment of epidemiological week 53

datos_revision53 <- dengue_clima_ign |>
  filter(
    tipo_dx %in% c("C", "P"),
    semana %in% c(51, 52, 53)
  ) |>
  group_by(ano, semana, tipo_dx) |>
  summarise(
    notifications = n(),
    .groups = "drop"
  ) |>
  complete(
    ano = 2000:2025,
    semana = 51:53,
    tipo_dx = c("C", "P"),
    fill = list(notifications = 0)
  ) |>
  mutate(
    period = case_when(
      ano <= 2009 ~ "2000-2009",
      ano <= 2019 ~ "2010-2019",
      ano <= 2022 ~ "2020-2022",
      ano <= 2025 ~ "2023-2025"
    ),
    diagnosis = ifelse(
      tipo_dx == "C",
      "Confirmed",
      "Probable"
    )
  )

revision_semana53_fig3 <- datos_revision53 |>
  group_by(period, diagnosis, semana) |>
  summarise(
    mean_notifications = mean(notifications),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = semana,
    values_from = mean_notifications,
    names_prefix = "week_"
  ) |>
  mutate(
    week_52_combined = week_52 + week_53,
    increase_due_to_53 = week_53,
    percentage_contribution_53 = ifelse(
      week_52_combined > 0,
      100 * week_53 / week_52_combined,
      NA_real_
    ),
    change_without_53 = week_52 - week_51,
    change_with_53 = week_52_combined - week_51
  ) |>
  arrange(period, diagnosis)

print(
  revision_semana53_fig3 |>
    mutate(across(where(is.numeric), ~ round(.x, 2))),
  n = Inf,
  width = Inf
)

# Data validation

stopifnot(
  sum(tabla1_ign$notifications) == 1065274,
  sum(verificacion_tabla2_ign$notificaciones) == 1065274,
  sum(verificacion_tabla2_ign$distritos) == 662,
  sum(datos_fig2$notifications) == 1065274,
  sum(datos_fig3$notifications) == 1065274,
  nrow(datos_fig2) == 78,
  nrow(datos_fig3) == 2704,
  nrow(perfil_fig3) == 416,
  nrow(revision_semana53_fig3) == 8,
  !anyNA(datos_fig2$clinical_classification)
)

# Save results

saveRDS(
  tabla1_ign,
  file.path(ruta_resultados, "tabla1_ign.rds")
)

saveRDS(
  list(
    distribucion = verificacion_tabla2_ign,
    diagnostico = verificacion_diagnostico_ign,
    clinica = verificacion_clinica_ign
  ),
  file.path(ruta_resultados, "verificacion_tabla2_ign.rds")
)

saveRDS(
  datos_fig2,
  file.path(ruta_resultados, "datos_fig2.rds")
)

saveRDS(
  datos_fig3,
  file.path(ruta_resultados, "datos_fig3.rds")
)

saveRDS(
  perfil_fig3,
  file.path(ruta_resultados, "perfil_fig3.rds")
)

saveRDS(
  revision_semana53_fig3,
  file.path(ruta_resultados, "revision_semana53_fig3.rds")
)

# Export descriptive tables

fwrite(
  tabla1_ign,
  "outputs/tables/Table_1_departmental_distribution.csv"
)

fwrite(
  verificacion_tabla2_ign,
  "outputs/tables/Table_2_climatic_distribution.csv"
)

fwrite(
  verificacion_diagnostico_ign,
  "outputs/tables/Table_2_diagnostic_classification.csv"
)

fwrite(
  verificacion_clinica_ign,
  "outputs/tables/Table_2_clinical_classification.csv"
)

cat("Descriptive epidemiological analysis completed.\n")
