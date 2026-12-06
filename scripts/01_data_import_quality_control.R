
library(data.table)

# Data import

dengue_original <- fread(
  file = "data/raw/cdc/datos_abiertos_vigilancia_dengue.csv",
  sep = ",",
  encoding = "UTF-8",
  colClasses = c(ubigeo = "character"),
  showProgress = TRUE
)

dim(dengue_original)
names(dengue_original)

# Data quality assessment

dengue_original[, .N, by = tipo_dx]
dengue_original[, .N, by = diagnostic]
dengue_original[, .N, by = .(enfermedad, diagnostic)]

dengue_original[, lapply(.SD, function(x) sum(is.na(x)))]

dengue_original[!ano %in% 2000:2025, .N]
dengue_original[!semana %in% 1:53, .N]
dengue_original[!grepl("^[0-9]{6}$", ubigeo), .N]

dengue_original[
  trimws(departamento) == "" |
    trimws(provincia) == "" |
    trimws(distrito) == "" |
    trimws(ubigeo) == "",
  .N
]

# Import warning assessment

dengue_original[
  grepl("PSJE. VICTORIA", localidad, fixed = TRUE) &
    distrito == "PUNCHANA" &
    ano == 2004
]

# Annual distribution

resumen_anual <- dengue_original[
  , .(
    primera_semana = min(semana),
    ultima_semana = max(semana),
    semanas_registradas = uniqueN(semana),
    notificaciones = .N
  ),
  by = ano
][order(ano)]

print(resumen_anual)

setdiff(
  1:53,
  unique(dengue_original[ano == 2025, semana])
)

# Exact row matching

n_registros <- nrow(dengue_original)
n_unicos <- uniqueN(dengue_original)
n_coincidencias <- sum(duplicated(dengue_original))

resumen_calidad <- data.table(
  notifications = n_registros,
  unique_rows = n_unicos,
  exact_row_matches = n_coincidencias,
  exact_row_matches_pct = 100 * n_coincidencias / n_registros,
  districts = uniqueN(dengue_original$ubigeo)
)

print(resumen_calidad)

# Data validation

stopifnot(
  nrow(dengue_original) == 1065274,
  ncol(dengue_original) == 15,
  uniqueN(dengue_original$ubigeo) == 662,
  all(dengue_original$ano %in% 2000:2025),
  all(dengue_original$semana %in% 1:53),
  all(grepl("^[0-9]{6}$", dengue_original$ubigeo)),
  all(dengue_original$tipo_dx %in% c("C", "P"))
)

# Save data

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  dengue_original,
  "data/processed/dengue_original.rds",
  compress = "gzip"
)

dengue <- copy(dengue_original)
print(resumen_calidad)
file.exists("data/processed/dengue_original.rds")
