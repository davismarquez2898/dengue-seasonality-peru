
library(sf)
library(dplyr)
library(data.table)

# Input data

dengue <- readRDS("data/processed/dengue_original.rds")
ubigeos_dengue <- sort(unique(dengue$ubigeo))

ruta_resultados <- "data/processed"

# SENAMHI climate layer

sf_use_s2(TRUE)

clima_original <- st_read(
  "data/raw/senamhi/05_01_001_03_001_512_2021_00_00.shp"
)

clima <- clima_original

clima$codigo <- iconv(
  clima_original$codigo,
  from = "latin1",
  to = "UTF-8"
)

clima$descripcio <- iconv(
  clima_original$descripcio,
  from = "latin1",
  to = "UTF-8"
)

clima <- st_make_valid(clima)

categorias_especiales <- c(
  "Lago Junín",
  "Lago Titicaca",
  "Glaciar",
  "Loma"
)

clima$es_categoria_especial <-
  clima$codigo %in% categorias_especiales

sf_use_s2(FALSE)

idx <- which(clima$codigo == "C (o , i) C'")

st_geometry(clima)[idx] <-
  st_make_valid(st_geometry(clima)[idx])

sf_use_s2(TRUE)

idx <- which(!st_is_valid(clima))

sf_use_s2(FALSE)

st_geometry(clima)[idx] <- st_make_valid(
  st_geometry(clima)[idx],
  geos_method = "valid_linework"
)

validez_geos <- st_is_valid(clima)

sf_use_s2(TRUE)

validez_s2 <- st_is_valid(clima)

clima_proyectado <- st_transform(clima, crs = 6933)

stopifnot(
  nrow(clima_proyectado) == 41,
  all(st_is_valid(clima_proyectado)),
  !any(st_is_empty(clima_proyectado))
)

saveRDS(
  clima_proyectado,
  file.path(ruta_resultados, "clima_senamhi_validado.rds")
)

# IGN district boundaries

distritos_ign <- st_read("data/raw/ign/DISTRITOS.shp")

stopifnot(
  nrow(distritos_ign) == 1891,
  !anyDuplicated(distritos_ign$UBIGEO),
  !anyNA(distritos_ign$UBIGEO),
  all(st_is_valid(distritos_ign)),
  !any(st_is_empty(distritos_ign))
)

distritos_ign_dengue <- distritos_ign |>
  filter(UBIGEO %in% ubigeos_dengue) |>
  arrange(UBIGEO)

distritos_ign_proyectados <- st_transform(
  distritos_ign_dengue,
  crs = 6933
)

stopifnot(
  nrow(distritos_ign_proyectados) == 662,
  setequal(distritos_ign_proyectados$UBIGEO, ubigeos_dengue),
  all(st_is_valid(distritos_ign_proyectados)),
  !any(st_is_empty(distritos_ign_proyectados))
)

saveRDS(
  distritos_ign_proyectados,
  file.path(ruta_resultados, "distritos_ign_validado.rds")
)

# Spatial intersection

distritos_base_ign <- distritos_ign_proyectados[, "UBIGEO"]
clima_base <- clima_proyectado[, "codigo"]

carpeta_ign <- file.path(
  ruta_resultados,
  "intersecciones_clima_IGN"
)

dir.create(
  carpeta_ign,
  recursive = TRUE,
  showWarnings = FALSE
)

bloques_ign <- split(
  seq_len(nrow(distritos_base_ign)),
  ceiling(seq_len(nrow(distritos_base_ign)) / 10)
)

for (i in seq_along(bloques_ign)) {
  
  archivo <- file.path(
    carpeta_ign,
    sprintf("bloque_%03d.rds", i)
  )
  
  distritos_bloque <- distritos_base_ign[
    bloques_ign[[i]], ]
  
  candidatos <- st_intersects(
    distritos_bloque,
    clima_base
  )
  
  indices_clima <- sort(
    unique(unlist(candidatos))
  )
  
  inter <- suppressWarnings(
    st_intersection(
      distritos_bloque,
      clima_base[indices_clima, ]
    )
  )
  
  inter$area_km2 <- as.numeric(st_area(inter)) / 1e6
  
  resultado <- inter |>
    st_drop_geometry() |>
    group_by(UBIGEO, codigo) |>
    summarise(
      area_km2 = sum(area_km2),
      .groups = "drop"
    )
  
  saveRDS(resultado, archivo)
  
  cat("Block", i, "of", length(bloques_ign), "\n")
  
  gc(verbose = FALSE)
}

archivos_bloques_ign <- file.path(
  carpeta_ign,
  sprintf("bloque_%03d.rds", seq_along(bloques_ign))
)

stopifnot(
  length(archivos_bloques_ign) == 67,
  all(file.exists(archivos_bloques_ign))
)

tabla_climas_ign <- bind_rows(
  lapply(archivos_bloques_ign, readRDS)
)

saveRDS(
  tabla_climas_ign,
  file.path(ruta_resultados, "tabla_climas_ign.rds")
)

# Climatic coverage

tabla_climas_reales_ign <- tabla_climas_ign |>
  filter(
    !codigo %in% categorias_especiales,
    area_km2 > 0
  )

tabla_especiales_ign <- tabla_climas_ign |>
  filter(
    codigo %in% categorias_especiales,
    area_km2 > 0
  )

areas_ign <- data.frame(
  UBIGEO = distritos_ign_proyectados$UBIGEO,
  area_distrito_km2 = as.numeric(
    st_area(distritos_ign_proyectados)
  ) / 1e6
)

areas_climaticas_ign <- tabla_climas_reales_ign |>
  group_by(UBIGEO) |>
  summarise(
    area_clasificada_km2 = sum(area_km2),
    .groups = "drop"
  )

areas_especiales_ign <- tabla_especiales_ign |>
  group_by(UBIGEO) |>
  summarise(
    area_especial_km2 = sum(area_km2),
    .groups = "drop"
  )

cobertura_ign <- areas_ign |>
  left_join(areas_climaticas_ign, by = "UBIGEO") |>
  left_join(areas_especiales_ign, by = "UBIGEO") |>
  mutate(
    area_clasificada_km2 = coalesce(area_clasificada_km2, 0),
    area_especial_km2 = coalesce(area_especial_km2, 0),
    porcentaje_climatico =
      100 * area_clasificada_km2 / area_distrito_km2,
    porcentaje_especial =
      100 * area_especial_km2 / area_distrito_km2,
    porcentaje_cobertura_total =
      porcentaje_climatico + porcentaje_especial
  )

# Predominant climatic type

ranking_climatico_ign <- tabla_climas_reales_ign |>
  group_by(UBIGEO) |>
  arrange(desc(area_km2), codigo, .by_group = TRUE) |>
  mutate(posicion = row_number()) |>
  ungroup()

clima_principal_ign <- ranking_climatico_ign |>
  filter(posicion == 1) |>
  transmute(
    UBIGEO,
    clima_dominante = codigo,
    area_dominante_km2 = area_km2
  )

tabla_mapa_ign <- clima_principal_ign |>
  transmute(
    ubigeo = UBIGEO,
    clima_original = clima_dominante,
    climate_regime = case_when(
      grepl("^A", clima_dominante) ~ "Very rainy",
      grepl("^B", clima_dominante) ~ "Rainy",
      grepl("^C", clima_dominante) ~ "Semidry",
      grepl("^D", clima_dominante) ~ "Semiarid",
      grepl("^E", clima_dominante) ~ "Arid",
      TRUE ~ NA_character_
    )
  )

# Putina overlap correction

distrito_revision <- distritos_ign_proyectados |>
  filter(UBIGEO == "211001")

inter_revision <- suppressWarnings(
  st_intersection(
    distrito_revision[, "UBIGEO"],
    clima_proyectado[, "codigo"]
  )
)

area_sumada <- sum(
  as.numeric(st_area(inter_revision))
) / 1e6

area_union <- as.numeric(
  st_area(st_union(st_geometry(inter_revision)))
) / 1e6

area_distrito <- as.numeric(
  st_area(distrito_revision)
) / 1e6

cobertura_ign_corregida <- cobertura_ign |>
  mutate(
    area_clasificada_km2 = if_else(
      UBIGEO == "211001",
      area_union,
      area_clasificada_km2
    ),
    porcentaje_climatico =
      100 * area_clasificada_km2 / area_distrito_km2,
    porcentaje_cobertura_total =
      porcentaje_climatico + porcentaje_especial
  )

# Climatic predominance

predominio_climatico_ign <- clima_principal_ign |>
  left_join(
    cobertura_ign_corregida |>
      select(
        UBIGEO,
        area_distrito_km2,
        area_clasificada_km2
      ),
    by = "UBIGEO"
  ) |>
  mutate(
    porcentaje_dominante_clasificado =
      100 * area_dominante_km2 / area_clasificada_km2,
    porcentaje_dominante_total =
      100 * area_dominante_km2 / area_distrito_km2
  ) |>
  left_join(
    tabla_mapa_ign |>
      select(ubigeo, climate_regime),
    by = c("UBIGEO" = "ubigeo")
  )

# Epidemiological linkage

stopifnot(
  nrow(tabla_mapa_ign) == 662,
  !anyDuplicated(tabla_mapa_ign$ubigeo),
  !anyNA(tabla_mapa_ign$climate_regime),
  setequal(tabla_mapa_ign$ubigeo, ubigeos_dengue)
)

dengue_clima_ign <- dengue |>
  left_join(tabla_mapa_ign, by = "ubigeo")

stopifnot(
  nrow(dengue_clima_ign) == 1065274,
  !anyNA(dengue_clima_ign$climate_regime)
)

resumen_climatico_ign <- dengue_clima_ign |>
  group_by(climate_regime) |>
  summarise(
    distritos = n_distinct(ubigeo),
    notificaciones = n(),
    .groups = "drop"
  )

print(resumen_climatico_ign)

summary(cobertura_ign_corregida$porcentaje_climatico)

summary(
  predominio_climatico_ign$porcentaje_dominante_clasificado
)

# Save results

saveRDS(
  cobertura_ign_corregida,
  file.path(ruta_resultados, "cobertura_ign_corregida.rds")
)

saveRDS(
  tabla_mapa_ign,
  file.path(ruta_resultados, "clasificacion_climatica_ign.rds")
)

saveRDS(
  predominio_climatico_ign,
  file.path(ruta_resultados, "predominio_climatico_ign.rds")
)

saveRDS(
  dengue_clima_ign,
  file.path(ruta_resultados, "dengue_clima_ign.rds")
)
