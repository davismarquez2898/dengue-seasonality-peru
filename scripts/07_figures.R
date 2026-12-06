
library(dplyr)
library(ggplot2)
library(patchwork)
library(scales)

# Input and output directories

ruta_datos <- "data/processed"
ruta_figuras <- "outputs/figures"

dir.create(
  ruta_figuras,
  recursive = TRUE,
  showWarnings = FALSE
)

# Input data

datos_fig2 <- readRDS(
  file.path(ruta_datos, "datos_fig2.rds")
)

perfil_fig3 <- readRDS(
  file.path(ruta_datos, "perfil_fig3.rds")
)

modelos_gamma_ign <- readRDS(
  file.path(ruta_datos, "modelos_gamma_ign.rds")
)

IC_picos_ign <- readRDS(
  file.path(ruta_datos, "IC_picos_ign.rds")
)

datos_comparacion_armonicos <- readRDS(
  file.path(
    ruta_datos,
    "datos_comparacion_armonicos.rds"
  )
)

regimenes_ign <- c(
  "Rainy",
  "Very rainy",
  "Semidry",
  "Arid",
  "Semiarid"
)

# Figure 2

cat("Generating Figure 2...\n")

colores_fig2 <- c(
  "Without warning signs" = "#2166AC",
  "With warning signs" = "#D6604D",
  "Severe dengue" = "#8064A2"
)

tema_fig2 <- theme_classic(
  base_size = 11,
  base_family = "Arial"
) +
  theme(
    axis.title = element_text(
      size = 11,
      colour = "black"
    ),
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    axis.line = element_line(
      linewidth = 0.4
    ),
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    plot.tag = element_text(
      face = "bold",
      size = 14
    ),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.margin = ggplot2::margin(5, 10, 5, 5)
  )

panel_A <- datos_fig2 |>
  filter(
    clinical_classification %in% c(
      "Without warning signs",
      "With warning signs"
    )
  ) |>
  ggplot(
    aes(
      x = ano,
      y = notifications,
      colour = clinical_classification
    )
  ) +
  annotate(
    "rect",
    xmin = 2022.5,
    xmax = 2024.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "grey85",
    alpha = 0.5
  ) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_colour_manual(
    values = colores_fig2,
    breaks = c(
      "Without warning signs",
      "With warning signs"
    )
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2025, 5),
    limits = c(1999.5, 2025.5),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    labels = label_comma(),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = NULL,
    y = "Dengue notifications"
  ) +
  tema_fig2 +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

panel_B <- datos_fig2 |>
  filter(
    clinical_classification == "Severe dengue"
  ) |>
  ggplot(
    aes(
      x = ano,
      y = notifications,
      colour = clinical_classification
    )
  ) +
  annotate(
    "rect",
    xmin = 2022.5,
    xmax = 2024.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "grey85",
    alpha = 0.5
  ) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_colour_manual(
    values = colores_fig2
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2025, 5),
    limits = c(1999.5, 2025.5),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    labels = label_comma(),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = "Year",
    y = "Dengue notifications"
  ) +
  tema_fig2

figura_2 <- (panel_A / panel_B) +
  plot_layout(
    heights = c(1, 1)
  ) +
  plot_annotation(
    tag_levels = "A"
  )

ggsave(
  filename = file.path(
    ruta_figuras,
    "Fig_2.tif"
  ),
  plot = figura_2,
  device = "tiff",
  width = 19,
  height = 13,
  units = "cm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

# Figure 3

cat("Generating Figure 3...\n")

figura_3 <- ggplot(
  perfil_fig3,
  aes(
    x = epi_week,
    y = mean_notifications,
    colour = diagnosis,
    linetype = diagnosis
  )
) +
  geom_line(linewidth = 0.9) +
  facet_wrap(
    ~ period,
    ncol = 2,
    scales = "free_y"
  ) +
  scale_colour_manual(
    values = c(
      "Confirmed" = "#2166AC",
      "Probable" = "#D6604D"
    ),
    breaks = c("Confirmed", "Probable")
  ) +
  scale_linetype_manual(
    values = c(
      "Confirmed" = "solid",
      "Probable" = "dashed"
    ),
    breaks = c("Confirmed", "Probable")
  ) +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 52),
    limits = c(1, 52),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  scale_y_continuous(
    labels = scales::label_comma(),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = "Epidemiological week",
    y = "Mean weekly dengue notifications per year",
    colour = NULL,
    linetype = NULL
  ) +
  theme_classic(
    base_size = 11,
    base_family = "Arial"
  ) +
  theme(
    axis.title = element_text(
      size = 11,
      colour = "black"
    ),
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    axis.line = element_line(linewidth = 0.4),
    axis.ticks = element_line(linewidth = 0.4),
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold",
      size = 12,
      hjust = 0
    ),
    panel.spacing = grid::unit(1.2, "lines"),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    legend.key.width = grid::unit(1.2, "cm"),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.margin = ggplot2::margin(5, 10, 5, 5)
  )

ggsave(
  filename = file.path(
    ruta_figuras,
    "Fig_3.tif"
  ),
  plot = figura_3,
  device = "tiff",
  width = 19,
  height = 13,
  units = "cm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

# Figure 4

cat("Generating Figure 4...\n")

datos_fig4 <- modelos_gamma_ign |>
  rename(
    fitted_percent = predicted_percent
  ) |>
  mutate(
    climate_regime = factor(
      climate_regime,
      levels = regimenes_ign
    )
  )

picos_fig4 <- IC_picos_ign |>
  transmute(
    climate_regime = factor(
      climate_regime,
      levels = regimenes_ign
    ),
    peak_week = pico_estimado,
    lower_ci = IC95_inf,
    upper_ci = IC95_sup
  )

panel_A_fig4 <- ggplot(
  datos_fig4,
  aes(
    x = epi_week,
    colour = climate_regime
  )
) +
  geom_point(
    aes(y = mean_percent),
    size = 1.2,
    alpha = 0.35,
    show.legend = FALSE
  ) +
  geom_line(
    aes(
      y = fitted_percent,
      linetype = climate_regime
    ),
    linewidth = 1
  ) +
  scale_colour_manual(
    values = c(
      "Rainy" = "#2166AC",
      "Very rainy" = "#59B0C7",
      "Semidry" = "#C99A2E",
      "Arid" = "#C76250",
      "Semiarid" = "#8064A2"
    )
  ) +
  scale_linetype_manual(
    values = c(
      "Rainy" = "solid",
      "Very rainy" = "dashed",
      "Semidry" = "solid",
      "Arid" = "solid",
      "Semiarid" = "dotdash"
    )
  ) +
  scale_x_continuous(
    breaks = c(1, seq(5, 50, 5), 52),
    limits = c(1, 52),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    x = "Epidemiological week",
    y = "Mean weekly share (%)",
    colour = "Climatic regime",
    linetype = "Climatic regime"
  ) +
  theme_classic(
    base_size = 11,
    base_family = "Arial"
  ) +
  theme(
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    axis.title = element_text(size = 11),
    axis.line = element_line(linewidth = 0.4),
    axis.ticks = element_line(linewidth = 0.4),
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(
      size = 10,
      face = "bold"
    ),
    legend.text = element_text(size = 9),
    legend.key.width = grid::unit(0.9, "cm"),
    plot.margin = ggplot2::margin(5, 10, 5, 5)
  )

panel_B_fig4 <- ggplot(
  picos_fig4,
  aes(
    x = peak_week,
    y = climate_regime,
    colour = climate_regime
  )
) +
  geom_segment(
    aes(
      x = lower_ci,
      xend = upper_ci,
      yend = climate_regime
    ),
    linewidth = 1
  ) +
  geom_point(size = 3.2) +
  scale_colour_manual(
    values = c(
      "Rainy" = "#2166AC",
      "Very rainy" = "#59B0C7",
      "Semidry" = "#C99A2E",
      "Arid" = "#C76250",
      "Semiarid" = "#8064A2"
    )
  ) +
  scale_x_continuous(
    breaks = seq(2, 24, 2),
    limits = c(1, 24),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  labs(
    x = "Peak epidemiological week (95% CI)",
    y = NULL
  ) +
  theme_classic(
    base_size = 11,
    base_family = "Arial"
  ) +
  theme(
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    axis.title = element_text(size = 11),
    axis.line = element_line(linewidth = 0.4),
    axis.ticks = element_line(linewidth = 0.4),
    panel.grid.major.x = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    legend.position = "none",
    plot.margin = ggplot2::margin(5, 10, 5, 5)
  )

figura_4 <- (panel_A_fig4 / panel_B_fig4) +
  plot_layout(
    heights = c(1.6, 1)
  ) +
  plot_annotation(
    tag_levels = "A",
    theme = theme(
      plot.tag = element_text(
        face = "bold",
        size = 14,
        family = "Arial"
      )
    )
  )

ggsave(
  filename = file.path(
    ruta_figuras,
    "Fig_4.tif"
  ),
  plot = figura_4,
  device = "tiff",
  width = 19,
  height = 15,
  units = "cm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

# Supplementary Figure S2

cat("Generating Supplementary Figure S2...\n")

datos_figura_s2 <- datos_comparacion_armonicos |>
  mutate(
    climate_regime = factor(
      climate_regime,
      levels = regimenes_ign,
      labels = c(
        "A. Rainy",
        "B. Very rainy",
        "C. Semidry",
        "D. Arid",
        "E. Semiarid"
      )
    )
  )

figura_s2 <- ggplot(
  datos_figura_s2,
  aes(x = epi_week)
) +
  geom_point(
    aes(y = mean_percent),
    colour = "grey40",
    size = 1.4
  ) +
  geom_line(
    aes(
      y = predicted_percent,
      colour = "First-order harmonic",
      linetype = "First-order harmonic"
    ),
    linewidth = 0.75
  ) +
  geom_line(
    aes(
      y = predicted_percent_2,
      colour = "Second-order harmonic",
      linetype = "Second-order harmonic"
    ),
    linewidth = 0.75
  ) +
  facet_wrap(
    ~ climate_regime,
    ncol = 2,
    scales = "fixed"
  ) +
  scale_colour_manual(
    values = c(
      "First-order harmonic" = "#2166AC",
      "Second-order harmonic" = "#B2182B"
    )
  ) +
  scale_linetype_manual(
    values = c(
      "First-order harmonic" = "solid",
      "Second-order harmonic" = "dashed"
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 13, 26, 39, 52),
    limits = c(1, 52),
    expand = expansion(mult = 0.025)
  ) +
  scale_y_continuous(
    breaks = seq(0, 7, 1),
    limits = c(0, 7),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = "Epidemiological week",
    y = "Mean weekly share of annual notifications (%)",
    colour = NULL,
    linetype = NULL
  ) +
  theme_classic(
    base_size = 10,
    base_family = "Arial"
  ) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      size = 11,
      face = "bold",
      hjust = 0,
      colour = "black"
    ),
    axis.title = element_text(
      size = 11,
      colour = "black"
    ),
    axis.text = element_text(
      size = 9,
      colour = "black"
    ),
    axis.line = element_line(
      linewidth = 0.4,
      colour = "black"
    ),
    axis.ticks = element_line(
      linewidth = 0.4
    ),
    panel.spacing = grid::unit(1, "lines"),
    legend.position = "bottom",
    legend.text = element_text(
      size = 9
    ),
    legend.key.width = grid::unit(1.2, "cm"),
    plot.margin = ggplot2::margin(8, 8, 8, 8),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

ggsave(
  filename = file.path(
    ruta_figuras,
    "S2_Fig.tif"
  ),
  plot = figura_s2,
  device = ragg::agg_tiff,
  width = 19,
  height = 15,
  units = "cm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

# Save figure objects

saveRDS(
  figura_2,
  file.path(ruta_datos, "figura_2.rds")
)

saveRDS(
  figura_3,
  file.path(ruta_datos, "figura_3.rds")
)

saveRDS(
  figura_4,
  file.path(ruta_datos, "figura_4.rds")
)

saveRDS(
  figura_s2,
  file.path(ruta_datos, "figura_s2_armonicos.rds")
)

# Validate exported files

archivos_figuras <- file.path(
  ruta_figuras,
  c(
    "Fig_2.tif",
    "Fig_3.tif",
    "Fig_4.tif",
    "S2_Fig.tif"
  )
)

stopifnot(
  all(file.exists(archivos_figuras)),
  all(file.info(archivos_figuras)$size > 0)
)

cat("Figure generation completed.\n")
