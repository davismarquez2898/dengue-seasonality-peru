
# Run the complete analytical workflow

scripts <- c(
  "01_data_import_quality_control.R",
  "02_spatial_climate_classification.R",
  "03_descriptive_epidemiological_analysis.R",
  "04_harmonic_regression_bootstrap.R",
  "05_circular_statistics.R",
  "06_sensitivity_analyses.R",
  "07_figures.R"
)

for (script in scripts) {
  message("\nRunning: ", script)

  source(
    file.path("scripts", script),
    echo = FALSE,
    print.eval = FALSE
  )
}

message("\nComplete analytical workflow finished.")
