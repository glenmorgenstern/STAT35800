# run_all.R -- reproduce the full analysis from data-raw/ (about 2-3 minutes)
# Delete files in output/models/ to force models to refit.
scripts <- c("01_svm_crosswalk.R", "02_build_panel.R", "03_maps.R",
             "04_models.R", "05_lincoln_park.R", "06_forecast_diagnostics.R",
             "07_ar1_sensitivity.R")
for (s in scripts) {
  message("\n==== ", s, " ====")
  source(here::here("R", s), echo = FALSE)
}
