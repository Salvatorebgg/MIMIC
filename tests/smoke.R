# MIMIC smoke test
stopifnot(requireNamespace("shiny", quietly = TRUE))

app_dir <- dirname(dirname(normalizePath("tests/smoke.R")))
setwd(app_dir)

message("Sourcing data.R ...")
source(file.path("R", "data.R"), encoding = "UTF-8")

message("Sourcing analysis.R ...")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

message("Testing make_example_mimic ...")
df <- make_example_mimic(300)
stopifnot(nrow(df) == 300)
stopifnot("aki_binary" %in% names(df))
stopifnot("icu_death" %in% names(df))

message("Testing auto_detect_mimic_columns ...")
mapping <- auto_detect_mimic_columns(df)
stopifnot(nzchar(mapping$subject_id))
stopifnot(nzchar(mapping$aki_binary))
stopifnot(nzchar(mapping$icu_death))

message("Testing analyze_mimic ...")
result <- analyze_mimic(df, mapping, "lactate", "icu_death")
stopifnot(result$clean$analysis_n > 0)
stopifnot(!is.null(result$table1))
stopifnot(!is.null(result$model$table))
stopifnot(!is.null(result$rcs))
stopifnot(isTRUE(result$rcs$ok))
stopifnot(!is.null(result$forest))
stopifnot(!is.null(result$sensitivity))
stopifnot(!is.null(result$clinical_profile))
stopifnot(!is.null(result$support_profile))
stopifnot(!is.null(result$event_burden))
stopifnot(!is.null(result$severity_gradient))
stopifnot(!is.null(result$biomarker_correlation))
stopifnot(!is.null(result$los_profile))
stopifnot(!is.null(result$paper$abstract))

aki_result <- analyze_mimic(df, mapping, "aki", "icu_death")
stopifnot(isTRUE(aki_result$rcs$ok))

message("Testing plots ...")
if (plot_pkg_ready()) {
  tf <- tempfile(fileext = ".png")
  png(tf, width = 800, height = 600)
  print(draw_flow_plot(result))
  dev.off()
  stopifnot(file.size(tf) > 100)
  unlink(tf)

  tf <- tempfile(fileext = ".png")
  png(tf, width = 900, height = 700)
  print(draw_clinical_profile_plot(result, preview = TRUE))
  dev.off()
  stopifnot(file.size(tf) > 100)
  unlink(tf)
}

message("All smoke tests passed.")
