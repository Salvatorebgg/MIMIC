args <- commandArgs(trailingOnly = TRUE)
input <- if (length(args) >= 1) args[[1]] else ""
out_dir <- if (length(args) >= 2) args[[2]] else "outputs"

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

mimic <- if (nzchar(input)) {
  read_user_data(input, basename(input))
} else {
  load_demo_mimic()
}
mapping <- auto_detect_mimic_columns(mimic)
result <- analyze_mimic(mimic, mapping, exposure_type = "lactate", outcome_type = "icu_death", min_age = 18)

write_csv_excel(result$clean$analysis, file.path(out_dir, "mimic_clean_analysis_ready.csv"))
write_csv_excel(result$table1, file.path(out_dir, "mimic_table1.csv"))
write_csv_excel(result$model$table, file.path(out_dir, "mimic_model_ladder.csv"))
write_csv_excel(result$forest, file.path(out_dir, "mimic_subgroup_forest_table.csv"))
write_csv_excel(result$sensitivity, file.path(out_dir, "mimic_sensitivity_table.csv"))
writeLines(cleaning_report_lines(result), file.path(out_dir, "mimic_cleaning_report.txt"), useBytes = TRUE)
writeLines(analysis_report_lines(result), file.path(out_dir, "mimic_analysis_report.txt"), useBytes = TRUE)
writeLines(manuscript_text_lines(result), file.path(out_dir, "mimic_manuscript_draft.txt"), useBytes = TRUE)

open_plot_device(file.path(out_dir, "figure_cohort_flow.png"), width = 3600, height = 2500, res = 360)
draw_flow_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_variable_completeness.png"), width = 3600, height = 2400, res = 360)
draw_missingness_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_event_burden.png"), width = 3800, height = 2500, res = 360)
draw_event_burden_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_exposure_distribution.png"), width = 3700, height = 2400, res = 360)
draw_exposure_distribution_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_clinical_profile_matrix.png"), width = 3900, height = 2900, res = 360)
draw_clinical_profile_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_organ_support_profile.png"), width = 3900, height = 2700, res = 360)
draw_support_profile_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_age_sofa_risk_gradient.png"), width = 3900, height = 2400, res = 360)
draw_severity_gradient_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_los_distribution.png"), width = 3900, height = 2500, res = 360)
draw_los_distribution_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_biomarker_correlation.png"), width = 3800, height = 3300, res = 360)
draw_biomarker_correlation_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_model_ladder.png"), width = 3700, height = 2400, res = 360)
draw_model_ladder_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_rcs_curve.png"), width = 3700, height = 2400, res = 360)
draw_rcs_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_subgroup_forest.png"), width = 3700, height = 2700, res = 360)
draw_forest_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_sensitivity_forest.png"), width = 3700, height = 2400, res = 360)
draw_sensitivity_plot(result)
dev.off()

message("MIMIC pipeline finished: ", normalizePath(out_dir, winslash = "/", mustWork = TRUE))
