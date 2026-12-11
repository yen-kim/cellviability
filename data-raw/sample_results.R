# Regenerate the derived example objects in data/ from the raw sample
# datasets, using the package's current code.
#
# Run from the package root:
#   source("data-raw/sample_results.R")
#
# Raw inputs (not modified here): sample_df_single, sample_df_multiple,
# sample_df_synergy.

pkgload::load_all(".", quiet = TRUE)

save_rda <- function(name, value) {
	assign(name, value)
	save(
		list = name,
		file = file.path("data", paste0(name, ".rda")),
		compress = "bzip2"
	)
}

# Drop the function-call environment from the saved ggplot objects to keep
# the .rda files smaller.
strip_env <- function(p) {
	p$plot_env <- globalenv()
	p
}

# ---- Single dose-response ------------------------------------------------
sample_fit_single_results <- get_fitting_model_single(
	sample_df_single,
	output = "both"
)

sample_plot_single <- draw_linear_regression(
	data = sample_df_single,
	predictions = sample_fit_single_results$predictions,
	color_point = "#2a9d8f",
	size_point = 1.5,
	alpha_point = 0.9,
	color_line = "#e74c3c",
	width_line = 1.2,
	label_x = "Concentration (nM)",
	label_y = "Cell Viability (%)",
	log_x = TRUE
)

# ---- Multiple dose-response ----------------------------------------------
# Drug_C never drops below 50% viability, so its IC50 is NaN and drc warns.
sample_fit_multiple_results <- suppressWarnings(
	get_fitting_model_multiple(
		sample_df_multiple,
		output = "both"
	)
)

# sample_df_multiple contains Concentration == 0, which triggers the
# log-scale warning.
sample_plot_multiple <- suppressWarnings(
	draw_linear_regression_multiple(
		data = sample_df_multiple,
		predictions = sample_fit_multiple_results$predictions,
		custom_colors = c(
			Drug_A = "black",
			Drug_B = "#ff006e",
			Drug_C = "#8338ec"
		),
		label_x = "Concentration (nM)",
		label_y = "Cell Viability (%)",
		log_x = TRUE
	)
)

# ---- P-values --------------------------------------------------------------
sample_pvalue_multiple <- get_pvalue(
	sample_df_multiple,
	method = "anova"
)

# ---- Save ------------------------------------------------------------------
save_rda("sample_fit_single_results", sample_fit_single_results)
save_rda("sample_plot_single", strip_env(sample_plot_single))
save_rda("sample_fit_multiple_results", sample_fit_multiple_results)
save_rda("sample_plot_multiple", strip_env(sample_plot_multiple))
save_rda("sample_pvalue_multiple", sample_pvalue_multiple)
