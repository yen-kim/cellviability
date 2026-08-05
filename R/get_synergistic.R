#' Calculate and Optionally Visualize Drug Synergy
#'
#' @param data Data frame containing the columns
#' `block_id`, `drug1`, `drug2`, `conc1`, `conc2`, `response`, and `conc_unit`.
#' @param model Synergy model to calculate.
#' One of `"all"`, `"ZIP"`, `"HSA"`,
#' `"Bliss"`, or `"Loewe"`.
#' @param plot Plot type.
#' One of `"no"`, `"heatmap"`,
#' `"contour"`, or `"surface"`.
#'
#' @return
#' If `plot_type = "no"`,
#' a data frame containing synergy scores.
#'
#' Otherwise, a list containing:
#' \itemize{
#' \item `data`
#' \item one or more plot objects
#' }
#'
#' @export
#'
#' @examples
#' data("sample_df_synergy")
#'
#' synergy_all_res <- get_synergistic(
#' sample_df_synergy,
#' model = "all",
#' plot = "no"
#' )
#'
#' synergy_zip_res <- get_synergistic(
#' sample_df_synergy,
#' model = "ZIP",
#' plot = "heatmap"
#' )
get_synergistic <- function(
		data,
		model = c("all", "ZIP", "HSA", "Bliss", "Loewe"),
		plot = c("no", "heatmap", "contour", "surface")
) {

	model <- match.arg(model)
	plot_type <- match.arg(plot)

	# Reshape and calculate synergy
	res <- synergyfinder::ReshapeData(
		data = data,
		data_type = "viability",
		impute = TRUE,
		noise = TRUE,
		seed = 1
	)

	methods <- if (model == "all") {
		c("ZIP", "HSA", "Bliss", "Loewe")
	} else {
		model
	}

	res <- synergyfinder::CalculateSynergy(
		data = res,
		method = methods,
		correct_baseline = "non"
	)

	scores <- res$synergy_scores

	if (model == "all") {

		selected_table <- scores

	} else {

		pattern <- paste0("conc|drug|block|", model)

		selected_table <- scores[
			,
			grepl(
				pattern,
				colnames(scores),
				ignore.case = TRUE
			),
			drop = FALSE
		]
	}

	if (plot_type == "no") {
		return(selected_table)
	}

	plot_func <- switch(
		plot_type,
		heatmap = synergyfinder::Plot2DrugHeatmap,
		contour = synergyfinder::Plot2DrugContour,
		surface = synergyfinder::Plot2DrugSurface
	)

	models_to_plot <- if (model == "all") {
		c("ZIP", "HSA", "Bliss", "Loewe")
	} else {
		model
	}

	plot_list <- lapply(models_to_plot, function(m) {

		plot_func(
			data = res,
			plot_block = 1,
			drugs = c(1, 2),
			plot_value = paste0(m, "_synergy"),
			dynamic = FALSE
		)
	})

	names(plot_list) <- paste0(
		"plot_",
		tolower(models_to_plot)
	)

	return(
		c(
			list(data = selected_table),
			plot_list
		)
	)
}
