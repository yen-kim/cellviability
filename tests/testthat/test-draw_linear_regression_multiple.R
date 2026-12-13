multi_preds <- function() sample_fit_multiple_results$predictions

# sample_df_multiple contains Concentration == 0, which triggers the
# documented log-scale warning; this wrapper asserts it and returns the plot.
draw_multi <- function(...) {
	expect_warning(
		p <- draw_linear_regression_multiple(
			data = sample_df_multiple,
			predictions = multi_preds(),
			...
		),
		"Non-positive concentration values detected"
	)
	p
}

test_that("draw_linear_regression_multiple validates its inputs", {
	expect_error(
		draw_linear_regression_multiple(data = "x", predictions = multi_preds()),
		"'data' must be a data.frame"
	)
	expect_error(
		draw_linear_regression_multiple(sample_df_multiple, predictions = NULL),
		"'predictions' must be a data.frame"
	)
	expect_error(
		draw_linear_regression_multiple(
			sample_df_multiple[c("Concentration", "Viability")],
			multi_preds()
		),
		"Missing required columns in 'data': Sample"
	)
	expect_error(
		draw_linear_regression_multiple(
			sample_df_multiple,
			multi_preds()[c("Concentration", "Sample")]
		),
		"Missing required columns in 'predictions': PredictedViability"
	)
})

test_that("draw_linear_regression_multiple validates legend_pos", {
	expect_error(
		draw_linear_regression_multiple(
			sample_df_multiple, multi_preds(), legend_pos = "top"
		),
		"'legend_pos' must be a numeric vector of length 2"
	)
	expect_error(
		draw_linear_regression_multiple(
			sample_df_multiple, multi_preds(), legend_pos = c(0.1, 0.2, 0.3)
		),
		"'legend_pos' must be a numeric vector of length 2"
	)
})

test_that("draw_linear_regression_multiple warns only on a log axis", {
	expect_warning(
		draw_linear_regression_multiple(sample_df_multiple, multi_preds()),
		"Non-positive concentration values detected"
	)
	expect_no_warning(
		draw_linear_regression_multiple(
			sample_df_multiple, multi_preds(), log_x = FALSE
		)
	)
})

test_that("draw_linear_regression_multiple builds a plot coloured by Sample", {
	p <- draw_multi(label_x = "Dose", label_y = "Survival", label_legend = "Drug")

	expect_true(inherits(p, "ggplot"))
	expect_identical(layer_geoms(p), c("GeomPoint", "GeomLine", "GeomHline"))
	expect_match(paste(deparse(p$mapping$colour), collapse = ""), "Sample")
	expect_identical(p$labels$x, "Dose")
	expect_identical(p$labels$y, "Survival")
	expect_identical(p$labels$colour, "Drug")

	built <- suppressWarnings(ggplot2::ggplot_build(p))
	expect_length(unique(built$data[[1]]$colour), 3)
})

test_that("draw_linear_regression_multiple applies custom colours", {
	my_colors <- c(Drug_A = "#000000", Drug_B = "#ff006e", Drug_C = "#8338ec")
	p <- draw_multi(custom_colors = my_colors)

	built <- suppressWarnings(ggplot2::ggplot_build(p))
	point_cols <- unique(built$data[[1]]$colour)
	expect_setequal(point_cols, unname(my_colors))

	# Colour per sample matches the named vector
	pts <- built$data[[1]]
	expect_true(all(pts$colour[pts$group == 1] == my_colors[["Drug_A"]]))
})

test_that("draw_linear_regression_multiple uses a linear x axis when log_x = FALSE", {
	p <- draw_linear_regression_multiple(
		sample_df_multiple, multi_preds(), log_x = FALSE
	)
	sc <- p$scales$get_scales("x")
	tr <- if (!is.null(sc$transformation)) sc$transformation else sc$trans
	expect_identical(tr$name, "identity")
	expect_no_error(ggplot2::ggplot_build(p))
})
