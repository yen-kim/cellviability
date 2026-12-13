x_trans_name <- function(p) {
	sc <- p$scales$get_scales("x")
	tr <- if (!is.null(sc$transformation)) sc$transformation else sc$trans
	tr$name
}

test_that("draw_linear_regression validates its inputs", {
	preds <- sample_fit_single_results$predictions

	expect_error(
		draw_linear_regression(data = 1:3, predictions = preds),
		"'data' must be a data.frame"
	)
	expect_error(
		draw_linear_regression(data = sample_df_single, predictions = list()),
		"'predictions' must be a data.frame"
	)
	expect_error(
		draw_linear_regression(
			data = sample_df_single["Concentration"],
			predictions = preds
		),
		"Missing required columns in 'data': Viability"
	)
	expect_error(
		draw_linear_regression(
			data = sample_df_single,
			predictions = data.frame(x = 1)
		),
		"Missing required columns in 'predictions': Concentration, PredictedViability"
	)
})

test_that("draw_linear_regression warns about non-positive concentrations on a log axis", {
	d <- data.frame(Concentration = c(0, 1, 10), Viability = c(100, 60, 20))
	pr <- data.frame(Concentration = c(1, 10), PredictedViability = c(60, 20))

	expect_warning(
		draw_linear_regression(d, pr, log_x = TRUE),
		"Non-positive concentration values detected"
	)
	expect_no_warning(draw_linear_regression(d, pr, log_x = FALSE))
})

test_that("draw_linear_regression builds the expected plot", {
	p <- draw_linear_regression(
		data = sample_df_single,
		predictions = sample_fit_single_results$predictions,
		label_x = "Dose",
		label_y = "Survival"
	)

	expect_true(inherits(p, "ggplot"))
	expect_identical(layer_geoms(p), c("GeomPoint", "GeomLine", "GeomHline"))
	expect_equal(p$layers[[3]]$data$yintercept, 50)
	expect_identical(x_trans_name(p), "log-10")
	expect_identical(p$labels$x, "Dose")
	expect_identical(p$labels$y, "Survival")

	expect_no_error(ggplot2::ggplot_build(p))
})

test_that("draw_linear_regression applies point and line styling", {
	p <- draw_linear_regression(
		data = sample_df_single,
		predictions = sample_fit_single_results$predictions,
		color_point = "#000000",
		size_point = 3,
		alpha_point = 0.5,
		color_line = "#ff0000",
		width_line = 2
	)

	expect_identical(p$layers[[1]]$aes_params$colour, "#000000")
	expect_equal(p$layers[[1]]$aes_params$size, 3)
	expect_equal(p$layers[[1]]$aes_params$alpha, 0.5)
	expect_identical(p$layers[[2]]$aes_params$colour, "#ff0000")
	expect_equal(p$layers[[2]]$aes_params$linewidth, 2)
})

test_that("draw_linear_regression uses a linear x axis when log_x = FALSE", {
	p <- draw_linear_regression(
		data = sample_df_single,
		predictions = sample_fit_single_results$predictions,
		log_x = FALSE
	)

	expect_identical(x_trans_name(p), "identity")
	expect_no_error(ggplot2::ggplot_build(p))
})
