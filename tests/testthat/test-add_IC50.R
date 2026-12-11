test_that("add_IC50 validates its inputs", {
	expect_error(
		add_IC50(plot = "not a plot", ic50 = 1),
		"'plot' must be a ggplot object"
	)
	expect_error(
		add_IC50(plot = make_base_plot(), ic50 = numeric(0)),
		"'ic50' must contain at least one value"
	)
})

test_that("add_IC50 warns and returns the plot unchanged for NA IC50", {
	p <- make_base_plot()
	expect_warning(
		out <- add_IC50(p, ic50 = NA_real_),
		"IC50 estimate is NA"
	)
	expect_identical(out, p)

	# NA matrix as returned by get_fitting_model_single() on failure
	na_mat <- matrix(c(NA_real_, NA_real_), nrow = 1)
	expect_warning(out2 <- add_IC50(p, ic50 = na_mat), "IC50 estimate is NA")
	expect_identical(out2, p)
})

test_that("add_IC50 adds vline, hline and text layers to the bundled plot", {
	ic50 <- sample_fit_single_results$ic50
	n_before <- length(sample_plot_single$layers)

	p <- add_IC50(sample_plot_single, ic50 = ic50)

	expect_true(inherits(p, "ggplot"))
	expect_length(p$layers, n_before + 3)
	expect_identical(
		utils::tail(layer_geoms(p), 3),
		c("GeomVline", "GeomHline", "GeomText")
	)

	n <- length(p$layers)
	ic50_val <- as.numeric(ic50)[1]
	expect_equal(p$layers[[n - 2]]$data$xintercept, ic50_val)
	expect_equal(p$layers[[n - 1]]$data$yintercept, 50)
	expect_identical(
		layer_label(p$layers[[n]]),
		paste("IC50 =", format(signif(ic50_val, 3)), "nM")
	)
})

test_that("add_IC50 uses only the first value and honours unit / position", {
	p <- add_IC50(
		make_base_plot(),
		ic50 = c(12.3456, 99),
		unit = "uM",
		x_pos = 3,
		y_pos = 80
	)
	text_layer <- p$layers[[length(p$layers)]]

	expect_identical(layer_label(text_layer), "IC50 = 12.3 uM")
	expect_equal(text_layer$data$x, 3)
	expect_equal(text_layer$data$y, 80)
	expect_equal(p$layers[[length(p$layers) - 2]]$data$xintercept, 12.3456)

	# The plot still renders
	expect_no_error(ggplot2::ggplot_build(p))
})
