label_of <- function(p) {
	layer_label(p$layers[[length(p$layers)]])
}

test_that("add_pvalue validates its inputs", {
	expect_error(
		add_pvalue(plot = list(), pvals = make_pvals()),
		"'plot' must be a ggplot object"
	)
	expect_error(
		add_pvalue(make_base_plot(), pvals = data.frame(group_1 = "A")),
		"Missing required columns: group_2, p_value"
	)
})

test_that("add_pvalue warns and returns the plot unchanged when all p-values are NA", {
	p <- make_base_plot()
	pv <- make_pvals()
	pv$p_value <- NA_real_

	expect_warning(
		out <- add_pvalue(p, pv),
		"No valid p-values available"
	)
	expect_identical(out, p)
})

test_that("add_pvalue adds one label layer to the bundled plot", {
	n_before <- length(sample_plot_multiple$layers)
	p <- add_pvalue(sample_plot_multiple, sample_pvalue_multiple$pairwise)

	expect_true(inherits(p, "ggplot"))
	expect_length(p$layers, n_before + 1)
	expect_identical(utils::tail(layer_geoms(p), 1), "GeomLabel")

	lines <- strsplit(label_of(p), "\n", fixed = TRUE)[[1]]
	expect_length(lines, nrow(sample_pvalue_multiple$pairwise))
	expect_true(all(grepl("^Drug_[A-C] vs Drug_[A-C]: p = ", lines)))
})

test_that("add_pvalue drops NA rows and sorts by p-value", {
	p <- add_pvalue(make_base_plot(), make_pvals())
	lines <- strsplit(label_of(p), "\n", fixed = TRUE)[[1]]

	expect_identical(
		lines,
		c(
			"C vs A: p = 1.00e-04",
			"B vs A: p = 3.00e-02",
			"C vs B: p = 5.00e-01"
		)
	)
	expect_false(any(grepl("^D vs A", lines)))
})

test_that("add_pvalue keeps input order when sort = FALSE", {
	p <- add_pvalue(make_base_plot(), make_pvals(), sort = FALSE)
	lines <- strsplit(label_of(p), "\n", fixed = TRUE)[[1]]

	expect_identical(
		sub(":.*", "", lines),
		c("B vs A", "C vs A", "C vs B")
	)
})

test_that("add_pvalue respects digits and appearance arguments", {
	p <- add_pvalue(
		make_base_plot(),
		make_pvals(),
		digits = 4,
		box_color = "yellow",
		text_color = "red",
		size = 6,
		x = 2,
		y = 90,
		hjust = 0,
		vjust = 1
	)
	layer <- p$layers[[length(p$layers)]]

	expect_match(layer_label(layer), "C vs A: p = 1.0000e-04", fixed = TRUE)
	expect_equal(layer$data$x, 2)
	expect_equal(layer$data$y, 90)
	expect_identical(layer$aes_params$fill, "yellow")
	expect_identical(layer$aes_params$colour, "red")
	expect_equal(layer$aes_params$size, 6)
	expect_equal(layer$aes_params$hjust, 0)
	expect_equal(layer$aes_params$vjust, 1)

	expect_no_error(ggplot2::ggplot_build(p))
})
