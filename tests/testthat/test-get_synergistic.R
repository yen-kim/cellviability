# synergyfinder is slow, so these tests are skipped on CRAN.

run_synergy <- function(...) {
	suppressWarnings(suppressMessages(get_synergistic(sample_df_synergy, ...)))
}

test_that("get_synergistic validates model and plot arguments", {
	expect_error(
		get_synergistic(sample_df_synergy, model = "CI"),
		"'arg' should be one of"
	)
	expect_error(
		get_synergistic(sample_df_synergy, plot = "bar"),
		"'arg' should be one of"
	)
})

test_that("get_synergistic returns all synergy scores for model = 'all'", {
	skip_on_cran()

	res <- run_synergy(model = "all", plot = "no")

	expect_s3_class(res, "data.frame")
	expect_gt(nrow(res), 0)
	for (m in c("ZIP", "HSA", "Bliss", "Loewe")) {
		expect_true(
			paste0(m, "_synergy") %in% names(res),
			info = m
		)
	}
})

test_that("get_synergistic keeps only the selected model's columns", {
	skip_on_cran()

	res <- run_synergy(model = "ZIP", plot = "no")

	expect_s3_class(res, "data.frame")
	expect_true("ZIP_synergy" %in% names(res))
	expect_true(all(c("block_id", "conc1", "conc2") %in% names(res)))
	expect_false(any(grepl("HSA|Bliss|Loewe", names(res))))
})

test_that("get_synergistic returns data plus one plot for a single model", {
	skip_on_cran()

	res <- run_synergy(model = "ZIP", plot = "heatmap")

	expect_type(res, "list")
	expect_named(res, c("data", "plot_zip"))
	expect_s3_class(res$data, "data.frame")
	expect_false(is.null(res$plot_zip))
})

test_that("get_synergistic returns one plot per model for model = 'all'", {
	skip_on_cran()

	res <- run_synergy(model = "all", plot = "heatmap")

	expect_named(
		res,
		c("data", "plot_zip", "plot_hsa", "plot_bliss", "plot_loewe")
	)
	expect_false(any(vapply(res[-1], is.null, logical(1))))
})

# synergyfinder needs the optional SpatialExtremes package for contour and
# surface plots.
test_that("get_synergistic supports contour plots", {
	skip_on_cran()
	skip_if_not_installed("SpatialExtremes")

	res <- run_synergy(model = "HSA", plot = "contour")

	expect_named(res, c("data", "plot_hsa"))
	expect_false(is.null(res$plot_hsa))
})

test_that("get_synergistic supports surface plots", {
	skip_on_cran()
	skip_if_not_installed("SpatialExtremes")

	res <- run_synergy(model = "Bliss", plot = "surface")

	expect_named(res, c("data", "plot_bliss"))
	expect_false(is.null(res$plot_bliss))
})
