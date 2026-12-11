test_that("get_fitting_model_multiple validates its inputs", {
	expect_error(
		get_fitting_model_multiple(list(a = 1)),
		"'data' must be a data.frame"
	)
	expect_error(
		get_fitting_model_multiple(sample_df_multiple[c("Concentration", "Viability")]),
		"Missing required columns: Sample"
	)
	expect_error(
		get_fitting_model_multiple(sample_df_multiple, output = "plot"),
		"'arg' should be one of"
	)
})

test_that("get_fitting_model_multiple fits each sample and recovers IC50 ordering", {
	d <- make_multi_df()
	res <- get_fitting_model_multiple(d)

	expect_type(res, "list")
	expect_named(res, c("predictions", "ic50"))

	ic50 <- res$ic50
	expect_s3_class(ic50, "data.frame")
	expect_named(ic50, c("Sample", "IC50", "SE", "y_pos"))
	expect_equal(nrow(ic50), 3)
	expect_setequal(ic50$Sample, c("Drug_A", "Drug_B", "Drug_C"))
	expect_false(any(grepl("^e:|:50$", ic50$Sample)))
	expect_true(all(ic50$y_pos == 95))

	est <- stats::setNames(ic50$IC50, ic50$Sample)
	expect_true(est[["Drug_A"]] < est[["Drug_B"]])
	expect_true(est[["Drug_B"]] < est[["Drug_C"]])
	expect_equal(unname(est), c(1, 10, 100), tolerance = 0.25)

	preds <- res$predictions
	expect_named(preds, c("Concentration", "Sample", "PredictedViability"))
	expect_equal(nrow(preds), 200 * 3)
	expect_true(all(preds$Concentration > 0))
	expect_true(all(is.finite(preds$PredictedViability)))
	expect_equal(as.vector(table(preds$Sample)), rep(200, 3))
})

test_that("get_fitting_model_multiple returns only the requested output", {
	d <- make_multi_df()
	both <- get_fitting_model_multiple(d)

	expect_equal(get_fitting_model_multiple(d, output = "ic50"), both$ic50)
	expect_equal(get_fitting_model_multiple(d, output = "predictions"), both$predictions)
})

test_that("get_fitting_model_multiple works on the bundled dataset", {
	# Drug_C never drops below 50% viability, so drc warns that the IC50
	# is outside the fitted range and returns NaN for it.
	res <- suppressWarnings(get_fitting_model_multiple(sample_df_multiple))

	ic50 <- res$ic50
	expect_equal(nrow(ic50), 3)
	expect_true(is.na(ic50$IC50[ic50$Sample == "Drug_C"]))

	# Regression check against the bundled result
	# (built by data-raw/sample_results.R)
	expect_equal(res, sample_fit_multiple_results)
})

test_that("get_fitting_model_multiple returns empty results when fitting fails", {
	d <- data.frame(
		Concentration = c(1, 1, 1, 1),
		Sample = c("A", "A", "B", "B"),
		Viability = c(50, 50, 50, 50)
	)

	# drc prints "Control measurements detected ..." to the console;
	# capture.output() keeps the test log clean.
	expect_warning(
		utils::capture.output(res <- get_fitting_model_multiple(d)),
		"Multiple model fitting failed"
	)
	expect_named(res, c("predictions", "ic50"))
	expect_equal(nrow(res$predictions), 0)
	expect_named(res$predictions, c("Concentration", "Sample", "PredictedViability"))
	expect_equal(nrow(res$ic50), 1)
	expect_true(all(is.na(res$ic50)))

	expect_warning(utils::capture.output(
		ic50 <- get_fitting_model_multiple(d, output = "ic50")
	))
	expect_named(ic50, c("Sample", "IC50", "SE", "y_pos"))

	expect_warning(utils::capture.output(
		preds <- get_fitting_model_multiple(d, output = "predictions")
	))
	expect_equal(nrow(preds), 0)
})
