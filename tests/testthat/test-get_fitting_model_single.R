test_that("get_fitting_model_single validates its inputs", {
	expect_error(
		get_fitting_model_single(as.matrix(sample_df_single)),
		"'data' must be a data.frame"
	)
	expect_error(
		get_fitting_model_single(sample_df_single["Concentration"]),
		"Missing required columns: Viability"
	)
	bad <- sample_df_single
	bad$Concentration[1] <- 0
	expect_error(
		get_fitting_model_single(bad),
		"All concentration values must be positive"
	)
	expect_error(
		get_fitting_model_single(sample_df_single, output = "everything"),
		"'arg' should be one of"
	)
})

test_that("get_fitting_model_single returns predictions and IC50 by default", {
	res <- get_fitting_model_single(sample_df_single)

	expect_type(res, "list")
	expect_named(res, c("predictions", "ic50"))

	preds <- res$predictions
	expect_s3_class(preds, "data.frame")
	expect_named(preds, c("Concentration", "PredictedViability"))
	expect_equal(nrow(preds), 100)
	expect_true(all(is.finite(preds$PredictedViability)))
	expect_equal(min(preds$Concentration), min(sample_df_single$Concentration))
	expect_equal(max(preds$Concentration), max(sample_df_single$Concentration))
	# decreasing dose-response curve
	expect_true(preds$PredictedViability[1] > preds$PredictedViability[100])

	expect_true(is.matrix(res$ic50))
	expect_equal(dim(res$ic50), c(1, 2))
	expect_equal(
		res$ic50[1, 1],
		sample_fit_single_results$ic50[1, 1],
		tolerance = 1e-3
	)
})

test_that("get_fitting_model_single reproduces the bundled sample_fit_single_results", {
	expect_equal(
		get_fitting_model_single(sample_df_single, output = "both"),
		sample_fit_single_results
	)
})

test_that("get_fitting_model_single returns only the requested output", {
	both <- get_fitting_model_single(sample_df_single, output = "both")
	ic50 <- get_fitting_model_single(sample_df_single, output = "ic50")
	preds <- get_fitting_model_single(sample_df_single, output = "predictions")

	expect_equal(ic50, both$ic50)
	expect_equal(preds, both$predictions)
})

test_that("get_fitting_model_single recovers a known IC50", {
	d <- make_single_df(ic50 = 10)
	ic50 <- get_fitting_model_single(d, output = "ic50")

	expect_equal(unname(ic50[1, 1]), 10, tolerance = 0.15)
})

test_that("get_fitting_model_single clamps viability to 0-100 before fitting", {
	d <- make_single_df(ic50 = 10)
	d_out <- d
	d_out$Viability[d_out$Concentration == max(d_out$Concentration)] <- -50
	d_out$Viability[d_out$Concentration == min(d_out$Concentration)] <- 150

	d_clamped <- d_out
	d_clamped$Viability <- pmax(0, pmin(100, d_clamped$Viability))

	expect_equal(
		get_fitting_model_single(d_out),
		get_fitting_model_single(d_clamped)
	)
})

test_that("get_fitting_model_single returns empty results when fitting fails", {
	d <- data.frame(Concentration = c(1, 2), Viability = c(50, 50))

	expect_warning(
		res <- get_fitting_model_single(d),
		"Model fitting failed"
	)
	expect_named(res, c("predictions", "ic50"))
	expect_equal(nrow(res$predictions), 0)
	expect_named(res$predictions, c("Concentration", "PredictedViability"))
	expect_equal(dim(res$ic50), c(1, 2))
	expect_true(all(is.na(res$ic50)))

	expect_warning(ic50 <- get_fitting_model_single(d, output = "ic50"))
	expect_true(all(is.na(ic50)))

	expect_warning(preds <- get_fitting_model_single(d, output = "predictions"))
	expect_equal(nrow(preds), 0)
})
