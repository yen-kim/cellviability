# Sanity checks that the bundled datasets match their documentation.

test_that("sample_df_single has the documented structure", {
	expect_s3_class(sample_df_single, "data.frame")
	expect_equal(dim(sample_df_single), c(15, 2))
	expect_named(sample_df_single, c("Concentration", "Viability"))
	expect_true(all(sample_df_single$Concentration > 0))
})

test_that("sample_df_multiple has the documented structure", {
	expect_s3_class(sample_df_multiple, "data.frame")
	expect_equal(dim(sample_df_multiple), c(54, 3))
	expect_setequal(names(sample_df_multiple), c("Concentration", "Sample", "Viability"))
	expect_setequal(unique(sample_df_multiple$Sample), c("Drug_A", "Drug_B", "Drug_C"))
})

test_that("sample_df_synergy has the documented structure", {
	expect_s3_class(sample_df_synergy, "data.frame")
	expect_equal(dim(sample_df_synergy), c(35, 7))
	expect_setequal(
		names(sample_df_synergy),
		c("block_id", "drug1", "drug2", "conc1", "conc2", "response", "conc_unit")
	)
})

test_that("sample fit results have the documented structure", {
	expect_named(sample_fit_single_results, c("predictions", "ic50"))
	expect_true(all(
		c("Concentration", "PredictedViability") %in%
			names(sample_fit_single_results$predictions)
	))
	expect_equal(dim(sample_fit_single_results$ic50), c(1, 2))

	expect_named(sample_fit_multiple_results, c("predictions", "ic50"))
	expect_true(all(
		c("Concentration", "Sample", "PredictedViability") %in%
			names(sample_fit_multiple_results$predictions)
	))
	expect_named(sample_fit_multiple_results$ic50, c("Sample", "IC50", "SE", "y_pos"))
})

test_that("sample_pvalue_multiple has the documented structure", {
	expect_named(sample_pvalue_multiple, c("global", "pairwise"))
	expect_named(sample_pvalue_multiple$pairwise, c("group_1", "group_2", "p_value"))
})

test_that("sample plots are ggplot objects", {
	expect_true(inherits(sample_plot_single, "ggplot"))
	expect_true(inherits(sample_plot_multiple, "ggplot"))
})
