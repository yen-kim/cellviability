test_that("get_pvalue validates its inputs", {
	expect_error(get_pvalue("x"), "'data' must be a data.frame")
	expect_error(
		get_pvalue(sample_df_multiple, response = "Response"),
		"Column 'Response' not found"
	)
	expect_error(
		get_pvalue(sample_df_multiple, group = "Drug"),
		"Column 'Drug' not found"
	)
	expect_error(
		get_pvalue(sample_df_multiple, method = "t.test"),
		"'arg' should be one of"
	)

	all_na <- sample_df_multiple
	all_na$Viability <- NA_real_
	expect_error(get_pvalue(all_na), "No complete observations available")

	one_group <- sample_df_multiple[sample_df_multiple$Sample == "Drug_A", ]
	expect_error(get_pvalue(one_group), "At least two groups are required")
})

test_that("get_pvalue ANOVA matches stats::aov", {
	res <- get_pvalue(sample_df_multiple, method = "anova")

	expect_named(res, c("global", "pairwise"))
	expect_identical(res$global$test, "ANOVA")

	fit <- stats::aov(Viability ~ Sample, data = sample_df_multiple)
	expect_equal(res$global$p_value, summary(fit)[[1]][["Pr(>F)"]][1])
})

test_that("get_pvalue reproduces the bundled sample_pvalue_multiple", {
	# data-raw/sample_results.R builds it with method = "anova"
	expect_equal(
		get_pvalue(sample_df_multiple, method = "anova"),
		sample_pvalue_multiple
	)
})

test_that("get_pvalue Kruskal-Wallis matches stats::kruskal.test", {
	res <- suppressWarnings(get_pvalue(sample_df_multiple, method = "kruskal"))

	expect_identical(res$global$test, "Kruskal-Wallis")
	expect_equal(
		res$global$p_value,
		suppressWarnings(
			stats::kruskal.test(Viability ~ Sample, data = sample_df_multiple)
		)$p.value
	)
})

test_that("get_pvalue returns a tidy pairwise table", {
	for (m in c("anova", "kruskal")) {
		pw <- suppressWarnings(get_pvalue(sample_df_multiple, method = m))$pairwise

		expect_named(pw, c("group_1", "group_2", "p_value"))
		expect_equal(nrow(pw), choose(3, 2))
		expect_false(anyNA(pw$p_value))
		expect_true(all(pw$p_value >= 0 & pw$p_value <= 1))
	}
})

test_that("get_pvalue pairwise values match stats::pairwise.t.test", {
	res <- get_pvalue(sample_df_multiple, adjust_method = "holm")
	ref <- stats::pairwise.t.test(
		sample_df_multiple$Viability,
		sample_df_multiple$Sample,
		p.adjust.method = "holm"
	)$p.value

	for (i in seq_len(nrow(res$pairwise))) {
		row <- res$pairwise[i, ]
		expect_equal(
			row$p_value,
			ref[as.character(row$group_1), as.character(row$group_2)]
		)
	}
})

test_that("get_pvalue respects adjust_method and pairwise = FALSE", {
	none <- get_pvalue(sample_df_multiple, adjust_method = "none")$pairwise
	bonf <- get_pvalue(sample_df_multiple, adjust_method = "bonferroni")$pairwise
	expect_true(all(none$p_value <= bonf$p_value))

	res <- get_pvalue(sample_df_multiple, pairwise = FALSE)
	expect_equal(nrow(res$pairwise), 0)
	expect_named(res$pairwise, c("group_1", "group_2", "p_value"))
	expect_equal(nrow(res$global), 1)
})

test_that("get_pvalue supports custom column names and drops NA rows", {
	d <- data.frame(
		score = c(1, 2, 3, 10, 11, 12, NA),
		arm = c("x", "x", "x", "y", "y", "y", "y")
	)
	res <- get_pvalue(d, response = "score", group = "arm")

	expect_true(res$global$p_value < 0.001)
	expect_equal(nrow(res$pairwise), 1)

	ref <- summary(stats::aov(score ~ arm, data = d[!is.na(d$score), ]))
	expect_equal(res$global$p_value, ref[[1]][["Pr(>F)"]][1])
})
