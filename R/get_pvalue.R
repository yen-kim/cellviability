#' Calculate Global and Pairwise P-values Across Groups
#'
#' This function evaluates whether a numeric response differs between
#' groups using either one-way ANOVA or a Kruskal-Wallis test.
#'
#' Optional pairwise comparisons are also performed.
#'
#' @param data A data frame containing the response and grouping variables.
#' @param response Name of the numeric response column.
#' @param group Name of the grouping column.
#' @param method Statistical method. Either `"anova"` or `"kruskal"`.
#' @param pairwise Logical; if TRUE, perform pairwise comparisons.
#' @param adjust_method Method used for multiple-testing correction.
#' Passed to `pairwise.t.test()` or `pairwise.wilcox.test()`.
#'
#' @return A list with:
#' \describe{
#' \item{global}{Data frame with global test results}
#' \item{pairwise}{Data frame of pairwise comparisons}
#' }
#'
#' @export
#'
#' @examples
#' data("sample_df_multiple")
#'
#' res <- get_pvalue(
#' sample_df_multiple,
#' method = "anova"
#' )
#'
#' res$global
#' head(res$pairwise)
#'
#' res_kw <- get_pvalue(
#' sample_df_multiple,
#' method = "kruskal"
#' )
get_pvalue <- function(
		data,
		response = "Viability",
		group = "Sample",
		method = c("anova", "kruskal"),
		pairwise = TRUE,
		adjust_method = "BH"
) {

	method <- match.arg(method)

	if (!is.data.frame(data)) {
		stop(
			"'data' must be a data.frame.",
			call. = FALSE
		)
	}

	if (!response %in% names(data)) {
		stop(
			"Column '", response, "' not found.",
			call. = FALSE
		)
	}

	if (!group %in% names(data)) {
		stop(
			"Column '", group, "' not found.",
			call. = FALSE
		)
	}

	df <- data[
		!is.na(data[[response]]) &
			!is.na(data[[group]]),
		,
		drop = FALSE
	]

	if (nrow(df) == 0) {
		stop(
			"No complete observations available.",
			call. = FALSE
		)
	}

	if (length(unique(df[[group]])) < 2) {
		stop(
			"At least two groups are required.",
			call. = FALSE
		)
	}

	formula_obj <- stats::as.formula(
		paste(response, "~", group)
	)

	# Global test
	if (method == "anova") {

		fit <- stats::aov(
			formula_obj,
			data = df
		)

		global_p <- summary(fit)[[1]][["Pr(>F)"]][1]

		test_name <- "ANOVA"

	} else {

		kw <- stats::kruskal.test(
			formula_obj,
			data = df
		)

		global_p <- kw$p.value

		test_name <- "Kruskal-Wallis"
	}

	global_res <- data.frame(
		test = test_name,
		p_value = global_p,
		stringsAsFactors = FALSE
	)

	# Pairwise tests
	if (pairwise) {

		if (method == "anova") {

			pw <- stats::pairwise.t.test(
				x = df[[response]],
				g = df[[group]],
				p.adjust.method = adjust_method
			)

		} else {

			pw <- stats::pairwise.wilcox.test(
				x = df[[response]],
				g = df[[group]],
				p.adjust.method = adjust_method
			)
		}

		pw_df <- as.data.frame(
			as.table(pw$p.value)
		)

		names(pw_df) <- c(
			"group_1",
			"group_2",
			"p_value"
		)

		pw_df <- pw_df[
			!is.na(pw_df$p_value),
			,
			drop = FALSE
		]

	} else {

		pw_df <- data.frame(
			group_1 = character(),
			group_2 = character(),
			p_value = numeric()
		)
	}

	list(
		global = global_res,
		pairwise = pw_df
	)
}
