#' Add pairwise p-values as a multi-line annotation box to a ggplot
#'
#' This function takes a table of pairwise p-values and adds them as a
#' formatted annotation box to an existing ggplot object. Each comparison
#' is displayed on a separate line in the form:
#' \code{"Group1 vs Group2: p = value"}.
#'
#' Optionally, p-values can be sorted by significance before display,
#' making it easier to highlight the most significant differences.
#'
#' @param plot A ggplot object to which the p-value annotation will be added.
#' @param pvals A data frame containing pairwise p-values with at least
#'   the following columns:
#'   \describe{
#'     \item{group_1}{Name of the first group}
#'     \item{group_2}{Name of the second group}
#'     \item{p_value}{Numeric p-value for the comparison}
#'   }
#' @param digits Integer indicating the number of digits used in scientific
#'   notation for formatting p-values (default: 2).
#' @param sort Logical; if \code{TRUE} (default), p-values are sorted in
#'   ascending order (most significant first).
#' @param x Numeric coordinates for placing the annotation box. Defaults
#'   to \code{Inf} to position the box in the top-right corner of the plot.
#' @param y Numeric coordinates for placing the annotation box. Defaults
#'   to \code{Inf} to position the box in the top-right corner of the plot.
#' @param hjust Numeric values controlling horizontal
#'   justification of the annotation box (defaults: \code{1.1}).
#' @param vjust Numeric values controlling vertical
#'   justification of the annotation box (defaults: \code{1.5}).
#' @param box_color Fill color of the annotation box (default: \code{"white"}).
#' @param text_color Color of the text inside the annotation box
#'   (default: \code{"black"}).
#' @param size Numeric text size for the annotation (default: 4).
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item Removes rows with missing p-values.
#'   \item Optionally sorts the comparisons by ascending p-value.
#'   \item Formats each comparison into a readable string.
#'   \item Combines all comparisons into a multi-line label.
#'   \item Adds the label as a \code{ggplot2::annotate("label")} element.
#' }
#'
#' This function is designed for use in workflows where pairwise statistical
#' comparisons (e.g., from \code{pairwise.t.test} or custom functions) are
#' summarized alongside dose–response or regression plots.
#'
#' @return A ggplot object with the p-value annotation box added.
#'
#' @export
#'
#' @examples
#' data("sample_plot_multiple")
#' data("sample_pvalue_multiple")
#' add_pvalue(plot = sample_plot_multiple, pvals = sample_pvalue_multiple$pairwise)
#'
add_pvalue <- function(
		plot,
		pvals,
		digits = 2,
		sort = TRUE,
		x = Inf,
		y = Inf,
		hjust = 1.1,
		vjust = 1.5,
		box_color = "white",
		text_color = "black",
		size = 4
) {

	if (!inherits(plot, "ggplot")) {
		stop("'plot' must be a ggplot object.",
		     call. = FALSE)
	}

	required_cols <- c(
		"group_1",
		"group_2",
		"p_value"
	)

	missing_cols <- setdiff(
		required_cols,
		names(pvals)
	)

	if (length(missing_cols) > 0) {
		stop(
			"Missing required columns: ",
			paste(missing_cols, collapse = ", "),
			call. = FALSE
		)
	}

	pvals <- pvals[!is.na(pvals$p_value), ]

	if (nrow(pvals) == 0) {
		warning(
			"No valid p-values available for annotation.",
			call. = FALSE
		)
		return(plot)
	}

	if (sort) {
		pvals <- pvals[order(pvals$p_value), ]
	}

	labels <- sprintf(
		"%s vs %s: p = %s",
		pvals$group_1,
		pvals$group_2,
		formatC(
			pvals$p_value,
			format = "e",
			digits = digits
		)
	)

	plot +
		ggplot2::annotate(
			"label",
			x = x,
			y = y,
			label = paste(labels, collapse = "\n"),
			hjust = hjust,
			vjust = vjust,
			size = size,
			fill = box_color,
			color = text_color
		)
}
