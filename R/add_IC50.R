#' Add IC50 Reference Lines and Label to a Plot
#'
#' Adds vertical/horizontal dashed lines and a text annotation showing
#' the calculated IC50 value on a ggplot object.
#'
#' @param plot A ggplot object.
#' @param ic50 Numeric IC50 estimate (numeric or matrix/vector from drc::ED).
#' @param unit Character string for the concentration units (default "nM").
#' @param x_pos The X coordinate for the text label (default 1).
#' @param y_pos The Y coordinate for the text label (default 10).
#'
#' @return A ggplot object with lines and IC50 text annotation.
#' @export
#'
#' @examples
#' data("sample_fit_single_results")
#' data("sample_plot_single")
#' add_IC50(
#' plot = sample_plot_single,
#' ic50 = sample_fit_single_results$ic50,
#' unit = "nM"
#' )
#'
add_IC50 <- function(plot, ic50,
		     unit = "nM",
		     x_pos = 1,
		     y_pos = 10) {

	if (!inherits(plot, "ggplot")) {
		stop("'plot' must be a ggplot object.",
		     call. = FALSE)
	}

	if (length(ic50) == 0) {
		stop("'ic50' must contain at least one value.",
		     call. = FALSE)
	}

	ic50_val <- as.numeric(ic50)[1]

	if (is.na(ic50_val)) {
		warning("IC50 estimate is NA; annotation omitted.",
			call. = FALSE)
		return(plot)
	}

	plot +
		ggplot2::geom_vline(
			xintercept = ic50_val,
			linetype = "dashed",
			color = "grey",
			linewidth = 0.7
		) +
		ggplot2::geom_hline(
			yintercept = 50,
			linetype = "dashed",
			color = "grey",
			linewidth = 0.7
		) +
		ggplot2::annotate(
			"text",
			x = x_pos,
			y = y_pos,
			label = paste(
				"IC50 =",
				format(signif(ic50_val, 3)),
				unit
			),
			hjust = 0,
			vjust = 1,
			size = 4
		)
}
