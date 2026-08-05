#' Draw Multiple Dose-Response Regression Plots
#'
#' This function creates a ggplot2 object for multiple dose-response datasets.
#' It automatically colors points and lines by the Sample column and
#' supports both logarithmic and linear X-axes.
#'
#' @param data Data frame containing raw observations. Must contain the
#' columns `Concentration`, `Viability`, and `Sample`.
#' @param predictions Data frame containing fitted values. Must contain the
#' columns `Concentration`, `PredictedViability`, and `Sample`.
#' @param custom_colors Optional named vector of colors used for each sample.
#' @param size_point Numeric size of the data points. Default is 1.5.
#' @param alpha_point Transparency (0-1) of the data points. Default is 0.6.
#' @param width_line Numeric width of the regression lines. Default is 0.8.
#' @param label_x Character string for the X-axis label.
#' @param label_y Character string for the Y-axis label.
#' @param label_legend Character string for the legend title.
#' @param log_x Logical; if TRUE (default), uses a log10 scale for the X-axis.
#' @param legend_pos Numeric vector of length 2 specifying legend position.
#'
#' @return A ggplot object.
#'
#' @export
#'
#' @examples
#' data("sample_fit_multiple_results")
#' data("sample_df_multiple")
#'
#' my_colors <- c(
#' Drug_A = "black",
#' Drug_B = "#ff006e",
#' Drug_C = "#8338ec"
#' )
#'
#' draw_linear_regression_multiple(
#' data = sample_df_multiple,
#' predictions = sample_fit_multiple_results$predictions,
#' custom_colors = my_colors,
#' label_x = "Concentration (nM)",
#' label_y = "Cell Viability (%)",
#' log_x = TRUE
#' )
draw_linear_regression_multiple <- function(
		data,
		predictions,
		custom_colors = NULL,
		size_point = 1.5,
		alpha_point = 0.6,
		width_line = 0.8,
		label_x = "Concentration (nM)",
		label_y = "Cell Viability (%)",
		label_legend = "Sample Group",
		log_x = TRUE,
		legend_pos = c(0.8, 0.8)
) {

	# Validate inputs
	if (!is.data.frame(data)) {
		stop("'data' must be a data.frame.", call. = FALSE)
	}

	if (!is.data.frame(predictions)) {
		stop("'predictions' must be a data.frame.", call. = FALSE)
	}

	required_data <- c(
		"Concentration",
		"Viability",
		"Sample"
	)

	required_predictions <- c(
		"Concentration",
		"PredictedViability",
		"Sample"
	)

	missing_data <- setdiff(required_data, names(data))

	if (length(missing_data) > 0) {
		stop(
			"Missing required columns in 'data': ",
			paste(missing_data, collapse = ", "),
			call. = FALSE
		)
	}

	missing_predictions <- setdiff(
		required_predictions,
		names(predictions)
	)

	if (length(missing_predictions) > 0) {
		stop(
			"Missing required columns in 'predictions': ",
			paste(missing_predictions, collapse = ", "),
			call. = FALSE
		)
	}

	if (!is.numeric(legend_pos) || length(legend_pos) != 2) {
		stop(
			"'legend_pos' must be a numeric vector of length 2.",
			call. = FALSE
		)
	}

	# Warn about values incompatible with log scale
	if (log_x && any(data$Concentration <= 0, na.rm = TRUE)) {
		warning(
			"Non-positive concentration values detected. ",
			"These values cannot be displayed on a log10 scale.",
			call. = FALSE
		)
	}

	# Base plot
	response_plot <- ggplot2::ggplot(
		data,
		ggplot2::aes(
			x = .data$Concentration,
			y = .data$Viability,
			colour = .data$Sample
		)
	) +
		ggplot2::geom_point(
			size = size_point,
			alpha = alpha_point
		) +
		ggplot2::geom_line(
			data = predictions,
			ggplot2::aes(
				x = .data$Concentration,
				y = .data$PredictedViability,
				colour = .data$Sample
			),
			linewidth = width_line
		) +
		ggplot2::geom_hline(
			yintercept = 50,
			linetype = "dashed",
			colour = "grey50",
			linewidth = 0.7
		)

	# Optional custom colours
	if (!is.null(custom_colors)) {
		response_plot <- response_plot +
			ggplot2::scale_colour_manual(
				values = custom_colors
			)
	}

	# X-axis scaling
	if (log_x) {
		response_plot <- response_plot +
			ggplot2::scale_x_log10(
				breaks = scales::trans_breaks(
					"log10",
					function(x) 10^x
				),
				labels = scales::trans_format(
					"log10",
					scales::math_format(10^.x)
				)
			)
	} else {
		response_plot <- response_plot +
			ggplot2::scale_x_continuous()
	}

	# Labels and theme
	response_plot <- response_plot +
		ggplot2::scale_y_continuous(
			breaks = seq(0, 100, by = 25)
		) +
		ggplot2::coord_cartesian(
			ylim = c(0, 100)
		) +
		ggplot2::labs(
			x = label_x,
			y = label_y,
			colour = label_legend
		) +
		ggprism::theme_prism(
			base_size = 14
		) +
		ggplot2::theme(
			panel.border = ggplot2::element_rect(
				colour = "black",
				fill = NA
			),
			legend.position = legend_pos,
			axis.text.x = ggplot2::element_text(
				size = 12,
				angle = 0,
				hjust = 1,
				vjust = 1
			)
		)

	return(response_plot)
}
