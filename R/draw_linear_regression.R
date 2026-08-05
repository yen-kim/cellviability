#' Draw Dose-Response Regression Plot
#'
#' This function creates a ggplot2 object for dose-response data,
#' allowing either a logarithmic or linear X-axis.
#'
#' @param data Data frame containing raw observations.
#' Must contain the columns `Concentration` and `Viability`.
#' @param predictions Data frame containing fitted values.
#' Must contain the columns `Concentration` and `PredictedViability`.
#' @param color_point Hex color code for the data points.
#' @param size_point Numeric size of the data points.
#' @param alpha_point Transparency (0-1) of the data points.
#' @param color_line Hex color code for the regression line.
#' @param width_line Numeric width of the regression line.
#' @param label_x Character string for the X-axis label.
#' @param label_y Character string for the Y-axis label.
#' @param log_x Logical; if TRUE (default), uses a log10 scale for the X-axis.
#'
#' @return A ggplot object.
#'
#' @export
#'
#' @examples
#' data("sample_fit_single_results")
#' data("sample_df_single")
#'
#' draw_linear_regression(
#' data = sample_df_single,
#' predictions = sample_fit_single_results$predictions,
#' color_point = "#2a9d8f",
#' size_point = 1.5,
#' alpha_point = 0.9,
#' color_line = "#e74c3c",
#' width_line = 1.2,
#' label_x = "Concentration (nM)",
#' label_y = "Cell Viability (%)",
#' log_x = TRUE
#' )
draw_linear_regression <- function(
		data,
		predictions,
		color_point = "#2a9d8f",
		size_point = 1.5,
		alpha_point = 0.9,
		color_line = "#e74c3c",
		width_line = 1.2,
		label_x = "Concentration (nM)",
		label_y = "Cell Viability (%)",
		log_x = TRUE
) {

	# Validate input data
	if (!is.data.frame(data)) {
		stop("'data' must be a data.frame.", call. = FALSE)
	}

	if (!is.data.frame(predictions)) {
		stop("'predictions' must be a data.frame.", call. = FALSE)
	}

	required_data <- c(
		"Concentration",
		"Viability"
	)

	required_predictions <- c(
		"Concentration",
		"PredictedViability"
	)

	missing_data <- setdiff(
		required_data,
		names(data)
	)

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

	# Warn if non-positive concentrations are present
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
			y = .data$Viability
		)
	) +
		ggplot2::geom_point(
			color = color_point,
			size = size_point,
			alpha = alpha_point
		) +
		ggplot2::geom_line(
			data = predictions,
			ggplot2::aes(
				x = .data$Concentration,
				y = .data$PredictedViability
			),
			color = color_line,
			linewidth = width_line
		) +
		ggplot2::geom_hline(
			yintercept = 50,
			linetype = "dashed",
			color = "grey50",
			linewidth = 0.7
		)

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

	# Labels and appearance
	response_plot <- response_plot +
		ggplot2::scale_y_continuous(
			breaks = seq(0, 100, by = 25)
		) +
		ggplot2::coord_cartesian(
			ylim = c(0, 100)
		) +
		ggplot2::labs(
			x = label_x,
			y = label_y
		) +
		ggprism::theme_prism(
			base_size = 14
		) +
		ggplot2::theme(
			panel.border = ggplot2::element_rect(
				color = "black",
				fill = NA
			),
			axis.text.x = ggplot2::element_text(size = 14),
			axis.text.y = ggplot2::element_text(size = 14),
			axis.title.x = ggplot2::element_text(size = 14),
			axis.title.y = ggplot2::element_text(size = 14)
		)

	return(response_plot)
}
