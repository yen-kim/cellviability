#' Fit a 4-Parameter Logistic Model and Estimate IC50
#'
#' This function fits a four-parameter log-logistic model (LL.4)
#' to dose-response data and estimates the IC50 value.
#'
#' Viability values are constrained to the range 0-100
#' before model fitting.
#'
#' @param data A data frame containing the columns
#' `Viability` and `Concentration`.
#' @param output Character string specifying the desired output:
#' `"both"`, `"ic50"`, or `"predictions"`.
#'
#' @return
#' If `output = "both"`, a list with:
#' \itemize{
#' \item `predictions`
#' \item `ic50`
#' }
#'
#' If `output = "ic50"`, the IC50 estimate returned by
#' `drc::ED()`.
#'
#' If `output = "predictions"`, a data frame of fitted values.
#'
#' @export
#'
#' @examples
#' data("sample_df_single")
#'
#' # Get only the IC50
#' get_fitting_model_single(
#' sample_df_single,
#' output = "ic50"
#' )
#'
#' # Get only predictions
#' preds <- get_fitting_model_single(
#' sample_df_single,
#' output = "predictions"
#' )
#'
#' head(preds)
#'
#' # Get both outputs
#' results <- get_fitting_model_single(
#' sample_df_single
#' )
#'
#' results$ic50
get_fitting_model_single <- function(
		data,
		output = c("both", "ic50", "predictions")
) {

	output <- match.arg(output)

	if (!is.data.frame(data)) {
		stop("'data' must be a data.frame.", call. = FALSE)
	}

	required_cols <- c(
		"Viability",
		"Concentration"
	)

	missing_cols <- setdiff(
		required_cols,
		names(data)
	)

	if (length(missing_cols) > 0) {
		stop(
			"Missing required columns: ",
			paste(missing_cols, collapse = ", "),
			call. = FALSE
		)
	}

	if (any(data$Concentration <= 0, na.rm = TRUE)) {
		stop(
			"All concentration values must be positive.",
			call. = FALSE
		)
	}

	data$Viability <- pmax(
		0,
		pmin(100, data$Viability)
	)

	tryCatch({

		model_4pl <- drc::drm(
			Viability ~ Concentration,
			data = data,
			fct = drc::LL.4()
		)

		ic50_estimate <- drc::ED(
			model_4pl,
			50,
			type = "absolute",
			display = FALSE
		)

		min_conc <- min(
			data$Concentration,
			na.rm = TRUE
		)

		max_conc <- max(
			data$Concentration,
			na.rm = TRUE
		)

		x_curve <- exp(
			seq(
				log(min_conc),
				log(max_conc),
				length.out = 100
			)
		)

		predictions <- data.frame(
			Concentration = x_curve,
			PredictedViability = stats::predict(
				model_4pl,
				newdata = data.frame(
					Concentration = x_curve
				)
			)
		)

		if (output == "ic50") {
			return(ic50_estimate)
		}

		if (output == "predictions") {
			return(predictions)
		}

		return(
			list(
				predictions = predictions,
				ic50 = ic50_estimate
			)
		)

	}, error = function(e) {

		warning(
			paste(
				"Model fitting failed:",
				e$message
			),
			call. = FALSE
		)

		empty_predictions <- data.frame(
			Concentration = numeric(),
			PredictedViability = numeric()
		)

		empty_ic50 <- matrix(
			c(NA_real_, NA_real_),
			nrow = 1,
			dimnames = list(
				NULL,
				c("Estimate", "Std. Error")
			)
		)

		if (output == "ic50") {
			return(empty_ic50)
		}

		if (output == "predictions") {
			return(empty_predictions)
		}

		return(
			list(
				predictions = empty_predictions,
				ic50 = empty_ic50
			)
		)
	})
}
