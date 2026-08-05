#' Fit Multiple Dose-Response Curves and Calculate IC50 Values
#'
#' This function fits four-parameter log-logistic models (LL.4) to
#' multiple samples simultaneously and computes IC50 estimates.
#'
#' @param data A data frame containing the columns
#' `Viability`, `Concentration`, and `Sample`.
#' @param output Character string indicating the desired output.
#' One of `"both"`, `"ic50"`, or `"predictions"`.
#'
#' @return
#' If `output = "both"`, a list containing:
#' \itemize{
#' \item `predictions`: fitted dose-response curves.
#' \item `ic50`: IC50 estimates and standard errors.
#' }
#'
#' If `output = "ic50"`, a data frame containing IC50 estimates.
#'
#' If `output = "predictions"`, a data frame containing predicted
#' viability values.
#'
#' @export
#'
#' @examples
#' data("sample_df_multiple")
#'
#' fit_res <- get_fitting_model_multiple(
#' sample_df_multiple,
#' output = "both"
#' )
#'
#' head(fit_res$predictions)
#' fit_res$ic50
get_fitting_model_multiple <- function(
		data,
		output = c("both", "ic50", "predictions")
) {

	output <- match.arg(output)

	if (!is.data.frame(data)) {
		stop("'data' must be a data.frame.", call. = FALSE)
	}

	required_cols <- c(
		"Viability",
		"Concentration",
		"Sample"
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

	data$Viability <- pmax(
		0,
		pmin(100, data$Viability)
	)

	tryCatch({

		model_4pl <- drc::drm(
			Viability ~ Concentration,
			curveid = Sample,
			data = data,
			fct = drc::LL.4()
		)

		ic50_raw <- drc::ED(
			model_4pl,
			50,
			type = "absolute",
			display = FALSE
		)

		ic50_data <- data.frame(
			Sample = rownames(ic50_raw),
			IC50 = ic50_raw[, 1],
			SE = ic50_raw[, 2],
			y_pos = 95,
			stringsAsFactors = FALSE
		)

		ic50_data$Sample <- gsub(
			"^e:|:50$",
			"",
			ic50_data$Sample
		)

		min_conc <- min(
			data$Concentration[data$Concentration > 0],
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
				length.out = 200
			)
		)

		predict_grid <- expand.grid(
			Concentration = x_curve,
			Sample = unique(data$Sample)
		)

		predict_grid$PredictedViability <- stats::predict(
			model_4pl,
			newdata = predict_grid
		)

		predictions <- predict_grid

		if (output == "ic50") {
			return(ic50_data)
		}

		if (output == "predictions") {
			return(predictions)
		}

		list(
			predictions = predictions,
			ic50 = ic50_data
		)

	}, error = function(e) {

		warning(
			paste(
				"Multiple model fitting failed:",
				e$message
			),
			call. = FALSE
		)

		empty_ic50 <- data.frame(
			Sample = NA_character_,
			IC50 = NA_real_,
			SE = NA_real_,
			y_pos = NA_real_
		)

		empty_predictions <- data.frame(
			Concentration = numeric(),
			Sample = character(),
			PredictedViability = numeric()
		)

		if (output == "ic50") {
			return(empty_ic50)
		}

		if (output == "predictions") {
			return(empty_predictions)
		}

		list(
			predictions = empty_predictions,
			ic50 = empty_ic50
		)
	})
}
