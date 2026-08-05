#' Multi-Drug Cell Viability Dose-Response Dataset
#'
#' A synthetic dataset representing a comparative cell viability assay
#' evaluating three compounds across a range of concentrations.
#'
#' @format A data frame with 54 rows and 3 variables:
#' \describe{
#' \item{Concentration}{Drug concentration values ranging from 0 to 1000 µM.}
#' \item{Sample}{Compound identifier: Drug_A, Drug_B, or Drug_C.}
#' \item{Viability}{Cell viability expressed as a percentage of the untreated control.}
#' }
#'
#' @source Synthetically generated for package examples and testing.
#'
#' @examples
#' data("sample_df_multiple")
#'
#' # Quick visual check of the dose-response profiles
#' if (requireNamespace("graphics", quietly = TRUE)) {
#' plot(
#' Viability ~ log10(Concentration + 0.01),
#' data = sample_df_multiple,
#' col = as.factor(sample_df_multiple$Sample),
#' pch = 19
#' )
#' }
"sample_df_multiple"
