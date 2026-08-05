#' Sample Cell Viability Dose-Response Dataset
#'
#' A synthetic dataset representing a typical cell viability assay used to
#' measure metabolic activity or cell survival across a range of compound
#' concentrations.
#'
#' @format A data frame with 15 rows and 2 variables:
#' \describe{
#' \item{Concentration}{Drug or compound concentration (µM).}
#' \item{Viability}{Cell viability expressed as a percentage of the untreated control.}
#' }
#'
#' @source Synthetically generated for package examples and testing.
#'
#' @examples
#' data("sample_df_single")
#'
#' plot(
#' log10(sample_df_single$Concentration),
#' sample_df_single$Viability,
#' xlab = "log10(Concentration)",
#' ylab = "Viability (%)",
#' pch = 19
#' )
"sample_df_single"
