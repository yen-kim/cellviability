#' Sample Two-Drug Combination Matrix Dataset
#'
#' A synthetic dataset representing a 2D drug combination matrix assay testing
#' the synergistic response of combining Drug_A and Drug_B across various concentrations.
#'
#' @format A data frame with 35 rows and 7 variables:
#' \describe{
#'   \item{block_id}{Identifier for the experimental plate block}
#'   \item{drug1}{Name of the first tested drug (Drug_A)}
#'   \item{drug2}{Name of the second tested drug (Drug_B)}
#'   \item{conc1}{Concentration of drug1}
#'   \item{conc2}{Concentration of drug2}
#'   \item{response}{Percentage cell viability response relative to control}
#'   \item{conc_unit}{Unit of concentration measurement (nM)}
#' }
#' @source Synthetically generated for combination synergy assay analysis.
#' @examples
#' data(sample_df_synergy)
#' head(sample_df_synergy)
"sample_df_synergy"
