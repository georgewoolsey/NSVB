#' Example Tree Records for NSVB Predictions
#'
#' Example tree records from Westfall et al. (2024) used for testing
#' and demonstrating NSVB volume, biomass, and carbon estimates.
#'
#' @format A `data.frame` with 4 rows and 12 variables:
#' \describe{
#'   \item{EXAMPLE}{numeric. Example tree identifier (1 to 4).}
#'   \item{DIVISION}{character. Ecological division code.}
#'   \item{PROVINCE}{character. Ecological province code.}
#'   \item{STDORGCD}{numeric. Stand origin code for planted = `1` and natural = `0` stands, or `NA` (the default).}
#'   \item{SPCD}{numeric. FIA species code.}
#'   \item{DIA}{numeric. Diameter at breast height (inches).}
#'   \item{HT}{numeric. Total tree height (feet).}
#'   \item{ACTUALHT}{numeric. Standing tree height (feet).}
#'   \item{CR}{numeric. Crown ratio (0-100).}
#'   \item{CULL}{numeric. Cull percentage (0-100).}
#'   \item{DECAYCD}{numeric. Decay class code (0-5).}
#'   \item{STATUSCD}{numeric. Status code live (1), dead (2), or cut (3).}
#' }
#'
#' @source Westfall, J. A., Coulston, J. W., Gray, A. N.,
#'   et al. (2024). A national-scale tree volume, biomass, and carbon modeling
#'   system for the United States. Gen. Tech. Rep. WO-104.
#'   [https://doi.org/10.2737/WO-GTR-104](https://doi.org/10.2737/WO-GTR-104)
"westfall_tree_data"
