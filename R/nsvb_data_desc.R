#' NSVB Framework Columns and Descriptions
#'
#' The full list of columns created in the NSVB framework from
#' Westfall et al. (2024) used for creating
#' volume, biomass, and carbon estimates.
#'
#' @format A `data.frame`:
#' \describe{
#'   \item{name}{character. Column name of NSVB value.}
#'   \item{description}{character. Full description of the NSVB value.}
#'   \item{fia_db_abbr}{character. Associated variable name in the FIA database if a match exists.}
#'   \item{units}{character. Units of the value.}
#'   \item{units_lab}{character. Units of the value also with commonly-used term for the value.}
#'   \item{is_primary_or_fia}{character. Flag indicating if value has either an equivalent FIADB variable or is a primary, new output from the NSVB framework.}
#' }
#'
#' @references
#' * **NSVB Framework:** Westfall, J. A., Coulston, J. W., Gray, A. N.,
#'   et al. (2024). A national-scale tree volume, biomass, and carbon modeling
#'   system for the United States. Gen. Tech. Rep. WO-104.
#'   [https://doi.org/10.2737/WO-GTR-104](https://doi.org/10.2737/WO-GTR-104)
#' * **FIA database:** US Department of Agriculture, Forest Service (USFS)
#'   Forest Inventory and Analysis (FIA). August 2025.
#'   The Forest Inventory and Analysis Database User Guide (NFI).
#'   [FIADB User Guide (NFI)](https://research.fs.usda.gov/understory/forest-inventory-and-analysis-database-user-guide-nfi).
#'
#' @examples
#' \dontrun{
#'  library(tidyverse)
#'  library(kableExtra)
#'  nsvb_data_desc %>%
#'    dplyr::select(units_lab,name,description,fia_db_abbr) %>%
#'    kableExtra::kbl(
#'      col.names = c(
#'        "Units",  "Name", "Description", "FIADB attribute"
#'      )
#'      , escape = F
#'    ) %>%
#'    kableExtra::kable_styling(
#'      font_size = 11.5, bootstrap_options = c("responsive", "condensed")
#'    ) %>%
#'    kableExtra::scroll_box(width = "100%",height = "100%") %>%
#'    # font
#'    kableExtra::column_spec(1, bold = T) %>%
#'    # ref lab
#'    kableExtra::collapse_rows(columns = 1, valign = "middle")
#'
#' }
#'
"nsvb_data_desc"
