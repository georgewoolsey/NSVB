#' @title Apply the primary NSVB equations
#'
#' @description
#' Internal function used to compute
#' the primary NSVB equations (Eqns 1-5 in Westfall et al. 2024).
#' Originally developed by M. Russell and published in `nsvb.Rmd`.
#' Not intended to be called directly by users.
#'
#' @param MODEL Numeric. Equation form code (1 through 5)
#' @param SPCD Numeric. FIA species code
#' @param DIA Numeric. Diameter at breast height (inches)
#' @param HT Numeric. Total tree height (feet)
#' @param a,a1,b,b1,c,c1 Numeric. Species- and ecodivision-specific model coefficients
#' @param WDSG Numeric. Species-level wood specific gravity value
#'
#' @return numeric vector
#'
#' @references
#' * **NSVB Framework:** Westfall, J. A., Coulston, J. W., Gray, A. N.,
#'   et al. (2024). A national-scale tree volume, biomass, and carbon modeling
#'   system for the United States. Gen. Tech. Rep. WO-104.
#'   [https://doi.org/10.2737/WO-GTR-104](https://doi.org/10.2737/WO-GTR-104)
#' * **FIA species code:** US Department of Agriculture, Forest Service (USFS)
#'   Forest Inventory and Analysis (FIA) DataMart.
#'   Forest Inventory and Analysis Tree Species List.
#'   [https://usfs-public.box.com/v/FIA-TreeSpeciesList](https://usfs-public.box.com/v/FIA-TreeSpeciesList)
#'
#' @examples
#' \dontrun{
#'  library(tidyverse)
#'  ## can be used with single values
#'  get_nsvb(
#'    MODEL = 2
#'    , SPCD = 202
#'    , DIA = 20
#'    , HT = 110
#'    , a = 0.00193
#'    , a1 = NA
#'    , b = 2.16
#'    , b1 = 1.69
#'    , c = 0.985
#'    , c1 = NA
#'    , WDSG = NA
#'  )
#'  ## for data.frames, use `dplyr::rowwise()`
#'  westfall_tree_data %>%
#'    # adds model coefficients for gross inside bark volume using internal data
#'    dplyr::left_join(
#'      utils::getFromNamespace("spp_vol_ib_all", "nsvb")
#'      , by = c("DIVISION", "STDORGCD", "SPCD")
#'    ) %>%
#'    # use `dplyr::rowwise()` with `dplyr::mutate()`
#'    dplyr::rowwise() %>%
#'    dplyr::mutate(
#'      V_tot_ib_Gross = get_nsvb(
#'        MODEL = MODEL
#'        , SPCD = SPCD
#'        , DIA = DIA
#'        , HT = HT
#'        , a = a, a1 = a1, b = b
#'        , b1 = b1, c = c, c1 = c1
#'        , WDSG = NA
#'      )
#'    ) %>%
#'    dplyr::glimpse()
#' }
#'
#' @keywords internal
#'
get_nsvb <- function(
  MODEL
  , SPCD
  , DIA
  , HT
  , a
  , a1
  , b
  , b1
  , c
  , c1
  , WDSG
){
  # Schumacher-Hall model
  if (MODEL == 1){
    nsvb = a*DIA**b*HT**c

  # Segmented model
    }else if(MODEL == 2 & SPCD < 300 & DIA < 9){
      nsvb = a*DIA**b*HT**c
   }else if(MODEL == 2 & SPCD < 300 & DIA >= 9){
     nsvb = a*(9**(b-b1))*DIA**b1*HT**c
   }else if(MODEL == 2 & SPCD >= 300 & DIA < 11){
     nsvb = a*DIA**b*HT**c
   }else if(MODEL == 2 & SPCD >= 300 & DIA >= 11){
     nsvb = a*(11**(b-b1))*DIA**b1*HT**c

  # Continuously variable model
   }else if(MODEL == 3){
     nsvb = a*DIA**(a1*(1-exp(-1*b*DIA)))**c1*HT**c

  # Modified Wiley model
   }else if (MODEL == 4){
    nsvb = a*DIA**b*HT**c*exp(-1*(b1*DIA))

  # Modified Schumacher-Hall model
   }else if (MODEL == 5){
    nsvb = a*DIA**b*HT**c*WDSG

   }else {
     nsvb = NA
   }
  return(nsvb)
}


# Equation to estimate merchantable height to any top diameter
# (Eqn 7 in Westfall et al. 2023)

get_hm <- function(top_dia, a, DIA, b, HT, c, alpha, beta) {
  # Define the equation
  equation <- function(hm) {
    result <- top_dia - (a * (DIA^b) * (HT^c) / 0.005454154/ HT *
                           alpha * beta * (1 - hm/HT)^(alpha-1) *
                           (1 - (1 - hm/HT)^alpha)^(beta-1))**0.5
    return(result)
  }

  # Find the value of hm that minimizes the equation
  result <- uniroot(equation, interval = c(1, HT))
  hm_minimized <- result$root

  return(hm_minimized)
}

# Equation to get volume ratio (eqn 6 in Westfall et al. 2023)
get_V_ratio <- function(h1, HT, alpha, beta){
    ratio = (1 - (1 - h1/HT)**alpha)**beta
  return(ratio)
}
