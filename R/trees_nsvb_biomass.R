#' @title Estimate NSVB biomass for tree-level data
#'
#' @description
#' `trees_nsvb_biomass()` uses the input tree list to estimate NSVB
#' biomass values.
#'
#' ```{r, child = "man/rmd/shared-desc.Rmd"}
#' ```
#' ```{r, child = "man/rmd/shared-desc_sound.Rmd"}
#' ```
#' ```{r, child = "man/rmd/shared-desc_biomass.Rmd"}
#' ```
#'
#' @inheritParams trees_nsvb_volume_sound
#' @param default_decaycd numeric. Decay class code
#' indicating the stage of decay in a standing dead tree.
#' Decay code must be integer value of 1-5 or `NA` or `0` to not consider decay.
#' @param default_cr numeric. Compacted crown ratio
#' , on a scale from 0 to 100 (percentage points).
#'
#' @return A `data.table` (or `data.frame`) containing the original input columns
#'   alongside predicted NSVB attributes. If a species code or species code and
#'   FIA ecodivision combination were not estimated within the NSVB framework,
#'   then that particular row will have `NA` for the NSVB attributes
#'
#' @inherit trees_nsvb_volume_gross references
#'
#' @details
#' `trees_nsvb_biomass()` requires that all NSVB calculations
#' from [trees_nsvb_volume_gross()] and [trees_nsvb_volume_sound()]
#' are available in the input tree list.
#' To enhance the usability of the package, `trees_nsvb_biomass()`
#' automatically checks for the required columns and
#' implements both [trees_nsvb_volume_gross()] and [trees_nsvb_volume_sound()]
#' if needed. This means that users desiring NSVB biomass
#' estimates need only run `trees_nsvb_biomass()` as a single-step solution.
#'
#' @seealso See [trees_nsvb_volume_gross()] and [trees_nsvb_volume_sound()]
#' for calculations that are required prior to running `trees_nsvb_biomass()`.
#' Also, see `vignette("crown_ratio_overview", package = "nsvb")` for a detailed
#' breakdown of how the `CR` value affects the returned dataset.
#'
#' @examples
#' \dontrun{
#'  library(tidyverse)
#'  # apply trees_nsvb_biomass()
#'  westfall_tree_data_nsvb_biomass <-
#'   trees_nsvb_biomass(tree_list = westfall_tree_data)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_biomass)
#'  # notice, the `westfall_tree_data` does not already have the
#'  # NSVB gross or sound volume estimates and
#'  # `trees_nsvb_biomass()` automatically calculated those values
#'  # by calling `trees_nsvb_volume_gross()` and
#'  # by calling `trees_nsvb_volume_sound()` without additional user input
#'  dplyr::glimpse(westfall_tree_data)
#'  # that is so many columns, what if we just get the curated list?
#'  westfall_tree_data_nsvb_biomass <-
#'   trees_nsvb_biomass(tree_list = westfall_tree_data, curated_cols = T)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_biomass)
#'  # plot it
#'  ggplot2::ggplot(
#'      data = westfall_tree_data_nsvb_biomass
#'      , mapping = ggplot2::aes(
#'        x = ACTUALHT
#'        , color = as.factor(SPCD)
#'      )
#'    ) +
#'    ggplot2::geom_point(
#'      mapping = ggplot2::aes(y = AGB_pred_red)
#'      , size = 4
#'    ) +
#'    ggplot2::scale_color_brewer(palette = "Dark2") +
#'    ggplot2::labs(color = "SPCD") +
#'    ggplot2::theme_light()
#' }
#'
#' @export
#'

trees_nsvb_biomass <- function(
  tree_list
  , default_stdorgcd = NA
  , default_statuscd = 1L
  , default_cull = 0
  , default_decaycd = 0L
  , default_cr = NA
  , curated_cols = F
) {

  # did this already go through trees_nsvb_volume_sound() ???
  if(
    !all(
      unique(c(
        get_col_names_trees_nsvb_volume_gross()
        , get_col_names_trees_nsvb_volume_sound()
      ))
      %in%
      names(tree_list)
    )
  ){
    # try to go through trees_nsvb_volume_sound() then
    message("NSVB volume columns not found...attempting to estimate with trees_nsvb_volume_sound()")
    tree_list <- trees_nsvb_volume_sound(
      tree_list = tree_list
      , default_cull = default_cull
      , default_statuscd = default_statuscd
      , default_stdorgcd = default_stdorgcd
      # force this to F so we get all cols needed to calc subsequent vals
      , curated_cols = F
    )
  }

  # save name for later
  orig_names_temp <- names(tree_list)

  # check data
  tree_list <- tree_list %>%
    cols_set_nsvb_division() %>%
    cols_set_nsvb_dia() %>%
    cols_set_nsvb_height() %>%
    cols_set_nsvb_spcd() %>%
    cols_set_nsvb_stdorgcd(default_val = default_stdorgcd) %>%
    cols_set_nsvb_statuscd(default_val = default_statuscd) %>%
    cols_set_nsvb_cull() %>%
    cols_set_nsvb_decaycd(default_val = default_decaycd) %>%
    cols_set_nsvb_cr(default_val = default_cr) %>%
    cols_set_nsvb_province()

  # check if added "fia_ecoprovince" "fia_ecodivision" via cols_set_nsvb_division()
  ecodiv_cols_temp <- c("fia_ecoprovince","fia_ecodivision")
  if(
    all(
      ecodiv_cols_temp %in%
      names(tree_list)
    ) &&
    !all(
      ecodiv_cols_temp %in%
      orig_names_temp
    )
  ){
    orig_names_temp <- c(orig_names_temp,ecodiv_cols_temp) %>% unique()
  }
  # check if added "CR" via cols_set_nsvb_cr()
  cr_cols_temp <- c("CR")
  if(
    all(
      cr_cols_temp %in%
      names(tree_list)
    ) &&
    !all(
      cr_cols_temp %in%
      orig_names_temp
    )
  ){
    orig_names_temp <- c(orig_names_temp,cr_cols_temp) %>% unique()
  }

  req_cols_temp <- c(
    "SPCD", "DECAYCD", "STATUSCD", "CULL"
    , "DIA", "HT", "ACTUALHT"
    , "CR", "PROVINCE"
    , "DIVISION", "STDORGCD"
    , get_col_names_trees_nsvb_volume_gross()
    , get_col_names_trees_nsvb_volume_sound()
  )

  if(
    !all(
      req_cols_temp %in%
      names(tree_list)
    )
  ){
    stop(paste0(
      "missing NSVB calculation columns in `tree_list`"
      , "\n"
      , "...missing: "
      , paste0(
        base::setdiff(
          req_cols_temp # c("a","b","c")
          , names(tree_list) # c("a","b")
        )
        , collapse = ", "
      )
    ))
  }
  # we need a clean data set that doesn't include any variables named in any of the data used by the nsvb.Rmd data sets or functions
  # we'll start with the absolute minimum data, go through the nsvb process, drop any cols in our original data created in the process
  # then join on the new data
  # add a join id for use in combining in case any nsvb process drops rows
  tree_list <- tree_list %>%
    dplyr::ungroup() %>%
    dplyr::mutate(xxx_join_id = dplyr::row_number())

  tree_list_w_nsvb <-
    tree_list %>%
    sf::st_drop_geometry() %>%
    dplyr::select(dplyr::all_of(c(
      "xxx_join_id"
      , req_cols_temp
    )))
  # save the names so we know what was added
  hey_names_temp <- names(tree_list_w_nsvb)

  ######################################################################################################
  # GW add: there are records by DIVISION and SPCD that do not have full representation across all
  # possible values of STDORGCD : for planted (stand origin code (STDORGCD) = 1) and natural (STDORGCD = 0)
  # we need STDORGCD = NA,0,1 rows for all possible DIVISION + SPCD combinations
  # to do this, we'll just pick one record from the `spp_vol_ib_all` table (and other tables) prioritizing:
  # 1) NA (not origin specific); 2) natural (STDORGCD = 0); 3) planted (STDORGCD = 1)
  # ....
  # the tables have all possible combinations of DIVISION, SPCD (see spp_vol_division_na definition)
  # ... so, we just need to join by DIVISION, SPCD and pick just one set of coeffs for incomplete STDORGCD
  ######################################################################################################
  spp_bark_wt_all_div_spcd_gw <-
    spp_bark_wt_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_branch_wt_all_div_spcd_gw <-
    spp_branch_wt_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_agb_all_div_spcd_gw <-
    spp_agb_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_foliage_all_div_spcd_gw <-
    spp_foliage_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  ######################################################################################################
  # GW add: there are records for SPCD that do not have any data because they are not "timber"
  # e.g. QUGA (Quercus gambelii), spcd: 814
  # for those records, the nsvb.Rmd functions (e.g., get_nsvb()) will throw an error
  # we don't want this
  # our options are to
  #   1) use the nsvb.Rmd tables to work with only species that are represented in the data (e.g. spp_vol_ib_all)
        # then join back on to full tree_list data with NA for all nsvb cols
  #   2) work with the full data and simply catch the error and NA the value if a function errors
  # ...
  # ... let's do 2
  ######################################################################################################
  safe_get_nsvb <- purrr::possibly(get_nsvb, otherwise = NA)
  # safe_get_hm <- purrr::possibly(get_hm, otherwise = NA)
  # safe_get_V_ratio <- purrr::possibly(get_V_ratio, otherwise = NA)

  ######################################################################################################
  # this method is defined in nsvb.Rmd
  # from https://github.com/mbrussell/NSVB
  # copied with slight adjustments
  ######################################################################################################
  tree_list_w_nsvb <-
    tree_list_w_nsvb %>%
    dplyr::ungroup() %>%
    # Enter Wood density proportions and remaining bark and branch proportions
    # for standing dead trees (Westfall et al. 2023 Table 1)
    dplyr::left_join(wdsg, by = "SPCD", relationship = "many-to-one") %>%
    dplyr::left_join(dead, by = c("SFTWD_HRDWD", "DECAYCD"), relationship = "many-to-one") %>%
    dplyr::mutate(
      W_tot_ib = V_tot_ib_Gross * WDSG * 62.4
      , W_tot_ib_red = ifelse(
        SPCD < 300 & STATUSCD == 1
        , (V_tot_ib_Gross - V_miss_ib_Gross2) *
          (1 - (CULL/100) * (1 - 0.92)) * WDSG * 62.4
        , ifelse(
          SPCD >= 300 & STATUSCD == 1
          , (V_tot_ib_Gross - V_miss_ib_Gross2) *
            (1 - (CULL/100) * (1 - 0.54)) * WDSG * 62.4
          , #SDTs
            V_tot_ib_Sound / (1 - CULL/100) *
            WDSG * DENS_PROP * 62.4
        )
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(wdsg),c("SPCD","SFTWD_HRDWD")) ## need SFTWD_HRDWD for later
      # -c("WDSG")
    ) %>%
    ### needed for later
    # dplyr::select(
    #   -base::setdiff(names(dead),c("SFTWD_HRDWD", "DECAYCD"))
    # ) %>%
    # Estimate total stem bark weight
    dplyr::left_join(spp_bark_wt_all, by = c("DIVISION", "STDORGCD", "SPCD"), relationship = "many-to-one") %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_bark_wt_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      W_tot_bk = safe_get_nsvb(
        MODEL = MODEL, SPCD = SPCD
        , DIA = DIA, HT = HT
        , a = a, b = b, b1 = b1, c = c
        , WDSG = NA
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_bark_wt_all),c("DIVISION", "STDORGCD", "SPCD"))
    ) %>%
    # Estimate branch weight
    dplyr::left_join(spp_branch_wt_all, by = c("DIVISION", "STDORGCD", "SPCD"), relationship = "many-to-one") %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_branch_wt_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      W_branch = safe_get_nsvb(
        MODEL = MODEL, SPCD = SPCD
        , DIA = DIA, HT = HT
        , a = a, b = b, b1 = b1, c = c
        , WDSG = WDSG
      )
      # , CR_H = (HT - ACTUALHT * (1 - CR/100))/HT ### GW: we don't need this just yet !!!!!!!
      , W_tot_bk_red = ifelse(
        ACTUALHT == HT & STATUSCD != 2
        , W_tot_bk
        , W_tot_bk * R_m_2 * DENS_PROP * BARK_PROP
      )
      , W_branch_red = W_branch
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_branch_wt_all),c("DIVISION", "STDORGCD", "SPCD"))
    ) %>%
    # Crowns

    # This is one place where ecological province is used instead of ecological division
    # Ecological division is mislabeled in Table S11_mean_crprop.csv.
    # It should be ecological province (see email to J. Westfall on 2/23/2024)
    dplyr::left_join(cr_prop2, by = c("PROVINCE", "SFTWD_HRDWD"), relationship = "many-to-one") %>%
    # Branches remaining
    dplyr::mutate(
      CR_H = (HT - ACTUALHT * (1 - CR/100))/HT
      , Branch_Rem = ifelse(
        STATUSCD == 2
        , (ACTUALHT - HT * (1 - (MEAN_CR/100)))/
          (HT * (MEAN_CR/100))
        , (ACTUALHT - HT * (1 - CR_H))/(HT * CR_H)
      )
      , W_branch_red = ifelse(
        ACTUALHT == HT
        , W_branch_red
        , W_branch * DENS_PROP * BRANCH_PROP * Branch_Rem
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(cr_prop2),c("PROVINCE", "SFTWD_HRDWD"))
    ) %>%
    # 11. estimate total aboveground biomass
    dplyr::left_join(spp_agb_all, by = c("DIVISION", "STDORGCD", "SPCD"), relationship = "many-to-one") %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_agb_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      AGB_pred = safe_get_nsvb(
        MODEL = MODEL, SPCD = SPCD
        , DIA = DIA, HT = HT
        , a = a, a1 = a1, b = b
        , b1 = b1, c = c, c1 = c1
        , WDSG = WDSG
      )
      , AGB_comp_red = W_tot_ib_red + W_tot_bk_red + W_branch_red
      , AGB_reduce = AGB_comp_red/(W_tot_ib + W_tot_bk + W_branch)
      , AGB_pred_red = AGB_pred * AGB_reduce
      , AGB_diff = AGB_pred_red - AGB_comp_red
      , Wood_harm = AGB_pred_red * (W_tot_ib_red/AGB_comp_red)
      , Bark_harm = AGB_pred_red * (W_tot_bk_red/AGB_comp_red)
      , Branch_harm = AGB_pred_red * (W_branch_red/AGB_comp_red)
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_agb_all),c("DIVISION", "STDORGCD", "SPCD"))
    ) %>%
    # 11. estimate foliage biomass
    dplyr::left_join(spp_foliage_all, by = c("DIVISION", "STDORGCD", "SPCD"), relationship = "many-to-one") %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_foliage_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      W_foliage = ifelse(
        STATUSCD == 1
        , safe_get_nsvb(
          MODEL = MODEL, SPCD = SPCD
          , DIA = DIA, HT = HT
          , a = a, a1 = a1, b = b
          , b1 = b1, c = c, c1 = c1
          , WDSG = NA
        )
        , 0
      )
      ### !!!!!!!!!!!!!!!!! GW add ###
      , Foliage_Rem = (ACTUALHT - HT * (1 - CR_H))/(HT * CR_H) ## [AH – H × (1 – CRH)]/(H × CRH)
      , W_foliage_red =
        ifelse(
          STATUSCD == 1 & ACTUALHT != HT
          , W_foliage*Foliage_Rem
          , W_foliage
        )
      # , W_foliage_red = W_foliage
      ### !!!!!!!!!!!!!!!!! GW add end ###
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_foliage_all),c("DIVISION", "STDORGCD", "SPCD"))
    ) %>%
    # Adjusted wood density
    dplyr::mutate(
      WDSG_Adj = ifelse(
        ACTUALHT == HT
        , Wood_harm/V_tot_ib_Gross/62.4
        , Wood_harm/(V_tot_ib_Sound2)/62.4
      )
      , BKSG_Adj = ifelse(
        ACTUALHT == HT
        , Bark_harm/V_tot_bk_Gross/62.4
        , Bark_harm/(V_tot_ob_Sound2 - V_tot_ib_Sound2)/62.4
      )
      , W_mer_ib = ifelse(
        ACTUALHT == HT
        , V_mer_ib_Gross * WDSG_Adj * 62.4
        , (V_tot_ib_Sound2 - V_stump_ib_Sound2 - V_top_ib_Sound) *
          WDSG_Adj * 62.4
      )
      , W_mer_bk = ifelse(
        ACTUALHT == HT
        , V_mer_bk_Gross * BKSG_Adj * 62.4
        , (V_tot_bk_Sound - V_stump_bk_Gross - V_top_bk_Sound) *
          BKSG_Adj * 62.4
      )
      , W_mer_ob = W_mer_ib + W_mer_bk
      , W_stump_ib = V_stump_ib_Gross * WDSG_Adj * 62.4
      , W_stump_bk = V_stump_bk_Gross * BKSG_Adj * 62.4
      , W_stump_ob = W_stump_ib + W_stump_bk
      , DRYBIO_TOP = AGB_pred_red - W_mer_ob - W_stump_ob
    ) %>%
    # Carbon fractions
    dplyr::left_join(spp_live, by = "SPCD", relationship = "many-to-one") %>%
    dplyr::left_join(spp_dead, by = c("SFTWD_HRDWD", "DECAYCD"), relationship = "many-to-one") %>%
    dplyr::mutate(
      C = ifelse(
        STATUSCD == 1
        , AGB_pred_red * CF/100
        , AGB_pred_red * `C fraction`/100
      )
    ) %>%

    dplyr::select(
      -base::setdiff(names(spp_live),c("SPCD"))
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_dead),c("SFTWD_HRDWD", "DECAYCD"))
    ) %>%
    dplyr::select(
      -base::setdiff(names(dead),c("DECAYCD"))
    )
  # return(tree_list_w_nsvb)

  ######################################################################################################
  # add nsvb volume to original data
  ######################################################################################################
  new_names_temp <- base::setdiff(names(tree_list_w_nsvb),hey_names_temp)

  tree_list <-
    tree_list %>%
    # get rid of columns we'll create
    dplyr::select( -dplyr::any_of(c(
      "hey_xxxxxxxxxx"
      , new_names_temp
    ))) %>%
    # add nsvb data
    dplyr::left_join(
      tree_list_w_nsvb %>% dplyr::select(dplyr::all_of(c(
        "xxx_join_id"
        , new_names_temp
      )))
      , by = "xxx_join_id"
      , relationship = "one-to-one"
    ) %>%
    # clean up cols we may have created
    dplyr::select(-xxx_join_id) %>%
    dplyr::select(dplyr::all_of(c(
      base::setdiff(orig_names_temp,new_names_temp)
      , new_names_temp
    )))

  if(curated_cols){
    possible_cols_temp <- c(
      get_col_names_trees_nsvb_volume_gross()
      , get_col_names_trees_nsvb_volume_sound()
      , get_col_names_trees_nsvb_biomass()
    )

    tree_list <-
      tree_list %>%
      # get rid of columns we'll create
      dplyr::select( -dplyr::any_of(c(
        "hey_xxxxxxxxxx"
        , possible_cols_temp[!possible_cols_temp %in% get_col_names_trees_nsvb_curated()]
      )))
  }

  return(tree_list)
}
