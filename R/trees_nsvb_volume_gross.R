#' @title Estimate NSVB gross volume for tree-level data
#'
#' @description
#' `trees_nsvb_volume_gross()` uses the input tree list to estimate NSVB gross
#' volumne values. The tree list is required to have the following columns:
#'
#' * \[`ACTUALHT` | `actualht` | `tree_height_ft` | `tree_height_m`\] - numeric.
#'  Actual height (standing portion only) in feet.
#'  Merchantable volume requires actual height which is the measure of
#'  the standing height not including any broken/missing top portion.
#'    - if the input `tree_list` has one of: `ACTUALHT` | `actualht` | `tree_height_ft`
#'      , that column will be used as-is and assume feet as the units
#'    - if the input `tree_list` does not have one of those columns
#'      but includes `tree_height_m`
#'      , the metric units will be automatically converted to feet
#' * \[`HT` | `ht`\] - numeric. Total height (standing plus broken top portion) in feet.
#'  The derived height (`HT`)
#'  is the standing height plus the missing top
#'  height for trees with broken tops.
#'    - if the input `tree_list` does not have one of `HT` | `ht`
#'      but includes one of the `ACTUALHT` columns
#'      , `HT` will be set to `ACTUALHT`
#'      . This implies the standing height represents total height
#'      without consideration for any broken/missing top portion
#' * \[`DIA` | `dia` | `dbh_in` | `dbh_cm`\] - numeric.
#'  Diameter at breast height in inches.
#'    - if the input `tree_list` has one of: `DIA` | `dia` | `dbh_in`
#'      , that column will be used as-is and assume inches as the units
#'    - if the input `tree_list` does not have one of those columns
#'      but includes `dbh_cm`
#'      , the metric units will be automatically converted to inches
#' * \[`SPCD` | `spcd`\] - numeric. FIA species code.
#'  See: [https://usfs-public.box.com/v/FIA-TreeSpeciesList](https://usfs-public.box.com/v/FIA-TreeSpeciesList)
#'  or: [https://research.fs.usda.gov/products/dataandtools/fia-datamart](https://research.fs.usda.gov/products/dataandtools/fia-datamart)
#' * \[`DIVISION` | `division` | `fia_ecodivision`\] - character.
#' FIA ecodivision code from (Cleland et al. 2007).
#'    - if the input `tree_list` has one of the specified columns
#'      , that column will be used
#'    - if the input `tree_list` does not have one of the specified columns
#'      and is spatial (i.e. class `sf`)
#'      , the value will be automatically added by the function based
#'      on a spatial overlay with data internal to the package.
#' * \[`STDORGCD` | `stdorgcd`\] - numeric. Stand origin code for planted = `1` and
#'  natural = `0` stands, or `NA` (the default).
#'    - if the input `tree_list` has one of the specified columns
#'      , that column will be used
#'    - if the input `tree_list` does not have one of the specified columns
#'      , the value will be determined using the `default_stdorgcd` function
#'      argument which can be set to `NA`, the default value.
#'
#' @param tree_list A `data.frame` containing tree-level inventory records.
#' See [Description](#description) section.
#' @param default_stdorgcd numeric. Stand origin code for
#' planted = `1` and natural = `0` stands, or `NA` (the default).
#' @param curated_cols boolean. Return only the variables that have either
#' an equivalent FIADB variable
#' or are a primary, new output from the NSVB framework
#'
#' @return A `data.table` (or `data.frame`) containing the original input columns
#'   alongside predicted NSVB attributes. If a species code or species code and
#'   FIA ecodivision combination were not estimated within the NSVB framework,
#'   then that particular row will have `NA` for the NSVB attributes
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
#' * **FIA Ecodivision:** US Department of Agriculture, Forest Service (USFS)
#'   Forest Inventory and Analysis (FIA).
#'   [Ecological Provinces (Feature Layer)](https://data-usfs.hub.arcgis.com/datasets/d158684b88ff4505b6b35f78873e6d04/about)
#'   based on
#'   Cleland et al. ([2007](https://doi.org/10.2737/WO-GTR-76D)).
#'
#' @seealso [get_nsvb()] for related calculations.
#'
#' @examples
#' \dontrun{
#'  library(tidyverse)
#'  # apply trees_nsvb_volume_gross()
#'  westfall_tree_data_nsvb_volume_gross <-
#'    trees_nsvb_volume_gross(tree_list = westfall_tree_data)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_volume_gross)
#'  # that is so many columns, what if we just get the curated list?
#'  westfall_tree_data_nsvb_volume_gross <-
#'    trees_nsvb_volume_gross(tree_list = westfall_tree_data, curated_cols = T)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_volume_gross)
#'  # plot it
#'  ggplot2::ggplot(data = westfall_tree_data_nsvb_volume_gross) +
#'    ggplot2::geom_point(
#'      mapping = ggplot2::aes(
#'        x = ACTUALHT
#'        , y = V_tot_ib_Gross
#'        , color = as.factor(SPCD)
#'      )
#'      , size = 4
#'    ) +
#'    ggplot2::scale_color_brewer(palette = "Dark2") +
#'    ggplot2::labs(color = "SPCD") +
#'    ggplot2::theme_light()
#' }
#'
#' @export
#'
trees_nsvb_volume_gross <- function(
  tree_list
  , default_stdorgcd = NA
  , curated_cols = F
){
  # add check for fia_ecodivisions_sf like checks for treemap data
  maybe_include_fia_ecoprovinces_sf <- NULL

  # save name for later
  orig_names_temp <- names(tree_list)

  # set up HT, ACTUALHT, and DIA
  # will also check and throw error if missing
  tree_list <- tree_list %>%
    cols_set_nsvb_dia() %>%
    cols_set_nsvb_height() %>%
    cols_set_nsvb_spcd() %>%
    cols_set_nsvb_division(my_fia_ecoprovinces_sf = maybe_include_fia_ecoprovinces_sf) %>%
    cols_set_nsvb_stdorgcd(default_val = default_stdorgcd)

  req_cols_temp <- c("HT", "ACTUALHT", "DIA", "SPCD", "DIVISION", "STDORGCD")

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
    dplyr::select(xxx_join_id, HT, ACTUALHT, DIA, SPCD, DIVISION, STDORGCD)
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
  spp_vol_ib_all_div_spcd_gw <-
    spp_vol_ib_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_vol_bark_all_div_spcd_gw <-
    spp_vol_bark_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_vol_ob_all_div_spcd_gw <-
    spp_vol_ob_all %>%
    dplyr::mutate(
      STDORGCD = ifelse(is.na(STDORGCD), -1, STDORGCD)
    ) %>%
    dplyr::group_by(DIVISION,SPCD) %>%
    dplyr::slice_min(n=1, order_by = STDORGCD, with_ties = F) %>%
    dplyr::ungroup() %>%
    dplyr::select(-STDORGCD)

  spp_vol_ratio_all_div_spcd_gw <-
    spp_vol_ratio_all %>%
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
  safe_get_hm <- purrr::possibly(get_hm, otherwise = NA)
  safe_get_V_ratio <- purrr::possibly(get_V_ratio, otherwise = NA)
  ######################################################################################################
  # this method is defined in nsvb.Rmd
  # from https://github.com/mbrussell/NSVB
  # copied with slight adjustments
  ######################################################################################################
  nsvb_join_cols_temp <- c("DIVISION", "STDORGCD", "SPCD")
  tree_list_w_nsvb <-
    tree_list_w_nsvb %>%
    dplyr::ungroup() %>%
    # 1. Gross total stem wood volume, inside bark:
    dplyr::left_join(spp_vol_ib_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_ib_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      V_tot_ib_Gross = safe_get_nsvb(
        MODEL = MODEL
        , SPCD = SPCD
        , DIA = DIA
        , HT = HT
        , a = a, a1 = a1, b = b
        , b1 = b1, c = c, c1 = c1
        , WDSG = NA
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_ib_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # 2. Gross total stem bark volume
    dplyr::left_join(spp_vol_bark_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_bark_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      V_tot_bk_Gross = safe_get_nsvb(
        MODEL = MODEL
        , SPCD = SPCD
        , DIA = DIA
        , HT = HT
        , a = a, a1 = a1, b = b
        , b1 = b1, c = c, c1 = c1
        , WDSG = NA
      )
      # 3. Gross total stem outside-bark volume
      , V_tot_ob_Gross = V_tot_ib_Gross + V_tot_bk_Gross
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_bark_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # 4. Estimate height to merchantable top diameter (4.0-inch)
    dplyr::left_join(spp_vol_ob_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_ob_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      hm = ifelse(
        DIA >= 5
        , safe_get_hm(
          top_dia = 4
          , a = a, b = b, c = c
          , alpha = alpha, beta = beta
          , DIA = DIA, HT = HT
        )
        , NA
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_ob_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # 5. Estimate merchantable wood volume – volume ratios to stump & merchantable top
    dplyr::left_join(spp_vol_ratio_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_ratio_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      R_1 = safe_get_V_ratio(h1 = 1, HT = HT, alpha = alpha, beta = beta)
      , R_m = ifelse(
        DIA >= 5
        , safe_get_V_ratio(
          h1 = hm, HT = HT
          , alpha = alpha, beta = beta
        )
        , NA
      )
      , R_m_2 = safe_get_V_ratio(
        h1 = ACTUALHT, HT = HT
        , alpha = alpha, beta = beta
      )
      , V_mer_ib_Gross = (R_m * V_tot_ib_Gross ) - (R_1 * V_tot_ib_Gross)
      , V_mer_ob_Gross = (R_m * V_tot_ob_Gross ) - (R_1 * V_tot_ob_Gross)
      , V_mer_bk_Gross = V_mer_ob_Gross - V_mer_ib_Gross
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_ratio_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # Volume in the sawlog portion of the stem
    dplyr::left_join(spp_vol_ob_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_ob_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      hm_saw = ifelse(
        SPCD < 300 & DIA >= 9.0
        , safe_get_hm(
          top_dia = 7
          , a = a, b = b, c = c
          , alpha = alpha, beta = beta
          , DIA = DIA, HT = HT
        )
        , ifelse(
          SPCD >= 300 & DIA >= 11.0
          , safe_get_hm(
            top_dia = 9
            , a = a, b = b, c = c
            , alpha = alpha, beta = beta
            , DIA = DIA, HT = HT
          )
          , NA
        )
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_ob_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # Sawlog volumes ratios - stump and merchantable height
    dplyr::left_join(spp_vol_ratio_all, by = nsvb_join_cols_temp) %>%
    ### !!!!!!!!!!!!!!!!! GW add ###
    dplyr::rows_patch(spp_vol_ratio_all_div_spcd_gw, by = c("DIVISION","SPCD"), unmatched = "ignore") %>%
    ### !!!!!!!!!!!!!!!!! GW add end ###
    dplyr::rowwise() %>%
    dplyr::mutate(
      R_s = safe_get_V_ratio(
        h1 = hm_saw
        , HT = HT
        , alpha = alpha
        , beta = beta
      )
    ) %>%
    dplyr::select(
      -base::setdiff(names(spp_vol_ratio_all),nsvb_join_cols_temp)
    ) %>%
    dplyr::ungroup() %>%
    # More tree-level calcs here
    #### GW add.... i'm going to break this into columns that require CULL and those that don't
    dplyr::mutate(
      V_saw_ib_Gross = (R_s * V_tot_ib_Gross) - (R_1 * V_tot_ib_Gross)
      , V_saw_ob_Gross = (R_s * V_tot_ob_Gross) - (R_1 * V_tot_ob_Gross)
      , V_saw_bk_Gross = V_saw_ob_Gross - V_saw_ib_Gross
      , V_stump_ob_Gross = (R_1 * V_tot_ob_Gross)
      , V_stump_ib_Gross = (R_1 * V_tot_ib_Gross)
      , V_stump_bk_Gross = V_stump_ob_Gross - V_stump_ib_Gross
      , V_top_ob_Gross = V_tot_ob_Gross - V_mer_ob_Gross - V_stump_ob_Gross
      , V_top_ib_Gross = V_tot_ib_Gross - V_mer_ib_Gross - V_stump_ib_Gross
      , V_top_bk_Gross = V_top_ob_Gross - V_top_ib_Gross
    )
    # #### GW add.... these aren't defined in Westfall or https://github.com/mbrussell/NSVB
    # dplyr::select(
    #   -c(
    #     R_m_2, hm_saw
    #   )
    # )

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
      # , get_col_names_trees_nsvb_volume_sound()
    )

    tree_list <-
      tree_list %>%
      # get rid of columns we'll create
      dplyr::select( -dplyr::any_of(c(
        "hey_xxxxxxxxxx"
        , possible_cols_temp[!possible_cols_temp %in% get_col_names_trees_nsvb_curated()]
      )))
  }

  # return
  return(tree_list)
}
