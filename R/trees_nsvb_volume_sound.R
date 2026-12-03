#' @title Estimate NSVB sound volume for tree-level data
#'
#' @description
#' `trees_nsvb_volume_sound()` uses the input tree list to estimate NSVB sound
#' volume values.
#'
#' ```{r, child = "man/rmd/shared-desc.Rmd"}
#' ```
#' ```{r, child = "man/rmd/shared-desc_sound.Rmd"}
#' ```
#'
#' @inheritParams trees_nsvb_volume_gross
#' @param default_statuscd numeric. Status code indicating
#'  whether the tree is live = `1` (the default), dead = `2`, or cut = `3`
#'  at the time of measurement.
#' @param default_cull numeric. The percentage,
#'  on a scale from 0 to 100 (percentage points),
#'  of rotten/missing wood in the main stem below any missing top.
#'  The default is to use no cull (`0`).
#'
#' @return A `data.table` (or `data.frame`) containing the original input columns
#'   alongside predicted NSVB attributes. If a species code or species code and
#'   FIA ecodivision combination were not estimated within the NSVB framework,
#'   then that particular row will have `NA` for the NSVB attributes
#'
#' @inherit trees_nsvb_volume_gross references
#'
#' @details `trees_nsvb_volume_sound()` requires that
#' that all NSVB calculations from [trees_nsvb_volume_gross()]
#' are available in the input tree list.
#' To enhance the usability of the package, `trees_nsvb_volume_sound()`
#' automatically checks for the required columns and implements
#' [trees_nsvb_volume_gross()] if needed. This means that users desiring
#' NSVB sound volume estimates need only run `trees_nsvb_volume_sound()`
#' as a single-step solution.
#'
#' @seealso [trees_nsvb_volume_gross()] for calculations
#' that are required prior to running `trees_nsvb_volume_sound()`.
#'
#' @examples
#' \dontrun{
#'  library(tidyverse)
#'  # apply trees_nsvb_volume_sound()
#'  westfall_tree_data_nsvb_volume_sound <-
#'   trees_nsvb_volume_sound(tree_list = westfall_tree_data)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_volume_sound)
#'  # notice, the `westfall_tree_data` does not already have the
#'  # NSVB gross volume estimates and
#'  # `trees_nsvb_volume_sound()` automatically calculated those values
#'  # by calling `trees_nsvb_volume_gross()` without additional user input
#'  dplyr::glimpse(westfall_tree_data)
#'  # that is so many columns, what if we just get the curated list?
#'  westfall_tree_data_nsvb_volume_sound <-
#'   trees_nsvb_volume_sound(tree_list = westfall_tree_data, curated_cols = T)
#'  # huh?
#'  dplyr::glimpse(westfall_tree_data_nsvb_volume_sound)
#'  # plot it
#'  ggplot2::ggplot(
#'      data = westfall_tree_data_nsvb_volume_sound
#'      , mapping = ggplot2::aes(
#'        x = ACTUALHT
#'        , fill = as.factor(SPCD)
#'      )
#'    ) +
#'    ggplot2::geom_point(
#'      mapping = ggplot2::aes(y = V_tot_ib_Gross, shape = "gross")
#'      , size = 4, alpha = 0.7
#'    ) +
#'    ggplot2::geom_point(
#'      mapping = ggplot2::aes(y = V_tot_ib_Sound, shape = "sound")
#'      , size = 4, alpha = 0.7
#'    ) +
#'    ggplot2::scale_shape_manual(
#'      values = c("gross" = 21, "sound" = 22)
#'    ) +
#'    ggplot2::scale_fill_brewer(palette = "Dark2") +
#'    ggplot2::labs(
#'      fill = "SPCD", shape = "Volume Type"
#'      , y = "cubic-foot volume"
#'    ) +
#'    ggplot2::theme_light() +
#'    ggplot2::guides(
#'      fill = ggplot2::guide_legend(override.aes = list(shape = 21))
#'    )
#' }
#'
#' @export
#'

trees_nsvb_volume_sound <- function(
  tree_list
  , default_stdorgcd = NA
  , default_statuscd = 1L
  , default_cull = 0
  , curated_cols = F
) {

  # did this already go through trees_nsvb_volume_gross() ???
  if(
    !all(
      get_col_names_trees_nsvb_volume_gross()
      %in%
      names(tree_list)
    )
  ){
    # try to go through trees_nsvb_volume_gross() then
    message("NSVB volume columns not found...attempting to estimate with trees_nsvb_volume_gross()")
    tree_list <- trees_nsvb_volume_gross(
      tree_list = tree_list
      , default_stdorgcd = default_stdorgcd
      # force this to F so we get all cols needed to calc subsequent vals
      , curated_cols = F
    )
  }

  # save name for later
  orig_names_temp <- names(tree_list)

  # check data
  tree_list <- tree_list %>%
    cols_set_nsvb_cull(default_val = default_cull) %>%
    cols_set_nsvb_statuscd(default_val = default_statuscd) %>%
    cols_set_nsvb_height()

  req_cols_temp <- c("HT", "ACTUALHT", "STATUSCD", "CULL",get_col_names_trees_nsvb_volume_gross())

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
      "xxx_join_id",req_cols_temp
    )))
  # save the names so we know what was added
  hey_names_temp <- names(tree_list_w_nsvb)

  ######################################################################################################
  # this method is defined in nsvb.Rmd
  # from https://github.com/mbrussell/NSVB
  # copied with slight adjustments
  ######################################################################################################
  tree_list_w_nsvb <-
    tree_list_w_nsvb %>%
    dplyr::ungroup() %>%
    # More tree-level calcs here
    dplyr::mutate(
      V_top_bk_Sound = 0

      # broken tops

      , V_mer_ib_Sound = ((R_m_2 * V_tot_ib_Gross) - (R_1 * V_tot_ib_Gross)) *
        (1 - CULL/100)
      , V_mer_ib_Sound2 = ((R_m_2 * V_tot_ib_Gross) - (R_1 * V_tot_ib_Gross)) *
        (1 - 0/100)
      , V_mer_bk_Sound = ((R_m_2 * V_tot_bk_Gross) - (R_1 * V_tot_bk_Gross))
      , V_mer_ob_Sound = V_mer_ib_Sound + V_mer_bk_Sound
      , V_mer_ob_Sound2 = V_mer_ib_Sound2 + V_mer_bk_Sound
      , V_stump_ib_Sound = V_stump_ib_Gross * (1 - CULL/100)
      , V_stump_ob_Sound = V_stump_ib_Sound + V_stump_bk_Gross

      # Live trees
      , V_tot_ib_Sound = ifelse(
        STATUSCD == 1
        , V_tot_ib_Gross * (1 - CULL/100)
        , V_mer_ib_Sound + V_stump_ib_Sound
      )
      , V_mer_ib_Sound2 = ((R_m_2 * V_tot_ib_Gross) - (R_1 * V_tot_ib_Gross)) *
        (1 - 0/100)
      , V_stump_ib_Sound2 = V_stump_ib_Gross * (1 - 0/100)
      , V_stump_ob_Sound2 = V_stump_ib_Sound2 + V_stump_bk_Gross
      , V_tot_ib_Sound2 = V_mer_ib_Sound2 + V_stump_ib_Sound2
      , V_tot_bk_Sound =  V_tot_bk_Gross
      , V_tot_ob_Sound = V_tot_ib_Sound + V_tot_bk_Sound
      , V_tot_bk_Sound2 =  V_tot_ob_Sound - V_tot_ib_Sound2
      , V_tot_ob_Sound2 = V_mer_ob_Sound2 + V_stump_ob_Sound2



      , V_tot_ob_Sound = ifelse(
        ACTUALHT == HT
        , V_tot_ib_Sound + V_tot_bk_Sound
        , V_mer_ob_Sound + V_stump_ob_Sound
      )
      , V_tot_bk_Sound = ifelse(
        ACTUALHT == HT
        , V_tot_bk_Gross
        , V_tot_ob_Sound - V_tot_ib_Sound
      )

      # Snags
      , V_top_ob_Sound = V_tot_ob_Sound - V_mer_ob_Sound - V_stump_ob_Sound
      , V_top_ib_Sound = V_tot_ib_Sound - V_mer_ib_Sound - V_stump_ib_Sound
      , V_top_bk = V_top_ob_Sound - V_top_ib_Sound

      # Missing
      , V_miss_ob_Gross = ifelse(
        V_tot_ob_Gross * (1 - R_m_2) >= 0
        , V_tot_ob_Gross * (1 - R_m_2)
        , V_tot_ob_Gross * (1 - 0)
      )
      , V_miss_ib_Gross = V_tot_ib_Gross * (1 - R_m_2)
      , V_miss_ib_Gross2 = ifelse(is.na(V_miss_ib_Gross), 0, V_miss_ib_Gross)
      , V_miss_bk_Gross = V_miss_ob_Gross - V_miss_ib_Gross2
      , V_top_ib_Sound2 = (V_tot_ib_Gross - V_mer_ib_Gross - V_stump_ib_Gross - V_miss_ib_Gross2) *
        (1-CULL/100)
      , V_top_ob_Sound2 = V_top_ib_Sound2 + V_tot_bk_Gross *
        (1 - R_m) - V_miss_bk_Gross
      , V_top_bk_Sound2 = V_top_ob_Sound2 - V_top_ib_Sound2

      , V_mer_ib_Sound3 = V_mer_ib_Gross * (1 - CULL/100)
      , V_stump_ib_Sound3 = V_stump_ib_Gross * (1 - CULL/100)
      , V_tot_ib_Sound3 = (V_mer_ib_Sound3 + V_stump_ib_Sound3 + V_top_ib_Sound2)
      , V_tot_ob_Sound2 = (V_tot_ib_Sound3 + V_tot_bk_Gross - V_miss_bk_Gross)
      , V_tot_bk_Sound2 = (V_tot_ob_Sound2 - V_tot_ib_Sound3)
    )

  ######################################################################################################
  # add nsvb volume to original data
  ######################################################################################################
  new_names_temp <- base::setdiff(names(tree_list_w_nsvb),hey_names_temp)

  # # some of these calculations resulted in negative volume values...impossible????
  # # not sure if this messes up biomasss....
  # ### !!!!!!!!!!!!!!!!! GW add ###
  # tree_list_w_nsvb <-
  #   tree_list_w_nsvb %>%
  #     dplyr::mutate(dplyr::across(
  #       .cols = dplyr::all_of(new_names_temp)
  #       , .fns = ~ifelse(.x<0 & !is.na(.x),0,.x)
  #     ))
  # ### !!!!!!!!!!!!!!!!! GW add end ###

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
