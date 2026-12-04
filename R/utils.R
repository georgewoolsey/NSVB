# Internal utility functions for nsvb
# Not exported and no .Rd documentation generated

######################################################################################################
# check data for column missing in data or if all records missing
# will throw an error if either condition
# borrowed from `cloud2trees`
######################################################################################################
check_df_cols_all_missing <- function(df, col_names, all_numeric=T, check_vals_missing=T) {
  # check if data.frame
  if(!inherits(df, "data.frame")){
    stop(paste0(
      "`df` must be a data.frame"
    ))
  }
  ######################################
  # ensure all columns exist
  ######################################
    nms <- names(df) %>% dplyr::coalesce("")
    has_cols <- col_names %>%
      purrr::map(function(x){
        stringr::str_equal(nms, x) %>%
        any() # do any columns match
      }) %>%
      unlist()

    if(all(has_cols)==F){
      stop(paste0(
        "the data does not contain the columns: "
        , paste(col_names[!has_cols], collapse = ", ")
        , "\n this data must exist"
      ))
    }
  ######################################
  # ensure all columns aren't missing all data
  ######################################
  if(check_vals_missing==F){return(T)}
  if(all_numeric == T){
    all_missing_cols <- df %>%
      sf::st_drop_geometry() %>%
      dplyr::select(dplyr::all_of(col_names)) %>%
      dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(is.na(as.numeric(.))))) %>%
      tidyr::pivot_longer(dplyr::everything()) %>%
      dplyr::mutate(all_missing = value==nrow(df)) %>%
      dplyr::filter(all_missing==T) %>%
      dplyr::pull(name)
  }else{
    all_missing_cols <- df %>%
      sf::st_drop_geometry() %>%
      dplyr::select(dplyr::all_of(col_names)) %>%
      dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(is.na(.)))) %>%
      tidyr::pivot_longer(dplyr::everything()) %>%
      dplyr::mutate(all_missing = value==nrow(df)) %>%
      dplyr::filter(all_missing==T) %>%
      dplyr::pull(name)
  }

  if(length(all_missing_cols)>0){
    stop(paste0(
      "the columns listed below have all missing data:\n   "
      , paste(all_missing_cols, collapse = ", ")
    ))
  }

  # return
  return(T)
}

######################################################################################################
### function to set DIA in inches depending on what's in the data
######################################################################################################
cols_set_nsvb_dia <- function(df) {
  # diameter check
  if(any(stringr::str_equal(names(df), "DIA"))){
    df <- df %>% dplyr::mutate(DIA = as.numeric(DIA))
  }else if(any(stringr::str_equal(names(df), "dia"))){
    df <- df %>% dplyr::mutate(DIA = as.numeric(dia))
  }else if(any(stringr::str_equal(names(df), "dbh_in"))){
    df <- df %>% dplyr::mutate(DIA = as.numeric(dbh_in))
  }else if(any(stringr::str_equal(names(df), "dbh_cm"))){
    df <- df %>% dplyr::mutate(DIA = as.numeric(dbh_cm)/2.54)
  }else{
    stop(paste0(
      "the data does not contain the columns `DIA`, `dbh_cm`, or `dbh_in`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  check_df_cols_all_missing(df = df, col_names = "DIA", all_numeric = T)

  return(df)
}
######################################################################################################
### function to set ACTUALHT, HT in feet depending on what's in the data
######################################################################################################
cols_set_nsvb_height <- function(df) {
  # height check: ACTUALHT
  if(any(stringr::str_equal(names(df), "ACTUALHT"))){
    df <- df %>% dplyr::mutate(ACTUALHT = as.numeric(ACTUALHT))
  }else if(any(stringr::str_equal(names(df), "actualht"))){
    df <- df %>% dplyr::mutate(ACTUALHT = as.numeric(actualht))
  }else if(any(stringr::str_equal(names(df), "tree_height_ft"))){
    df <- df %>% dplyr::mutate(ACTUALHT = as.numeric(tree_height_ft))
  }else if(any(stringr::str_equal(names(df), "tree_height_m"))){
    df <- df %>% dplyr::mutate(ACTUALHT = as.numeric(tree_height_m)*3.281)
  }else{
    stop(paste0(
      "the data does not contain the columns `ACTUALHT`, `tree_height_m`, or `tree_height_ft`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }
  check_df_cols_all_missing(df = df, col_names = "ACTUALHT", all_numeric = T)

  # actual height check
  if(any(stringr::str_equal(names(df), "HT"))){
    df <- df %>% dplyr::mutate(HT = as.numeric(HT))
  }else if(any(stringr::str_equal(names(df), "ht"))){
    df <- df %>% dplyr::mutate(HT = as.numeric(ht))
  }else if(any(stringr::str_equal(names(df), "ACTUALHT"))){
    message("...setting HT to ACTUALHT")
    df <- df %>% dplyr::mutate(HT = ACTUALHT)
  }else{
    stop(paste0(
      "the data does not contain the columns `HT`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }
  check_df_cols_all_missing(df = df, col_names = "HT", all_numeric = T)

  return(df)
}
######################################################################################################
### function to set SPCD depending on what's in the data
######################################################################################################
cols_set_nsvb_spcd <- function(df) {
  # SPCD check
  if(any(stringr::str_equal(names(df), "SPCD"))){
    df <- df %>% dplyr::mutate(SPCD = as.numeric(SPCD))
  }else if(any(stringr::str_equal(names(df), "spcd"))){
    df <- df %>% dplyr::mutate(SPCD = as.numeric(spcd))
  }else{
    stop(paste0(
      "the data does not contain the columns `SPCD` or `spcd`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }
  check_df_cols_all_missing(df = df, col_names = "SPCD", all_numeric = T)

  ### !!!!!!!!!!!!!!!! could check against possible values from lookup table

  return(df)
}
######################################################################################################
# first, function to check and make it spatial points
## same as cloud2trees:::check_spatial_points() but removes treeID requirement
######################################################################################################
check_spatial_points <- function(
  tree_list
  , crs = NA
){
  ##################################
  # convert to spatial points data
  ##################################
  if(inherits(tree_list, "sf")){
    # if points, just use it
    if( sf::st_is(tree_list, type = c("POINT", "MULTIPOINT")) %>% all() ){
      tree_tops <- tree_list %>% dplyr::ungroup()
    }else{ # if spatial but not points, drop geom and set to points
      tree_tops <- tree_list %>%
        dplyr::ungroup() %>%
        sf::st_centroid()
    }
  }else{ # not spatial data
    # convert from data.frame to spatial points
    if(!inherits(tree_list, "data.frame")){
      stop("must pass a data.frame or sf object to the `tree_list` parameter")
    }
    if(is.na(crs) || is.na(readr::parse_number(as.character(crs)))){
      stop("must provide the EPSG code in `crs` parameter for the projection of x,y data")
    }
    if(
      !(stringr::str_equal(nms, "tree_x") %>% any())
      || !(stringr::str_equal(nms, "tree_y") %>% any())
    ){ # doesn't contain x,y
      stop("must provide the columns `tree_x` and `tree_y`")
    }
    tree_tops <- tree_list %>%
      dplyr::ungroup() %>%
      sf::st_as_sf(
        coords = c("tree_x", "tree_y")
        , crs = paste0( "EPSG:", readr::parse_number(as.character(crs)) )
        , remove = F
      )
  }

  return(tree_tops)
}
######################################################################################################
### function to spatially overlay trees with FIA ecodivision
######################################################################################################
get_fia_ecoprovince <- function(tree_list, crs = NA) {
  # load internal
  my_fia_ecoprovinces_sf <- utils::getFromNamespace("fia_ecoprovinces_sf", "nsvb")

  # my_fia_ecoprovinces_sf has to be spatial
  if(
    !inherits(my_fia_ecoprovinces_sf, "sf") &&
    !all( sf::st_is(my_fia_ecoprovinces_sf, type = c("POLYGON", "MULTIPOLYGON")) )
  ){
    stop("`my_fia_ecoprovinces_sf` must be spatial polygons `sf` class")
  }
  if(!any(stringr::str_equal(names(my_fia_ecoprovinces_sf),"fia_ecoprovince"))){
    stop("`my_fia_ecoprovinces_sf` must include `fia_ecoprovince` column")
  }
  if(!any(stringr::str_equal(names(my_fia_ecoprovinces_sf),"fia_ecodivision"))){
    stop("`my_fia_ecoprovinces_sf` must include `fia_ecodivision` column")
  }

  # add a join id
  if(!inherits(tree_list, "sf")){
    stop("must pass a sf object to the `tree_list` parameter")
  }
  tree_list <- tree_list %>% dplyr::ungroup() %>% dplyr::mutate(xxx_ep_join_id = dplyr::row_number())

  # check/make spatial points
  tree_tops <- check_spatial_points(tree_list=tree_list, crs=crs) %>% dplyr::select(xxx_ep_join_id)

  # do the spatial join
  tree_tops <-
    tree_tops %>%
    sf::st_join(
      my_fia_ecoprovinces_sf %>%
        dplyr::select(fia_ecoprovince,fia_ecodivision) %>%
        dplyr::filter(!is.na(fia_ecoprovince),!is.na(fia_ecodivision)) %>%
        sf::st_transform(sf::st_crs(tree_tops))
      , left = T
      , largest = T
    ) %>%
    sf::st_drop_geometry()

  # add to original data without the spatial
  if(nrow(tree_tops)==0){
    return(tree_list %>% dplyr::select(-xxx_ep_join_id))
  }else{
    return(
      tree_list %>%
      # get rid of columns we'll create
      dplyr::select( -dplyr::any_of(c(
        "hey_xxxxxxxxxx"
        , "fia_ecoprovince"
        , "fia_ecodivision"
      ))) %>%
      # join
      dplyr::left_join(tree_tops, by = "xxx_ep_join_id", relationship = "one-to-one") %>%
      dplyr::select(-xxx_ep_join_id)
    )
  }
}
######################################################################################################
### function to set DIVISION depending on what's in the data
######################################################################################################
cols_set_nsvb_division <- function(df) {
  # DIVISION check
  if(any(stringr::str_equal(names(df), "DIVISION"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(DIVISION),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "division"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(division),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "fia_ecodivision"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(fia_ecodivision),"\\s+") )
  }else if(
    inherits(df,"sf")
  ) {
    message("FIA ecodivision column not found...attempting spatial overlay")
    df <- get_fia_ecoprovince(tree_list = df)
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(fia_ecodivision),"\\s+") )
  }else{
    stop(paste0(
      "the data does not contain the columns `DIVISION` or `fia_ecodivision`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }
  # it's possible that none of the tree records were within a valid ecoprovince
  # even after matching with get_fia_ecoprovince()
  check_df_cols_all_missing(df = df, col_names = "DIVISION", all_numeric = F)

  ### !!!!!!!!!!!!!!!! could check against possible values from lookup table

  return(df)
}
######################################################################################################
### function to set PROVINCE depending on what's in the data
######################################################################################################
cols_set_nsvb_province <- function(df) {
  # PROVINCE check
  if(any(stringr::str_equal(names(df), "PROVINCE"))){
    df <- df %>% dplyr::mutate( PROVINCE = stringr::str_remove_all(as.character(PROVINCE),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "province"))){
    df <- df %>% dplyr::mutate( PROVINCE = stringr::str_remove_all(as.character(province),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "fia_ecoprovince"))){
    df <- df %>% dplyr::mutate( PROVINCE = stringr::str_remove_all(as.character(fia_ecoprovince),"\\s+") )
  }else if(
    inherits(df,"sf")
  ) {
    message("FIA ecoprovince column not found...attempting spatial overlay")
    df <- get_fia_ecoprovince(tree_list = df)
    df <- df %>% dplyr::mutate( PROVINCE = stringr::str_remove_all(as.character(fia_ecoprovince),"\\s+") )
  }else{
    stop(paste0(
      "the data does not contain the columns `PROVINCE` or `fia_ecoprovince`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  # it's possible that none of the tree records were within a valid ecoprovince
  # even after matching with get_fia_ecoprovince()

  ## PROVINCE is only used for dead trees with, broken tops from Table S11:
  ## "Mean crown ratio (CR) percentage by
  ##    ecoprovince and hardwood vs. softwood species classification."
  ## ....
  ## since these are rare cases, we'll exempt province from the all missing check
  # check_df_cols_all_missing(df = df, col_names = "PROVINCE", all_numeric = F)

  ### !!!!!!!!!!!!!!!! could check against possible values from lookup table

  return(df)
}
######################################################################################################
### function to set STDORGCD depending on what's in the data
######################################################################################################
cols_set_nsvb_stdorgcd <- function(df, default_val = NA){
  default_val <- dplyr::coalesce(as.integer(default_val), as.integer(NA))
  # STDORGCD check
  if(any(stringr::str_equal(names(df), "STDORGCD"))){
    df <- df
  }else if(any(stringr::str_equal(names(df), "stdorgcd"))){
    df <- df %>% dplyr::mutate(STDORGCD = stdorgcd)
  }else if(T){ ### !!!! this just sets it to a default
    df <- df %>% dplyr::mutate(STDORGCD = default_val)
  }else{
    stop(paste0(
      "the data does not contain the columns `STDORGCD`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  # check valid values
  if(any( dplyr::coalesce(df$STDORGCD,0)%%1 != 0 )){stop("STDORGCD must be integer without decimal values")}
  if(!all( df$STDORGCD %in% c(1,0,NA) )){stop("STDORGCD must be integer value of 1, 0, or NA")}

  # do it as int
  df <- df %>% dplyr::mutate(STDORGCD = dplyr::coalesce(as.integer(STDORGCD), default_val))

  return(df)
}
######################################################################################################
### function to set CULL depending on what's in the data
######################################################################################################
cols_set_nsvb_cull <- function(df, default_val = 0){
  default_val <- dplyr::coalesce(as.numeric(default_val), 0)
  # CULL check
  if(any(stringr::str_equal(names(df), "CULL"))){
    df <- df %>% dplyr::mutate(CULL = as.numeric(CULL))
  }else if(any(stringr::str_equal(names(df), "cull"))){
    df <- df %>% dplyr::mutate(CULL = as.numeric(cull))
  }else if(T){ ### !!!! this just sets it to a default
    df <- df %>% dplyr::mutate(CULL = default_val)
  }else{
    stop(paste0(
      "the data does not contain the columns `CULL`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  ## CULL should be on 0-100 scale...check and fix if a user put it in on 0-1 scale (as decimals..)
  df <-
    df %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      xxxx_not_na_zero = !is.na(CULL) & CULL != 0 # all values defined
      , xxxx_has_dec = xxxx_not_na_zero & (CULL%%1 != 0) & (CULL<1) # defined values less than 1 that are decimals
      # prop of vals with decimals
      , xxxx_prop_dec = sum(xxxx_has_dec, na.rm = T) / sum(xxxx_not_na_zero, na.rm = T)
      , xxxx_prop_dec = dplyr::coalesce(xxxx_prop_dec,0)
      # if over half of defined values are less than one and have decimals, convert to 0-100 scale
      , CULL = ifelse(
        xxxx_prop_dec > 0.5
        , CULL*100
        , CULL
      )
      , CULL = dplyr::case_when(
        CULL>100 ~ 100
        , CULL<0 ~ 0
        , T ~ CULL
      )
    ) %>%
    # drop all temp cols
    dplyr::select(-c(xxxx_not_na_zero,xxxx_has_dec,xxxx_prop_dec))

  check_df_cols_all_missing(df = df, col_names = "CULL", all_numeric = T)

  return(df)
}
######################################################################################################
### function to set STATUSCD depending on what's in the data
######################################################################################################
cols_set_nsvb_statuscd <- function(df, default_val = 1L){
  default_val <- dplyr::coalesce(default_val, 1L)
  # STATUSCD check
  if(any(stringr::str_equal(names(df), "STATUSCD"))){
    df <- df
  }else if(any(stringr::str_equal(names(df), "statuscd"))){
    df <- df %>% dplyr::mutate(STATUSCD = statuscd)
  }else if(T){ ### !!!! this just sets it to a default
    df <- df %>% dplyr::mutate(STATUSCD = default_val)
  }else{
    stop(paste0(
      "the data does not contain the columns `STATUSCD` or `statuscd`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  # check valid values
  if(any( dplyr::coalesce(df$STATUSCD,0)%%1 != 0 )){stop("STATUSCD must be integer without decimal values")}
  if(!all( df$STATUSCD %in% c(1,2,3,NA) )){stop("STATUSCD must be integer value of 1, 2, or 3")}

  # do it as int
  df <- df %>% dplyr::mutate(STATUSCD = dplyr::coalesce(as.integer(STATUSCD), default_val))

  check_df_cols_all_missing(df = df, col_names = "STATUSCD", all_numeric = T)

  return(df)
}

######################################################################################################
### function to set DECAYCD depending on what's in the data
######################################################################################################
cols_set_nsvb_decaycd <- function(df, default_val = 0L){
  default_val <- dplyr::coalesce(default_val, 0L)
  # DECAYCD check
  if(any(stringr::str_equal(names(df), "DECAYCD"))){
    df <- df
  }else if(any(stringr::str_equal(names(df), "decaycd"))){
    df <- df %>% dplyr::mutate(DECAYCD = decaycd)
  }else if(T){ ### !!!! this just sets it to a default
    df <- df %>% dplyr::mutate(DECAYCD = default_val)
  }else{
    stop(paste0(
      "the data does not contain the columns `DECAYCD` or `decaycd`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }

  # check valid values
  if(any( dplyr::coalesce(df$DECAYCD,0)%%1 != 0 )){stop("DECAYCD must be integer without decimal values")}
  if(!all( df$DECAYCD %in% c(0,1,2,3,4,5,NA) )){stop("DECAYCD must be integer value of 1-5 or NA")}

  # do it as int
  df <- df %>% dplyr::mutate(DECAYCD = dplyr::coalesce(as.integer(DECAYCD), default_val))

  check_df_cols_all_missing(df = df, col_names = "DECAYCD", all_numeric = T)

  return(df)
}

######################################################################################################
### function to set CR depending on what's in the data
######################################################################################################
cols_set_nsvb_cr <- function(df, default_val = NA){
  default_val <- dplyr::coalesce(default_val, NA)
  cbh_nms_temp <- c("tree_cbh_m", "tree_cbh_ft", "cbh_m", "cbh_ft")
  ht_nms_temp <- c("HT", "ht", "tree_height_ft", "tree_height_m")

  # CR check
  if(any(stringr::str_equal(names(df), "CR"))){
    df <- df %>% dplyr::mutate(CR = as.numeric(CR))
  }else if(any(stringr::str_equal(names(df), "cr"))){
    df <- df %>% dplyr::mutate(CR = as.numeric(cr))
  }else if(
    any(
      cbh_nms_temp %in% names(df)
    ) &&
    any(
      ht_nms_temp %in% names(df)
    )
  ){
    had_actualht_temp <- ifelse(
      any(stringr::str_equal(names(df), "ACTUALHT"))
      , T
      , F
    )
    had_ht_temp <- ifelse(
      any(stringr::str_equal(names(df), "HT"))
      , T
      , F
    )
    # get height first
    df <- cols_set_nsvb_height(df) ## height will be named "ACTUALHT"

    # pick a cbh
    # get the first matching name
    col_idx_temp <- which(names(df) %in% cbh_nms_temp)[1]
    which_cbh_nm_temp <- names(df)[col_idx_temp]
    df$xxxx_cbh <- sf::st_drop_geometry(df)[,col_idx_temp]

    if(stringr::str_ends(which_cbh_nm_temp,"_m")){
      df$xxxx_cbh <- as.numeric(df$xxxx_cbh)*3.281
    }else{
      df$xxxx_cbh <- as.numeric(df$xxxx_cbh)
    }

    # make CR
    df <- df %>%
      dplyr::mutate(
        CR = dplyr::case_when(
          xxxx_cbh > ACTUALHT ~ 0
          , xxxx_cbh < 0 ~ 100
          , dplyr::coalesce(ACTUALHT,0)==0  ~ NA
          , T ~ (ACTUALHT-xxxx_cbh)/ACTUALHT*100
        )
      ) %>%
      dplyr::select(-xxxx_cbh)

    # clean up
    if(!had_actualht_temp){
      df <- df %>% dplyr::select(-ACTUALHT)
    }
    if(!had_ht_temp){
      df <- df %>% dplyr::select(-HT)
    }

  }else if(T){ ### !!!! this just sets it to a default
    df <- df %>% dplyr::mutate(CR = as.numeric(default_val))
  }else{
    stop(paste0(
      "the data does not contain the column `CR` OR "
      , "  \n one of: ", paste0(cbh_nms_temp,collapse = ", ")
      , "  \n AND one of: ", paste0(ht_nms_temp,collapse = ", ")
    ))
  }

  ## CR should be on 0-100 scale...check and fix if a user put it in on 0-1 scale (as decimals..)
  df <-
    df %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      xxxx_not_na_zero = !is.na(CR) # all values defined
      , xxxx_has_dec = xxxx_not_na_zero & (CR%%1 != 0) & (CR<1) # defined values less than 1 that are decimals
      # prop of vals with decimals
      , xxxx_prop_dec = sum(xxxx_has_dec, na.rm = T) / sum(xxxx_not_na_zero, na.rm = T)
      , xxxx_prop_dec = dplyr::coalesce(xxxx_prop_dec,0)
      # if over half of defined values are less than one and have decimals, convert to 0-100 scale
      , CR = ifelse(
        xxxx_prop_dec > 0.5
        , CR*100
        , CR
      )
      , CR = dplyr::case_when(
        CR>100 ~ 100
        , CR<0 ~ 0
        , T ~ CR
      )
    ) %>%
    # drop all temp cols
    dplyr::select(-c(xxxx_not_na_zero,xxxx_has_dec,xxxx_prop_dec))

  return(df)
}

######################################################################################################
# and a function that returns all of the variable names created in the trees_nsvb_volume_sound() function
######################################################################################################
get_col_names_trees_nsvb_volume_sound <- function() {
  c(
    "V_top_bk_Sound","V_mer_ib_Sound","V_mer_ib_Sound2","V_mer_bk_Sound","V_mer_ob_Sound"
    ,"V_mer_ob_Sound2","V_stump_ib_Sound","V_stump_ob_Sound","V_tot_ib_Sound","V_stump_ib_Sound2"
    ,"V_stump_ob_Sound2","V_tot_ib_Sound2","V_tot_bk_Sound","V_tot_ob_Sound","V_tot_bk_Sound2"
    ,"V_tot_ob_Sound2","V_top_ob_Sound","V_top_ib_Sound","V_top_bk","V_miss_ob_Gross","V_miss_ib_Gross"
    ,"V_miss_ib_Gross2","V_miss_bk_Gross","V_top_ib_Sound2","V_top_ob_Sound2","V_top_bk_Sound2"
    ,"V_mer_ib_Sound3","V_stump_ib_Sound3","V_tot_ib_Sound3"
  )
}

######################################################################################################
# and a function that returns all of the variable names created in the trees_nsvb_volume_gross() function
######################################################################################################
get_col_names_trees_nsvb_volume_gross <- function() {
  c(
    "V_tot_ib_Gross","V_tot_bk_Gross","V_tot_ob_Gross","hm","R_1"
    ,"R_m","R_m_2","V_mer_ib_Gross","V_mer_ob_Gross","V_mer_bk_Gross"
    ,"hm_saw","R_s","V_saw_ib_Gross","V_saw_ob_Gross","V_saw_bk_Gross"
    ,"V_stump_ob_Gross","V_stump_ib_Gross","V_stump_bk_Gross"
    ,"V_top_ob_Gross","V_top_ib_Gross","V_top_bk_Gross"
  )
}

######################################################################################################
# and a function that returns all of the variable names created in the trees_nsvb_biomass() function
######################################################################################################
get_col_names_trees_nsvb_biomass <- function() {
  c(
    "W_tot_ib","W_tot_ib_red","W_tot_bk","W_branch","W_tot_bk_red","W_branch_red"
    ,"CR_H","Branch_Rem","AGB_pred","AGB_comp_red","AGB_reduce","AGB_pred_red"
    ,"AGB_diff","Wood_harm","Bark_harm","Branch_harm","W_foliage","Foliage_Rem"
    ,"W_foliage_red","WDSG_Adj","BKSG_Adj","W_mer_ib","W_mer_bk","W_mer_ob"
    ,"W_stump_ib","W_stump_bk","W_stump_ob","DRYBIO_TOP","C"
  )
}

######################################################################################################
### focus on the variables that have either
### an equivalent FIADB variable
### or are a primary, new output from the NSVB framework
######################################################################################################
get_col_names_trees_nsvb_curated <- function() {
  c(
    "V_mer_bk_Gross","V_mer_ib_Gross","V_saw_bk_Gross","V_saw_ib_Gross"
    ,"V_stump_bk_Gross","V_stump_ib_Gross","V_top_bk_Gross","V_top_ib_Gross"
    ,"V_tot_bk_Gross","V_tot_ib_Gross","V_mer_bk_Sound","V_mer_ib_Sound"
    ,"V_stump_ib_Sound","V_top_bk_Sound","V_top_ib_Sound","V_tot_bk_Sound"
    ,"V_tot_ib_Sound","AGB_pred","AGB_pred_red","Bark_harm","Branch_harm"
    ,"Wood_harm","W_foliage","W_foliage_red","W_mer_bk"
    ,"W_mer_ob","W_stump_bk","W_stump_ob","C","DRYBIO_TOP"
  )
}
######################################################################################################
# generate a fake spatial tree list for testing
######################################################################################################
get_sample_trees_sf <- function(nrows = 13, add_westfall_cols = F) {
  tl <- dplyr::tibble(
      treeID = c(1:nrows)
      , x = rnorm(n=nrows, mean = 458064, sd = 11)
      , y = rnorm(n=nrows, mean = 4450074, sd = 11)
    ) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 32613)

  if(add_westfall_cols){
    hh <- dplyr::slice_sample(
      westfall_tree_data
      , n = nrows
      , replace = (nrow(westfall_tree_data) < nrows)
    )
    return(
      tl %>% dplyr::bind_cols(hh)
    )
  }
  return(tl)

}
