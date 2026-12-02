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
### function to set DIVISION depending on what's in the data
######################################################################################################
cols_set_nsvb_division <- function(df, my_fia_ecoprovinces_sf=NULL) {
  # DIVISION check
  if(any(stringr::str_equal(names(df), "DIVISION"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(DIVISION),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "division"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(division),"\\s+") )
  }else if(any(stringr::str_equal(names(df), "fia_ecodivision"))){
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(fia_ecodivision),"\\s+") )
  }else if(
    inherits(df,"sf") &&
    inherits(my_fia_ecoprovinces_sf,"sf")
    # all(c("tree_x","tree_y") %in% names(df))
  ) {
    df <- df %>% get_fia_ecoprovince(fia_ecoprovinces_sf = my_fia_ecoprovinces_sf)
    df <- df %>% dplyr::mutate( DIVISION = stringr::str_remove_all(as.character(fia_ecodivision),"\\s+") )
  }else{
    stop(paste0(
      "the data does not contain the columns `DIVISION` or `fia_ecodivision`"
      , "\n .... at least one of these columns must be present and have data"
    ))
  }
  check_df_cols_all_missing(df = df, col_names = "DIVISION", all_numeric = F)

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
