testthat::test_that("trees_nsvb_biomass() returns a data.frame", {
  ####################
  # tests
  ####################

  ## fails when missing cols
  testthat::expect_error(
    suppressWarnings(suppressMessages({
      trees_nsvb_biomass(
        tree_list = dplyr::select(westfall_tree_data,-DIA)
      )
    }))
  )
  testthat::expect_error(
    suppressWarnings(suppressMessages({
      trees_nsvb_biomass(
        tree_list = dplyr::select(westfall_tree_data,-c(ACTUALHT))
      )
    }))
  )
  testthat::expect_no_error(
    suppressWarnings(suppressMessages({
      # HT will be set based on ACTUALHT
      # CR will be set to NA and still work
      trees_nsvb_biomass(
        tree_list = dplyr::select(westfall_tree_data,-c(HT,CR))
        , default_cr = NA
      )
    }))
  )

  ## can use a df
  ## for data.frames, use `dplyr::rowwise()`
  suppressWarnings(suppressMessages({
    ans <- trees_nsvb_biomass(westfall_tree_data)
  }))
  ## test tree_list
  testthat::expect_s3_class(
    object = ans
    , class = c("data.frame")
  )
  testthat::expect_equal(nrow(ans), 4)
  testthat::expect_contains(
    names(ans)
    , c(
      get_col_names_trees_nsvb_volume_gross()
      , get_col_names_trees_nsvb_volume_sound()
      , get_col_names_trees_nsvb_biomass()
    )
  )
  # this one actually tests get_col_names_trees_nsvb_biomass
  testthat::expect_contains(
    get_col_names_trees_nsvb_biomass()
    , setdiff(names(westfall_tree_data), names(ans))
  )

  # will work even if PROVINCE and DIVISION are missing because we automatically spatial join if spatial
  suppressWarnings(suppressMessages({
    ans2 <-
      get_sample_trees_sf(nrows = 7, add_westfall_cols = T) %>%
      # get rid of columns we'll create
      dplyr::select( -dplyr::any_of(c(
        "hey_xxxxxxxxxx"
        , "DIVISION"
        , "PROVINCE"
      ))) %>%
      trees_nsvb_biomass()
  }))
  ## test tree_list
  testthat::expect_s3_class(
    object = ans2
    , class = c("data.frame")
  )
  testthat::expect_contains(
    names(ans2)
    , get_col_names_trees_nsvb_biomass()
  )

})
