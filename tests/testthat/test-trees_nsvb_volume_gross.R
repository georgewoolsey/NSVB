testthat::test_that("trees_nsvb_volume_gross() returns a data.frame", {
  ####################
  # tests
  ####################

  ## fails when missing cols
  testthat::expect_error(
    trees_nsvb_volume_gross(
      tree_list = dplyr::select(westfall_tree_data,-DIA)
    )
  )
  testthat::expect_error(
    trees_nsvb_volume_gross(
      tree_list = dplyr::select(westfall_tree_data,-ACTUALHT)
    )
  )
  testthat::expect_no_error(
    suppressWarnings(suppressMessages({
      # HT will be set based on ACTUALHT
      trees_nsvb_volume_gross(
        tree_list = dplyr::select(westfall_tree_data,-HT)
      )
    }))
  )

  ## can use a df
  ## for data.frames, use `dplyr::rowwise()`
  suppressWarnings(suppressMessages({
    ans <- trees_nsvb_volume_gross(westfall_tree_data)
  }))
  ## test tree_list
  testthat::expect_s3_class(
    object = ans
    , class = c("data.frame")
  )
  testthat::expect_equal(nrow(ans), 4)
  testthat::expect_contains(
    names(ans)
    , get_col_names_trees_nsvb_volume_gross()
  )
  # this one actually tests get_col_names_trees_nsvb_volume_gross
  testthat::expect_contains(
    get_col_names_trees_nsvb_volume_gross()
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
      trees_nsvb_volume_gross()
  }))
  ## test tree_list
  testthat::expect_s3_class(
    object = ans2
    , class = c("data.frame")
  )
  testthat::expect_contains(
    names(ans2)
    , get_col_names_trees_nsvb_volume_gross()
  )

})
