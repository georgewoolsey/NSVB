testthat::test_that("get_fia_ecoprovince() returns good data", {
  ####################
  # tests
  ####################
  # generate a fake spatial tree list
  tl <- get_sample_trees_sf(nrows = 13, add_westfall_cols = F)

  # error when no geom
  testthat::expect_error(
    get_fia_ecoprovince(sf::st_drop_geometry(tl))
  )
  testthat::expect_error(
    cols_set_nsvb_division(sf::st_drop_geometry(tl))
  )
  testthat::expect_error(
    cols_set_nsvb_province(sf::st_drop_geometry(tl))
  )
  # but WORKS when already have the data...
  testthat::expect_s3_class(
    object = sf::st_drop_geometry(tl) |>
      dplyr::mutate(PROVINCE = "M331") |>
      cols_set_nsvb_province()
    , class = c("data.frame")
  )
  testthat::expect_s3_class(
    object = sf::st_drop_geometry(tl) |>
      dplyr::mutate(DIVISION = "M330") |>
      cols_set_nsvb_division()
    , class = c("data.frame")
  )

  # test working
  suppressWarnings(suppressMessages({
    gg <- get_fia_ecoprovince(tl)
    dd <- cols_set_nsvb_division(tl)
    pp <- cols_set_nsvb_province(tl)
  }))

  testthat::expect_s3_class(
    object = gg
    , class = c("data.frame","sf")
  )
  testthat::expect_s3_class(
    object = dd
    , class = c("data.frame","sf")
  )
  testthat::expect_s3_class(
    object = pp
    , class = c("data.frame","sf")
  )

  testthat::expect_contains(
    names(dd)
    , c("fia_ecoprovince","fia_ecodivision","DIVISION")
  )
  testthat::expect_contains(
    names(pp)
    , c("fia_ecoprovince","fia_ecodivision","PROVINCE")
  )

})
