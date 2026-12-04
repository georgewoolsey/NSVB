testthat::test_that("nsvb_data_desc works", {
  testthat::expect_setequal(
    names(nsvb_data_desc)
    , c(
      "name","description","fia_db_abbr"
      ,"units","units_lab","is_primary_or_fia"
    )
  )
})
