testthat::test_that("westfall_tree_data works", {
  testthat::expect_equal(nrow(westfall_tree_data), 4)
  testthat::expect_equal(ncol(westfall_tree_data), 12)
  testthat::expect_setequal(
    names(westfall_tree_data)
    , c(
      "EXAMPLE","DIVISION","PROVINCE","STDORGCD"
      , "SPCD","DIA","HT","ACTUALHT","CR"
      , "CULL","DECAYCD","STATUSCD"
    )
  )
})
