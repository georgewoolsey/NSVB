testthat::test_that("get_nsvb() returns a numeric value", {
  ####################
  # tests
  ####################
  r <- get_nsvb(
      MODEL = 2
      , SPCD = 202
      , DIA = 20
      , HT = 110
      , a = 0.00193
      , a1 = NA
      , b = 2.16
      , b1 = 1.69
      , c = 0.985
      , c1 = NA
      , WDSG = NA
    )
  testthat::expect_type(r, "double") # or "integer"
  testthat::expect_length(r, 1)

  ## fails when multiple
  testthat::expect_error(
    get_nsvb(
      MODEL = c(2,1,1,1)
      , SPCD = c(202,316,631,802)
      , DIA = c(20.0,11.1,11.3,18.1)
      , HT = c(110,38,28,65)
      , a = c(0.001929100,0.001983919,0.002340041,0.002062932)
      , a1 = rep(NA,times=4)
      , b = c(2.162413,1.810559,1.894587,1.852528)
      , b1 = c(1.6904,NA,NA,NA)
      , c = c(0.985444,1.129418,1.035094,1.093126)
      , c1 = rep(NA,times=4)
      , WDSG = rep(NA,times=4)
    )
  )

  ## can use a df
  ## for data.frames, use `dplyr::rowwise()`
  suppressWarnings(suppressMessages({
    ans <- westfall_tree_data |>
    # adds model coefficients for gross inside bark volume using internal data
    dplyr::left_join(
      utils::getFromNamespace("spp_vol_ib_all", "nsvb")
      , by = c("DIVISION", "STDORGCD", "SPCD")
    ) |>
    # use `dplyr::rowwise()` with `dplyr::mutate()`
    dplyr::rowwise() |>
    dplyr::mutate(
      V_tot_ib_Gross = get_nsvb(
        MODEL = MODEL
        , SPCD = SPCD
        , DIA = DIA
        , HT = HT
        , a = a, a1 = a1, b = b
        , b1 = b1, c = c, c1 = c1
        , WDSG = NA
      )
    )
  }))
  ## test tree_list
  testthat::expect_s3_class(
    object = ans
    , class = c("data.frame")
  )
  testthat::expect_equal(nrow(ans), 4)

})
