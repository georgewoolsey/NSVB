## code to prepare `data_setup_script` dataset goes here
## Finish writing the data preparation script in data-raw/data_setup_script.R.
## Use `usethis::use_data()` to add prepared data to package.

# run once (and whenever source csvs change) from the package project root.
# required layout: data-raw/data_setup_script.r and data-raw/westfall gtr/WO-GTR-104-Supp1/*.csv.

# !!!!!!!!!!!!! this is a developer script, not package runtime code.

if (!file.exists("DESCRIPTION")) {
  stop("Run from the package root (the folder containing DESCRIPTION).")
}
if (!requireNamespace("readr", quietly = TRUE) ||
    !requireNamespace("usethis", quietly = TRUE) ||
    !requireNamespace("tidyverse", quietly = TRUE) ||
    !requireNamespace("sf", quietly = TRUE)
    ) {
  stop("Install developer tools first: install.packages(c('readr', 'usethis','tidyverse','sf'))")
}
raw_dir <- file.path("data-raw", "westfall gtr/WO-GTR-104-Supp1")
if (!dir.exists(raw_dir)) {
  stop("Create `data-raw/westfall gtr/WO-GTR-104-Supp1` and copy the source CSVs into it.")
}

# load and manipulate the westfall gtr/WO-GTR-104-Supp1/*.csv data
## here, we implement the code in `nsvb.Rmd` by M. Russell
## with only minor modifications by G. Woolsey  to run only the data load parts

## at the end, we use `usethis::use_data(..., overwrite = TRUE)` to create data internal to the new package

# ---
# title: "Code for NSVB equations"
# author: "Matt Russell"
# date: "`r Sys.Date()`"
# output: html_document
# ---

# This code follows Westfall et. al. 2023 [*A National-Scale Tree Volume, Biomass, and Carbon Modeling System for the United States*]:(https://www.fs.usda.gov/research/publications/gtr/gtr_wo104.pdf)


# Species reference table
ref_spp <- readr::read_csv(
  # "REF_SPECIES.csv"
    file.path(raw_dir,"REF_SPECIES.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, JENKINS_SPGRPCD) |>
  dplyr::filter(SPCD <= 999)

# 1. Gross total stem wood volume, inside bark:

vol_ib <- readr::read_csv(
  # "Table S1a_volib_coefs_spcd.csv"
    file.path(raw_dir,"Table S1a_volib_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
vol_ib_jenkins <- readr::read_csv(
  # "Table S1b_volib_coefs_jenkins.csv"
    file.path(raw_dir,"Table S1b_volib_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)

vol_division <- vol_ib |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

vol_division_na <- vol_ib |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_vol_division <- vol_ib |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

vol_ib_division_na <- vol_ib |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_division_na <- dplyr::cross_join(vol_division_na, vol_ib_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_ib <- rbind(spp_vol_division, spp_vol_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

vol_ib_jenkins_spp <- dplyr::inner_join(vol_ib_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_vol_ib |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_vol_ib_jenkins <- dplyr::full_join(vol_ib_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(a1 = NA,
             b1 = NA,
             c1 = NA,
             STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, a1, b, b1, c, c1, coef_level)

spp_vol_ib_all <- rbind(spp_vol_ib, spp_vol_ib_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)


# 2. Gross total stem bark volume

vol_bark <- readr::read_csv(
  # "Table S2a_volbk_coefs_spcd.csv"
    file.path(raw_dir,"Table S2a_volbk_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
vol_bark_jenkins <- readr::read_csv(
  # "Table S2b_volbk_coefs_jenkins.csv"
    file.path(raw_dir,"Table S2b_volbk_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)

vol_division <- vol_bark |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

vol_division_na <- vol_bark |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_vol_division <- vol_bark |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

vol_bark_division_na <- vol_bark |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_division_na <- dplyr::cross_join(vol_division_na, vol_bark_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_bark <- rbind(spp_vol_division, spp_vol_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

vol_bark_jenkins_spp <- dplyr::inner_join(vol_bark_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_vol_bark |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_vol_bark_jenkins <- dplyr::full_join(vol_bark_jenkins_spp, spp_already_have,
                                by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(a1 = NA,
             b1 = NA,
             c1 = NA,
             STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, a1, b, b1, c, c1, coef_level)

spp_vol_bark_all <- rbind(spp_vol_bark, spp_vol_bark_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# 4. Estimate height to merchantable top diameter (4.0-inch)

vol_ob1 <- readr::read_csv(
  # "Table S3a_volob_coefs_spcd.csv"
    file.path(raw_dir,"Table S3a_volob_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL_ob = model)
vol_ob2 <- readr::read_csv(
  # "Table S4a_rcumob_coefs_spcd.csv"
    file.path(raw_dir,"Table S4a_rcumob_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL_rcumob = model)
vol_ob <- dplyr::inner_join(vol_ob1, vol_ob2, by = c("SPCD", "DIVISION", "STDORGCD"))

vol_ob1_jenkins <- readr::read_csv(
  # "Table S3b_volob_coefs_jenkins.csv"
    file.path(raw_dir,"Table S3b_volob_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL_ob = model)
vol_ob2_jenkins <- readr::read_csv(
  # "Table S4b_rcumob_coefs_jenkins.csv"
    file.path(raw_dir,"Table S4b_rcumob_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL_rcumob = model)
vol_ob_jenkins <- dplyr::inner_join(vol_ob1_jenkins, vol_ob2_jenkins,
                             by = c("JENKINS_SPGRPCD"))

vol_division <- vol_ob |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

vol_division_na <- vol_ob |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_vol_division <- vol_ob |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

vol_ob_division_na <- vol_ob |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_division_na <- dplyr::cross_join(vol_division_na, vol_ob_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_ob <- rbind(spp_vol_division, spp_vol_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)


vol_ob_jenkins_spp <- dplyr::inner_join(vol_ob_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_vol_ob |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_vol_ob_jenkins <- dplyr::full_join(vol_ob_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL_ob, a, b, c, MODEL_rcumob,
           alpha, beta, coef_level)

spp_vol_ob_all <- rbind(spp_vol_ob, spp_vol_ob_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# 5. Estimate merchantable wood volume – volume ratios to stump & merchantable top

vol_ratio <- readr::read_csv(
  # "Table S5a_rcumib_coefs_spcd.csv"
    file.path(raw_dir,"Table S5a_rcumib_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
vol_ratio_jenkins <- readr::read_csv(
  # "Table S5b_rcumib_coefs_jenkins.csv"
    file.path(raw_dir,"Table S5b_rcumib_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)

vol_division <- vol_ratio |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

vol_division_na <- vol_ratio |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_vol_division <- vol_ratio |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

vol_ratio_division_na <- vol_ratio |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_division_na <- dplyr::cross_join(vol_division_na, vol_ratio_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_vol_ratio <- rbind(spp_vol_division, spp_vol_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

vol_ratio_jenkins_spp <- dplyr::inner_join(vol_ratio_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_vol_ratio |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_vol_ratio_jenkins <- dplyr::full_join(vol_ratio_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, alpha, beta, coef_level)

spp_vol_ratio_all <- rbind(spp_vol_ratio, spp_vol_ratio_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

wdsg <- readr::read_csv(
  # "REF_SPECIES.csv"
    file.path(raw_dir,"REF_SPECIES.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, SFTWD_HRDWD, WOOD_SPGR_GREENVOL_DRYWT) |>
  dplyr::filter(SPCD <= 999) |>
  dplyr::rename(WDSG = WOOD_SPGR_GREENVOL_DRYWT)

# Enter Wood density proportions and remaining bark and branch proportions
# for standing dead trees (Westfall et al. 2023 Table 1)
dead <- dplyr::tribble(
 ~SFTWD_HRDWD, ~DECAYCD, ~DENS_PROP, ~BARK_PROP, ~BRANCH_PROP,
 "H", 0, 1, 1, 1,
 "H", 1, 0.99, 1, 1,
 "H", 2, 0.80, 0.80, 0.50,
 "H", 3, 0.54, 0.50, 0.10,
 "H", 4, 0.43, 0.20, 0,
 "H", 5, 0.43, 0, 0,
 "S", 0, 1, 1, 1,
 "S", 1, 0.97, 1, 1,
 "S", 2, 1, 0.8, 0.5,
 "S", 3, 0.92, 0.5, 0.1,
 "S", 4, 0.55, 0.20, 0,
 "S", 5, 0.55, 0, 0
 )

# Estimate total stem bark weight

bark_wt <- readr::read_csv(
  # "Table S6a_bark_biomass_coefs_spcd.csv"
    file.path(raw_dir,"Table S6a_bark_biomass_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
bark_wt_jenkins <- readr::read_csv(
  # "Table S6b_bark_biomass_coefs_jenkins.csv"
    file.path(raw_dir,"Table S6b_bark_biomass_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model) |>
  dplyr::mutate(b1 = NA)

bark_division <- bark_wt |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

bark_division_na <- bark_wt |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_bark_division <- bark_wt |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

bark_wt_division_na <- bark_wt |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_bark_division_na <- dplyr::cross_join(bark_division_na, bark_wt_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_bark_wt <- rbind(spp_bark_division, spp_bark_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

bark_wt_jenkins_spp <- dplyr::inner_join(bark_wt_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_bark_wt |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_bark_wt_jenkins <- dplyr::full_join(bark_wt_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, b, b1, c, coef_level)

spp_bark_wt_all <- rbind(spp_bark_wt, spp_bark_wt_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# Estimate branch weight

branch_wt <- readr::read_csv(
  # "Table S7a_branch_biomass_coefs_spcd.csv"
    file.path(raw_dir,"Table S7a_branch_biomass_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
branch_wt_jenkins <- readr::read_csv(
  # "Table S7b_branch_biomass_coefs_jenkins.csv"
    file.path(raw_dir,"Table S7b_branch_biomass_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model) |>
  dplyr::mutate(b1 = NA)

branch_division <- branch_wt |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

branch_division_na <- branch_wt |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_branch_division <- branch_wt |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

branch_wt_division_na <- branch_wt |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_branch_division_na <- dplyr::cross_join(branch_division_na, branch_wt_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_branch_wt <- rbind(spp_branch_division, spp_branch_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

# Species reference table
ref_spp <- readr::read_csv(
  # "REF_SPECIES.csv"
    file.path(raw_dir,"REF_SPECIES.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, JENKINS_SPGRPCD, WOOD_SPGR_GREENVOL_DRYWT) |>
  dplyr::filter(SPCD <= 999) |>
  dplyr::rename(WDSG = WOOD_SPGR_GREENVOL_DRYWT)

branch_wt_jenkins_spp <- dplyr::inner_join(branch_wt_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_branch_wt |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_branch_wt_jenkins <- dplyr::full_join(branch_wt_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, b, b1, c, coef_level)

spp_branch_wt_all <- rbind(spp_branch_wt, spp_branch_wt_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# Crowns

# This is one place where ecological province is used instead of ecological division
# Ecological division is mislabeled in Table S11_mean_crprop.csv.
# It should be ecological province (see email to J. Westfall on 2/23/2024)

cr_prop <- readr::read_csv(
  # "Table S11_mean_crprop.csv"
    file.path(raw_dir,"Table S11_mean_crprop.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(SFTWD_HRDWD = `HWD Y/N`,
         MEAN_CR = `Mean CR`,
         PROVINCE = Division) |>
  dplyr::mutate(SFTWD_HRDWD = ifelse(SFTWD_HRDWD == "Y", "H", "S")) |>
  dplyr::select(-(Nobs))

eco_div_prov <- readr::read_csv(
  # "eco_div_prov.csv"
    file.path(raw_dir,"eco_div_prov.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(DIVISION = eco_division,
         PROVINCE = eco_province)

# Get all distinct divisions
prov_hw <- eco_div_prov |>
  dplyr::distinct(PROVINCE, DIVISION) |>
  dplyr::mutate(SFTWD_HRDWD = "H")

prov_sw <- eco_div_prov |>
  dplyr::distinct(PROVINCE, DIVISION) |>
  dplyr::mutate(SFTWD_HRDWD = "S")

provs <- rbind(prov_sw, prov_hw)

# Add UNDEFINED crown ratio if tree doesn't fall in ecoregion, by HW/SW

cr_prop2 <- dplyr::full_join(provs, cr_prop, by = c("PROVINCE", "SFTWD_HRDWD")) |>
  dplyr::mutate(MEAN_CR = ifelse(is.na(MEAN_CR) & SFTWD_HRDWD == "H", 38.0,
                          ifelse(is.na(MEAN_CR) & SFTWD_HRDWD == "S", 46.8, MEAN_CR))) |>
  dplyr::select(-DIVISION)

# 11. estimate total aboveground biomass

agb <- readr::read_csv(
  # "Table S8a_total_biomass_coefs_spcd.csv"
    file.path(raw_dir,"Table S8a_total_biomass_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
agb_jenkins <- readr::read_csv(
  # "Table S8b_total_biomass_coefs_jenkins.csv"
    file.path(raw_dir,"Table S8b_total_biomass_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)

agb_division <- agb |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

agb_division_na <- agb |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_agb_division <- agb |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

agb_all_division_na <- agb |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_agb_division_na <- dplyr::cross_join(agb_division_na, agb_all_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_agb <- rbind(spp_agb_division, spp_agb_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

# Species reference table
ref_spp <- readr::read_csv(
  # "REF_SPECIES.csv"
    file.path(raw_dir,"REF_SPECIES.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, JENKINS_SPGRPCD, WOOD_SPGR_GREENVOL_DRYWT) |>
  dplyr::filter(SPCD <= 999)|>
  dplyr::rename(WDSG = WOOD_SPGR_GREENVOL_DRYWT)

agb_jenkins_spp <- dplyr::inner_join(agb_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_agb |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_agb_jenkins <- dplyr::full_join(agb_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(a1 = NA,
             b1 = NA,
             c1 = NA,
             STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, a1, b, b1, c, c1, coef_level)

spp_agb_all <- rbind(spp_agb, spp_agb_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# 11. estimate foliage biomass

foliage <- readr::read_csv(
  # "Table S9a_foliage_coefs_spcd.csv"
    file.path(raw_dir,"Table S9a_foliage_coefs_spcd.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = model)
foliage_jenkins <- readr::read_csv(
  # "Table S9b_foliage_coefs_jenkins.csv"
    file.path(raw_dir,"Table S9b_foliage_coefs_jenkins.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::rename(MODEL = equation)

foliage_division <- foliage |>
  dplyr::distinct(DIVISION, SPCD, STDORGCD) |>
  dplyr::filter(!is.na(DIVISION))

foliage_division_na <- foliage |>
  dplyr::distinct(DIVISION) |>
  dplyr::filter(!is.na(DIVISION))

spp_foliage_division <- foliage |>
  dplyr::filter(!is.na(DIVISION)) |>
  dplyr::relocate(DIVISION) |>
  dplyr::mutate(coef_level = "SPCD/DIVISION")

foliage_all_division_na <- foliage |>
  dplyr::filter(is.na(DIVISION)) |>
  dplyr::select(-DIVISION)|>
  dplyr::mutate(coef_level = "SPCD")

spp_foliage_division_na <- dplyr::cross_join(foliage_division_na, foliage_all_division_na)|>
  dplyr::arrange(SPCD)|>
  dplyr::mutate(coef_level = "SPCD")

spp_foliage <- rbind(spp_foliage_division, spp_foliage_division_na) |>
  dplyr::group_by(DIVISION, SPCD) |>
  dplyr::slice_max(coef_level) |>
  dplyr::arrange(SPCD, desc(DIVISION), STDORGCD)

# Species reference table
ref_spp <- readr::read_csv(
  # "REF_SPECIES.csv"
    file.path(raw_dir,"REF_SPECIES.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, JENKINS_SPGRPCD) |>
  dplyr::filter(SPCD <= 999)

foliage_jenkins_spp <- dplyr::inner_join(foliage_jenkins, ref_spp,
                                 by  = dplyr::join_by(JENKINS_SPGRPCD)) |>
  dplyr::arrange(SPCD) |>
  dplyr::mutate(coef_level = "SPGRPCD")

spp_already_have <- spp_foliage |>
  dplyr::group_by(SPCD) |>
  dplyr::distinct(SPCD) |>
  dplyr::mutate(SPCD_have = 1)

spp_foliage_jenkins <- dplyr::full_join(foliage_jenkins_spp, spp_already_have,
                                 by = dplyr::join_by(SPCD)) |>
  dplyr::filter(is.na(SPCD_have)) |>
  dplyr::cross_join(vol_division_na) |>
  tibble::add_column(a1 = NA,
             b1 = NA,
             c1 = NA,
             STDORGCD = NA) |>
  dplyr::select(-c(SPCD_have, JENKINS_SPGRPCD)) |>
  dplyr::relocate(DIVISION, SPCD, STDORGCD, MODEL, a, a1, b, b1, c, c1, coef_level)

spp_foliage_all <- rbind(spp_foliage, spp_foliage_jenkins) |>
  dplyr::arrange(SPCD, DIVISION)

# Carbon fractions
spp_live <- readr::read_csv(
  # "Table S10a_fia_wood_c_frac_live.csv"
    file.path(raw_dir,"Table S10a_fia_wood_c_frac_live.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::select(SPCD, fia.wood.c) |>
  dplyr::rename(CF = fia.wood.c) |>
  dplyr::filter(SPCD <= 999)

spp_dead <- readr::read_csv(
  # "Table S10b_fia_wood_c_frac_dead.csv"
    file.path(raw_dir,"Table S10b_fia_wood_c_frac_dead.csv")
    , progress = F
    , show_col_types = F
  ) |>
  dplyr::mutate(SFTWD_HRDWD = ifelse(`S/H` == "Hardwood", "H", "S")) |>
  dplyr::rename(DECAYCD = `Decay code`) |>
    dplyr::select(-`S/H`) |>
  dplyr::add_row(DECAYCD = c(0,0), `C fraction` = c(100,100), SFTWD_HRDWD = c("S", "H"))

###############################################################################
###############################################################################
## G. Woolsey add: let's also integrate the spatial "Ecodivision" data
#### Westfall et al. ([2024](https://doi.org/10.2737/WO-GTR-104)) used the
#### USFS "EcoMap" ecodivisions from 2007 (Cleland et al. 2007) which have since been updated
#### the 2007 ecodivision spatial data used for NSVB was available on the
#### FSGeodata Clearinghouse: https://data.fs.usda.gov/geodata/edw/datasets.php
#### under the title "Ecological Sections": https://data.fs.usda.gov/geodata/edw/edw_resources/meta/Ecosys_EcomapSections_2007.xml
#### and it may also available on the USFS data discovery tool
#### here: https://data-usfs.hub.arcgis.com/datasets/d158684b88ff4505b6b35f78873e6d04/about
#### or maybe here: https://data-usfs.hub.arcgis.com/datasets/usfs::ecological-sections-feature-layer/about
###############################################################################
###############################################################################

# required layout: data-raw/data_setup_script.r and data-raw/Ecological_Provinces_(Feature_Layer)/Ecological_Provinces_(Feature_Layer).shp.
#### get the shapefile data from the USFS data discovery tool:
#### https://data-usfs.hub.arcgis.com/datasets/d158684b88ff4505b6b35f78873e6d04/about
ed_raw_dir <- file.path("data-raw", "Ecological_Provinces_(Feature_Layer)")
# let's load that data, clean it, and check it
library(magrittr)
fia_ecoprovinces_sf <-
  file.path(ed_raw_dir, "Ecological_Provinces_(Feature_Layer).shp") %>%
  sf::st_read(quiet = T) %>%
  dplyr::rename_with(
    ~ tolower(.x) %>%
      stringr::str_squish() %>%
      make.names() %>%
      stringr::str_replace_all( "\\.{2,}", ".") %>%
      stringr::str_remove( "\\.$") %>%
      stringr::str_replace_all( "\\.", "_")
  ) %>%
  # mapview::mapview(layer.name="h")
  # dplyr::glimpse()
  dplyr::select(
    map_unit_s
    , fia_ecodivision_desc = division_n
    , fia_ecoprovince_desc = map_unit_n
  ) %>%
  # clean this thing up to get division
  dplyr::filter(tolower(map_unit_s)!="water") %>%
  dplyr::mutate(
    fia_ecodivision =
      map_unit_s %>%
      stringr::str_remove_all("\\s+") %>%
      # get just the number block and any letters at the beginning
      stringr::str_extract("^[^0-9]*\\d+") %>%
      # replace the last digit with a 0
      stringr::str_replace("\\d$", "0")
    , fia_ecoprovince =
      map_unit_s %>%
      stringr::str_remove_all("\\s+") %>%
      # get just the number block and any letters at the beginning
      stringr::str_extract("^[^0-9]*\\d+")
  ) %>%
  dplyr::select(-map_unit_s) %>%
  dplyr::filter(!is.na(fia_ecoprovince),!is.na(fia_ecodivision)) %>%
  # dplyr::glimpse()
  # mapview::mapview(zcol = "fia_ecodivision",layer.name="province")
  # sf::st_drop_geometry() %>% dplyr::count(fia_ecodivision,fia_ecoprovince)
  # clean the geometries
  sf::st_make_valid() %>%
  dplyr::filter(sf::st_is_valid(.)) %>%
  dplyr::ungroup()

# ### we actually don't need to include this with the package
# # since fia_ecoprovinces_sf includes both the province and division
# ### fia_ecodivisions_sf
# fia_ecodivisions_sf <-
#   fia_ecoprovinces_sf %>%
#   dplyr::group_by(fia_ecodivision,fia_ecodivision_desc) %>%
#   dplyr::summarise(.groups = "drop") %>%
#   dplyr::ungroup()


# fia_ecoprovinces_sf %>% dplyr::glimpse()
# fia_ecodivisions_sf %>% dplyr::glimpse()
# # map it
#   mapview::mapview(
#     fia_ecoprovinces_sf
#     , zcol = "fia_ecodivision"
#     , layer.name = "ecodivision"
#     # , layer.name = "ecoprovince"
#     # , col.regions = "black"
#     , col.regions = viridis::turbo(n = nrow(fia_ecodivisions_sf)) %>% sample()
#   )

######################################################################################################
### Westfall et al. (2024) example tree data
######################################################################################################
westfall_tree_data <-
  dplyr::tribble(
    ~EXAMPLE, ~DIVISION, ~PROVINCE, ~STDORGCD, ~SPCD, ~DIA, ~HT, ~ACTUALHT, ~CR, ~CULL, ~DECAYCD, ~STATUSCD,
    1, "240",   NA,    NA, 202, 20,  110, 110, NA,  0, 0, 1, # Doug-fir
    2, "M210",  NA,    NA, 316, 11.1, 38,  38, NA,  3, 0, 1, # red maple
    3, "240",  "M242", NA, 631, 11.3, 28,  21, NA, 10, 2, 2, # tan oak (standing dead tree)
    4, "M220",  NA,    NA, 802, 18.1, 65,  59, 30,  2, 0, 1  # white oak
  )

###############################################################################
###############################################################################
# usethis::use_data
# ## # https://r-pkgs.org/data.html#sec-data-sysdata
# if we are going to set up an R package for NSVB, or any other method,
#   that is highly dependent on external data (i.e. csv’s),
#   we should use usethis::use_data(..., internal = T).
#   This usethis::use_data() function makes it easy to save package
#   data in the correct format by making R store the data in
#   your package’s internal data in R/sysdata.rda so
#   they are lazy-loaded on demand.
###############################################################################
###############################################################################

# ?usethis::use_data
usethis::use_data(
  # all the data objects in a single call
    spp_vol_ib_all
    , spp_vol_bark_all
    , spp_vol_ob_all
    , spp_vol_ratio_all
    , wdsg
    , dead
    , spp_bark_wt_all
    , spp_branch_wt_all
    , cr_prop2
    , spp_agb_all
    , spp_foliage_all
    , spp_live
    , spp_dead
    , fia_ecoprovinces_sf
    # , fia_ecodivisions_sf
  # all the data objects in a single call
  , internal = TRUE
  , overwrite = TRUE
  , compress = "xz"
)
# make westfall_tree_data external
usethis::use_data(
  westfall_tree_data
  , internal = FALSE
  , overwrite = TRUE
  , compress = "xz"
)

remove(list = ls())
gc()
message("Wrote R/sysdata.rda containing package internal data")
# safe call in package functions with utils::getFromNamespace("spp_vol_ib_all", "nsvb") -or- nsvb:::spp_vol_ib_all

# spp_vol_ib_all
# spp_vol_bark_all
# spp_vol_ob_all
# spp_vol_ratio_all
# wdsg
# dead
# spp_bark_wt_all
# spp_branch_wt_all
# cr_prop2
# spp_agb_all
# spp_foliage_all
# spp_live
# spp_dead
