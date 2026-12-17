# calibration stage definitions (see CALIBRATION_PLAN.md)
# notebooks pick the stage from the CALIB_STAGE environment variable, e.g.
#   CALIB_STAGE=stage1a quarto render

# raw datasets of the four pilots, at the versions of the previous calibration
pilots_prev <- list(
  list(name = "pilot_uniandes_co_bogota_raw:3j4z", version = "v15_0"),
  list(name = "pilot_uniandes_co_rural_raw:66d2",  version = "v14_1"),
  list(name = "pilot_mpieva_de_main_raw:6c0n",     version = "v14_1"),
  list(name = "pilot_western_ca_main_raw:97mt",    version = "v15_28"))

# raw datasets of the four pilots, at their versions as of 2026-11-10
pilots_current <- list(
  list(name = "pilot_uniandes_co_bogota_raw:3j4z", version = "v21_0"),
  list(name = "pilot_uniandes_co_rural_raw:66d2",  version = "v20_1"),
  list(name = "pilot_mpieva_de_main_raw:6c0n",     version = "v19_0"),
  list(name = "pilot_western_ca_main_raw:97mt",    version = "v19_5"))

# raw datasets added in stage 2a: rfp1, rfp2, partner_mpib, and Cape Coast
# (Cape Coast stays only if it passes the data check), versions as of 2026-11-11
sites_2a <- list(
  list(name = "partner_mpib_de_main_raw:7n7w",   version = "v9_4"),
  list(name = "pilot_capecoast_gh_main_raw:cnr4", version = "v5_4"),
  list(name = "rfp1_calgary_ca_main_raw:5xar",   version = "v5_0"),
  list(name = "rfp1_calgary_intl_ys_raw:4ar7",   version = "v5_0"),
  list(name = "rfp1_donders_intl_ys_raw:fde8",   version = "v5_0"),
  list(name = "rfp1_donders_nl_ride_raw:bept",   version = "v5_2"),
  list(name = "rfp1_donders_nl_salto_raw:7pmk",  version = "v5_0"),
  list(name = "rfp1_mpib_de_main_raw:0yye",      version = "v7_3"),
  list(name = "rfp1_mpib_intl_ys_raw:3r52",      version = "v9_0"),
  list(name = "rfp1_sheffield_gb_main_raw:5tmz", version = "v6_6"),
  list(name = "rfp1_sheffield_intl_ys_raw:1cny", version = "v5_0"),
  list(name = "rfp1_utdt_ar_main_raw:3vkz",      version = "v7_1"),
  list(name = "rfp1_utdt_intl_ys_raw:8cjy",      version = "v7_2"),
  list(name = "rfp1_uzh_ch_main_raw:9y3y",       version = "v5_0"),
  list(name = "rfp1_uzh_intl_ys_raw:7yfk",       version = "v5_0"),
  list(name = "rfp2_grade_pe_main_raw:f5ph",     version = "v2_1"),
  list(name = "rfp2_monash_co_main_raw:7s4c",    version = "v3_0"))

# raw datasets added in stage 2b: younger children
young_2b <- list(
  list(name = "pilot_bostonchildrens_us_main_raw:7e6c", version = "v8_4"),
  list(name = "partner_sparklab_us_downex_raw:4n9e",    version = "v12_0"),
  list(name = "pilot_langcog_us_downex_raw:a6kb",       version = "v14_0"),
  list(name = "pilot_leuphana_de_main_raw:1j0w",        version = "v4_3"))

# D3 refreshed: every D3 dataset at its version as of 2026-12-15, plus the
# datasets created since (Tübingen), to estimate
# parameters for items A2 lacks (downex and young children's items) for the CAT
d3_1215 <- list(
  list(name = "pilot_uniandes_co_bogota_raw:3j4z",      version = "v21_7"),
  list(name = "pilot_uniandes_co_rural_raw:66d2",       version = "v20_1"),
  list(name = "pilot_mpieva_de_main_raw:6c0n",          version = "v19_1"),
  list(name = "pilot_western_ca_main_raw:97mt",         version = "v19_17"),
  list(name = "partner_mpib_de_main_raw:7n7w",          version = "v9_30"),
  list(name = "pilot_capecoast_gh_main_raw:cnr4",       version = "v5_7"),
  list(name = "rfp1_calgary_ca_main_raw:5xar",          version = "v5_0"),
  list(name = "rfp1_calgary_intl_ys_raw:4ar7",          version = "v5_0"),
  list(name = "rfp1_donders_intl_ys_raw:fde8",          version = "v5_0"),
  list(name = "rfp1_donders_nl_ride_raw:bept",          version = "v5_10"),
  list(name = "rfp1_donders_nl_salto_raw:7pmk",         version = "v5_0"),
  list(name = "rfp1_mpib_de_main_raw:0yye",             version = "v7_26"),
  list(name = "rfp1_mpib_intl_ys_raw:3r52",             version = "v9_0"),
  list(name = "rfp1_sheffield_gb_main_raw:5tmz",        version = "v6_40"),
  list(name = "rfp1_sheffield_intl_ys_raw:1cny",        version = "v5_0"),
  list(name = "rfp1_utdt_ar_main_raw:3vkz",             version = "v7_4"),
  list(name = "rfp1_utdt_intl_ys_raw:8cjy",             version = "v7_7"),
  list(name = "rfp1_uzh_ch_main_raw:9y3y",              version = "v5_0"),
  list(name = "rfp1_uzh_intl_ys_raw:7yfk",              version = "v5_0"),
  list(name = "rfp2_grade_pe_main_raw:f5ph",            version = "v2_2"),
  list(name = "rfp2_monash_co_main_raw:7s4c",           version = "v3_0"),
  list(name = "pilot_bostonchildrens_us_main_raw:7e6c", version = "v8_28"),
  list(name = "partner_sparklab_us_downex_raw:4n9e",    version = "v12_0"),
  list(name = "pilot_langcog_us_downex_raw:a6kb",       version = "v14_0"),
  list(name = "pilot_leuphana_de_main_raw:1j0w",        version = "v4_12"),
  # new since D3 was defined
  list(name = "beta_tubingen_de_main_raw:015h",         version = "v1_3"))

# levantemodels with add_items_*() (#50) and matrix_downex_item15's recoded
# answer, for the stages that need them. The other stages stay on e8e6561, the
# renv library's version, so this build is installed outside renv (gitignored)
# and put first on the library path when running those stages:
#   remotes::install_github("levante-framework/levantemodels@055afdb",
#                           lib = "calibration/lib/levantemodels-055afdb", dependencies = FALSE)
#   R_LIBS="calibration/lib/levantemodels-055afdb:<renv library>" CALIB_STAGE=...
levantemodels_055afdb <- "055afdb3462ffdbd5bc90f4c5cf5b879af2adeb6"

# item exclusions not yet in the upstream exclusions table, applied in every
# refit stage on top of exclusions_version
local_exclusions <- "calibration/exclusions_local.csv"

stages <- list(
  # v2_4 models on the stage-1b trials, built by calibration/build_stage0.R
  # (only the extraction notebooks run on it)
  stage0 = list(dataset_spec = pilots_current, exclusions_version = "v4_3"),
  stage1a = list(dataset_spec = pilots_prev, exclusions_version = "v4_3",
                 local_exclusions = local_exclusions),
  stage1b = list(dataset_spec = pilots_current, exclusions_version = "v4_3",
                 local_exclusions = local_exclusions),
  stage2a = list(dataset_spec = c(pilots_current, sites_2a), exclusions_version = "v4_3",
                 local_exclusions = local_exclusions),
  stage2b = list(dataset_spec = c(pilots_current, sites_2a, young_2b), exclusions_version = "v4_3",
                 local_exclusions = local_exclusions),
  # D3 at its 2026-12-15 versions (fetched and prepped; see CALIBRATION_PLAN.md,
  # "Item parameters for the CAT")
  # Prepped on levantemodels 055afdb (levantemodels_055afdb), whose processing
  # differs from e8e6561's only in recoding matrix_downex_item15's answer
  stage2b_1215 = list(dataset_spec = d3_1215, exclusions_version = "v4_3",
                      local_exclusions = local_exclusions,
                      packages = c(levantemodels = levantemodels_055afdb)),
  # N1L: N1's selected models carried onto R0's scale with linking.R's
  # constants (no refit), built by calibration/link_scale.R. Retired 2026-12-03
  stage1b_linked = list(base_stage = "stage1b", link_to = "stage0"),
  # A2: N1's selected scalar models with stage 2a's datasets added as groups
  # (no refit; rebuilt on N1 2026-12-15 after N1L was retired), built by
  # calibration/add_groups.R from base_stage's models and
  # data_stage's scoring-ready trials (add_groups_multigroup(), levantemodels
  # #42). Datasets matching exclude_groups stay on the pooled prior: the
  # younger-sibling datasets, until a stage for younger children (decided
  # 2026-11-24)
  stage2a_added = list(base_stage = "stage1b", data_stage = "stage2a", min_runs = 100,
                       exclude_groups = "_intl_ys$"),
  # A3: A2 with parameters for the items it lacks (downex and young children's
  # items, for the CAT), estimated from D3r with every A2 item and group
  # parameter fixed (no refit), built by calibration/add_items.R
  # (add_items_multigroup() and add_items_pooled(), levantemodels #50), with
  # the calibration's priors (irt_priors). Every new item that has more than
  # one response value is estimated
  stage2b_items = list(base_stage = "stage2a_added", data_stage = "stage2b_1215",
                       min_runs = 100,
                       # data_stage's prep, on 055afdb, counts as base_stage's
                       # pipeline (e8e6561): it differs only for an item A2 lacks
                       same_pipeline = levantemodels_055afdb,
                       packages = c(levantemodels = levantemodels_055afdb))
)

# priors on item parameters in every fit (mirt PRIOR terms: type, mean, SD)
irt_priors <- list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3))

# package versions every stage must run with (a stage's `packages` overrides them)
expected_packages <- c(
  levantemodels = "e8e65619b4b9f0c79b5e2402c3a5a1f5662c0f04",
  mirt = "b8d16ef137a9b61b2ef16133719b93cef8578715"
)

# name of the current stage (errors if CALIB_STAGE is unset or unknown)
calib_stage <- \() {
  stage <- Sys.getenv("CALIB_STAGE")
  if (!stage %in% names(stages)) {
    stop("Set CALIB_STAGE to one of: ", paste(names(stages), collapse = ", "))
  }
  stage
}

# settings of the current stage
stage_settings <- \() stages[[calib_stage()]]

# path within the current stage's output directory (creating its parent)
stage_path <- \(...) {
  path <- here::here("calibration", calib_stage(), ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

# stop if installed packages differ from expected_packages
check_packages <- \() {
  expected <- unlist(modifyList(as.list(expected_packages), as.list(stage_settings()$packages)))
  installed <- purrr::map_chr(names(expected),
                              \(p) packageDescription(p)$RemoteSha %||% NA)
  bad <- names(expected)[is.na(installed) | installed != expected]
  if (length(bad)) stop("Unexpected version of: ", paste(bad, collapse = ", "))
}

# add fields to the current stage's manifest.yml
update_manifest <- \(...) {
  path <- stage_path("manifest.yml")
  manifest <- if (file.exists(path)) yaml::read_yaml(path) else list()
  yaml::write_yaml(modifyList(manifest, list(...)), path)
}

# value of expr, saved under calibration/cache/ on first use so that later runs
# need no network (delete the file to refetch)
cached <- \(name, expr) {
  path <- here::here("calibration", "cache", paste0(name, ".rds"))
  if (file.exists(path)) return(readr::read_rds(path))
  dir.create(dirname(path), showWarnings = FALSE)
  readr::write_rds(expr, path)
  readr::read_rds(path)
}
