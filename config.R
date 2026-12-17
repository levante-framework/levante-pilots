# settings of the tasks paper's calibration (N1 on D1), sourced by every
# notebook and script

# raw datasets of the four pilots, at their versions as of 2026-11-10 (D1)
dataset_spec <- list(
  list(name = "pilot_uniandes_co_bogota_raw:3j4z", version = "v21_0"),
  list(name = "pilot_uniandes_co_rural_raw:66d2",  version = "v20_1"),
  list(name = "pilot_mpieva_de_main_raw:6c0n",     version = "v19_0"),
  list(name = "pilot_western_ca_main_raw:97mt",    version = "v19_5"))

# item exclusions: the released exclusions table at this version, plus the
# ones in exclusions_local.csv that it doesn't include yet
exclusions_version <- "v4_3"
local_exclusions <- "exclusions_local.csv"

# priors on item parameters in every fit (mirt PRIOR terms: type, mean, SD)
irt_priors <- list(d = c("norm", 0, 3), a1 = c("norm", 1, 0.3))

# package versions the pipeline must run with (GitHub commits)
expected_packages <- c(
  levantemodels = "e8e65619b4b9f0c79b5e2402c3a5a1f5662c0f04",
  mirt = "b8d16ef137a9b61b2ef16133719b93cef8578715"
)

# stop if installed packages differ from expected_packages
check_packages <- \() {
  installed <- purrr::map_chr(names(expected_packages),
                              \(p) packageDescription(p)$RemoteSha %||% NA)
  bad <- names(expected_packages)[is.na(installed) | installed != expected_packages]
  if (length(bad)) stop("Unexpected version of: ", paste(bad, collapse = ", "))
}

# path within the output directory (creating its parent)
output_path <- \(...) {
  path <- here::here("outputs", ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

# add fields to outputs/manifest.yml
update_manifest <- \(...) {
  path <- output_path("manifest.yml")
  manifest <- if (file.exists(path)) yaml::read_yaml(path) else list()
  yaml::write_yaml(modifyList(manifest, list(...)), path)
}

# value of expr, saved under cache/ on first use so that later runs need no
# network (delete the file to refetch)
cached <- \(name, expr) {
  path <- here::here("cache", paste0(name, ".rds"))
  if (file.exists(path)) return(readr::read_rds(path))
  dir.create(dirname(path), showWarnings = FALSE)
  readr::write_rds(expr, path)
  readr::read_rds(path)
}
