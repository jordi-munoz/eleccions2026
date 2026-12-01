# Utilitats generals del projecte ---------------------------------------------

#' Rutes del projecte (relatives a l'arrel, via {here})
paths <- list(
  raw_2023 = here::here("data", "raw", "2023_generals", "resultats_mesa"),
  raw_2026_avanc = here::here(
    "data", "raw", "2026_generals", "avanc_participacio"
  ),
  raw_2026_resultats = here::here(
    "data", "raw", "2026_generals", "resultats_mesa"
  ),
  raw_2024_catalanes = here::here("data", "raw", "2024_catalanes"),
  raw_2023_corts = here::here("data", "raw", "2023_cortsvalencianes"),
  raw_2023_illes = here::here("data", "raw", "2023_illes"),
  raw_euskal_herria = here::here("data", "raw", "Euskal-herria"),
  raw_sociodem = here::here("data", "raw", "sociodem"),
  raw_censo = here::here("data", "raw", "censo_poblacion"),
  mapes = here::here("data", "maps"),
  reference = here::here("data", "reference"),
  processed = here::here("data", "processed")
)

#' Carrega totes les funcions de R/
load_project_functions <- function() {
  fs <- list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE)
  for (f in fs) sys.source(f, envir = globalenv())
  invisible(fs)
}

read_reference <- function(name) {
  readr::read_csv(file.path(paths$reference, name),
    col_types = readr::cols(.default = "c"), progress = FALSE
  )
}

save_processed <- function(x, name, dir = paths$processed) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, paste0(name, ".rds"))
  saveRDS(x, path)
  message("Desat: ", path, " (", nrow(x), " files)")
  invisible(path)
}

read_processed <- function(name, dir = paths$processed) {
  path <- file.path(dir, paste0(name, ".rds"))
  if (!file.exists(path)) {
    stop("No existeix ", path, ". Executa abans scripts/00_executa_tot.R",
      call. = FALSE
    )
  }
  readRDS(path)
}
