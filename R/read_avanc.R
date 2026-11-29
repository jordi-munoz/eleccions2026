# Lector dels fitxers d'avanç de participació per mesa (2026) ----------------
#
# Fitxers mesas_PP.txt (PP = província), separats per ";".
# Format descrit a data/raw/2026_generals/avanc_participacio_2026_format.jpg:
#   camp 1      data i hora del fitxer (AAMMDDHHMM)
#   camps 2-3   comunitat i província
#   camps 5-8   municipi, districte, secció i mesa
#   camp 9      codi complet de la mesa
#   camp 15     cens de la mesa
#   camp 18/20  ha informat a les 14h / participació 14h (centèsimes de %)
#   camp 21/23  ha informat a les 18h / participació 18h (centèsimes de %)

#' Llegeix un fitxer d'avanç de participació per mesa
read_avanc_mesas <- function(path) {
  raw <- readr::read_delim(
    path,
    delim = ";", col_names = FALSE, col_types = readr::cols(.default = "c"),
    trim_ws = TRUE, progress = FALSE
  )
  if (ncol(raw) < 23) {
    stop("El fitxer ", basename(path), " té ", ncol(raw),
      " camps; se n'esperaven com a mínim 23.",
      call. = FALSE
    )
  }
  raw |>
    dplyr::filter(!is.na(X9)) |>
    dplyr::transmute(
      data_fitxer = as.POSIXct(X1, format = "%y%m%d%H%M", tz = "Europe/Madrid"),
      codi_ca = X2,
      codi_prov = X3,
      codi_mun = X5,
      districte = X6,
      seccio = X7,
      mesa = X8,
      codi_mesa = X9,
      cens = as.numeric(X15),
      informa_14h = as.integer(X18) == 1L,
      part_14h = as.numeric(X20) / 100,
      informa_18h = as.integer(X21) == 1L,
      part_18h = as.numeric(X23) / 100
    ) |>
    add_codi_seccio()
}

#' Llegeix tots els fitxers mesas_*.txt d'una carpeta
read_avanc_dir <- function(dir) {
  files <- list.files(dir, pattern = "^mesas_\\d{2}\\.txt$", full.names = TRUE)
  if (length(files) == 0) {
    stop("No hi ha fitxers mesas_*.txt a ", dir, call. = FALSE)
  }
  out <- purrr::map(files, read_avanc_mesas) |> purrr::list_rbind()

  # Comprovació: la província del nom del fitxer coincideix amb el contingut
  prov_fitxer <- stringr::str_extract(basename(files), "\\d{2}")
  prov_dades <- unique(out$codi_prov)
  if (!setequal(prov_fitxer, prov_dades)) {
    warning("Les províncies dels noms de fitxer no coincideixen amb les dades.",
      call. = FALSE
    )
  }
  out
}
