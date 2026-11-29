# Lectors dels fitxers oficials del Ministeri de l'Interior (MIR) -------------
#
# Format descrit a data/raw/2023_generals/MIR_format_fitxers_FICHEROS.doc.
# Els fitxers es diuen TTEEAAMM.DAT, on TT és el tipus de fitxer
# (03 candidatures, 05 municipis, 09 meses, 10 vots per mesa), EE el tipus
# d'elecció (02 = Congrés) i AAMM l'any i el mes. Són d'amplada fixa i
# codificats en latin1.

#' Troba el fitxer d'un tipus concret dins d'una carpeta de resultats MIR
#'
#' @param dir Carpeta amb els fitxers .DAT.
#' @param tipus Codi de dos dígits del tipus de fitxer ("03", "05", "09", "10").
#' @return Ruta al fitxer.
mir_file <- function(dir, tipus) {
  stopifnot(is.character(tipus), nchar(tipus) == 2)
  f <- list.files(dir,
    pattern = paste0("^", tipus, "\\d{6}\\.DAT$"),
    full.names = TRUE, ignore.case = TRUE
  )
  if (length(f) != 1) {
    stop("S'esperava 1 fitxer de tipus ", tipus, " a ", dir,
      " i se n'han trobat ", length(f),
      call. = FALSE
    )
  }
  f
}

# Columnes comunes de localització d'una mesa (posicions 1-23)
mir_mesa_cols <- function() {
  list(
    start = c(1, 3, 7, 9, 10, 12, 14, 17, 19, 23),
    end = c(2, 6, 8, 9, 11, 13, 16, 18, 22, 23),
    names = c(
      "tipus_eleccio", "any", "mes", "volta", "codi_ca", "codi_prov",
      "codi_mun", "districte", "seccio", "mesa"
    )
  )
}

read_mir_fwf <- function(path, start, end, names, types) {
  readr::read_fwf(
    path,
    col_positions = readr::fwf_positions(start, end, names),
    col_types = types,
    locale = readr::locale(encoding = "latin1"),
    progress = FALSE
  )
}

#' Afegeix el codi de secció censal de 10 dígits (prov+mun+districte+secció)
add_codi_seccio <- function(df) {
  df |>
    dplyr::mutate(
      seccio = stringr::str_pad(stringr::str_trim(seccio), 3, pad = "0"),
      codi_seccio = paste0(codi_prov, codi_mun, districte, seccio)
    )
}

#' Llegeix el fitxer 09 (dades de mesa)
#'
#' Inclou cens, votants als dos avanços de participació, blancs, nuls i vots
#' a candidatures. Exclou les meses CERA (municipi 999).
read_mir_mesas <- function(path) {
  loc <- mir_mesa_cols()
  start <- c(loc$start, 24, 31, 38, 45, 52, 59, 66, 73, 80, 101)
  end <- c(loc$end, 30, 37, 44, 51, 58, 65, 72, 79, 86, 101)
  nms <- c(
    loc$names, "cens_ine", "cens_escrutini", "cens_cere",
    "votants_cere", "votants_avanc1", "votants_avanc2", "vots_blanc",
    "vots_nuls", "vots_candidatures", "dades_oficials"
  )
  types <- paste0(strrep("c", 10), strrep("d", 9), "c")

  read_mir_fwf(path, start, end, nms, types) |>
    dplyr::filter(codi_mun != "999") |>
    add_codi_seccio() |>
    dplyr::mutate(
      votants = vots_blanc + vots_nuls + vots_candidatures,
      vots_valids = vots_blanc + vots_candidatures
    )
}

#' Llegeix el fitxer 10 (vots de cada candidatura a cada mesa)
read_mir_vots_mesa <- function(path) {
  loc <- mir_mesa_cols()
  read_mir_fwf(
    path,
    start = c(loc$start, 24, 30),
    end   = c(loc$end, 29, 36),
    names = c(loc$names, "codi_candidatura", "vots"),
    types = paste0(strrep("c", 11), "d")
  ) |>
    dplyr::filter(codi_mun != "999") |>
    add_codi_seccio()
}

#' Llegeix el fitxer 03 (candidatures)
read_mir_candidatures <- function(path) {
  read_mir_fwf(
    path,
    start = c(9, 15, 65, 215, 221, 227),
    end = c(14, 64, 214, 220, 226, 232),
    names = c(
      "codi_candidatura", "sigles", "nom", "codi_acum_provincial",
      "codi_acum_autonomic", "codi_acum_nacional"
    ),
    types = "cccccc"
  )
}

#' Llegeix el fitxer 05 (municipis) i en retorna els noms
read_mir_municipis <- function(path) {
  read_mir_fwf(
    path,
    start = c(12, 14, 17, 19),
    end   = c(13, 16, 18, 118),
    names = c("codi_prov", "codi_mun", "districte", "municipi"),
    types = "cccc"
  ) |>
    dplyr::filter(districte == "99") |>
    dplyr::select(codi_prov, codi_mun, municipi)
}
