# Lector de l'Atles de Distribució de Renda de les Llars (INE, ADRH) ----------
#
# Taules descarregades de l'INE en CSV separat per ";" (p. ex. 30824 = renda,
# 30832 = indicadors demogràfics). Format llarg amb columnes:
#   Municipios; Distritos; Secciones; <Indicadors ...>; Periodo; Total
# - "Secciones" comença amb el codi de 10 dígits (buit a les files de
#   municipi o districte).
# - "Total" té format espanyol: "." de milers i "," decimal; buit si l'INE
#   no publica el valor (secret estadístic).

#' Converteix nombres en format espanyol ("17.698", "40,8") a numèric
parse_num_es <- function(x) {
  x <- stringr::str_trim(x)
  x[x %in% c("", "..", ".", "-")] <- NA_character_
  as.numeric(gsub(",", ".", gsub(".", "", x, fixed = TRUE), fixed = TRUE))
}

#' Llegeix una taula ADRH de l'INE i en retorna els valors per secció
#'
#' @param path Fitxer CSV de l'INE.
#' @param periode Any a extreure (caràcter o numèric).
#' @param indicadors Taula de correspondència (indicador_ine, variable). Els
#'   indicadors que no hi apareguin es descarten amb un avís.
#' @return Taula llarga: codi_seccio, variable, valor, periode.
read_ine_adrh <- function(path, periode, indicadors) {
  d <- data.table::fread(path,
    sep = ";", encoding = "UTF-8",
    colClasses = "character", showProgress = FALSE
  )
  noms <- names(d)
  if (!all(c("Secciones", "Periodo", "Total") %in% noms) || length(noms) != 6) {
    stop("Format inesperat a ", basename(path), ": ",
      paste(noms, collapse = " | "),
      call. = FALSE
    )
  }
  data.table::setnames(d, noms[4], "indicador_ine")
  d <- d[d$Secciones != "" & d$Periodo == as.character(periode), ]
  if (nrow(d) == 0) {
    stop("No hi ha dades de secció per al període ", periode,
      " a ", basename(path),
      call. = FALSE
    )
  }

  desconeguts <- setdiff(unique(d$indicador_ine), indicadors$indicador_ine)
  if (length(desconeguts) > 0) {
    warning(
      "Indicadors sense correspondència a indicadors_ine.csv ",
      "(es descarten): ",
      paste(desconeguts, collapse = "; "),
      call. = FALSE
    )
  }

  tibble::as_tibble(d) |>
    dplyr::inner_join(dplyr::select(indicadors, indicador_ine, variable),
      by = "indicador_ine"
    ) |>
    dplyr::transmute(
      codi_seccio = stringr::str_extract(Secciones, "^\\d{10}"),
      variable,
      valor = parse_num_es(Total),
      periode = as.integer(Periodo)
    )
}

#' Llegeix tots els CSV ADRH d'una carpeta i els posa en format ample
#'
#' Afegeix pct_estrangera = 100 - pct_espanyola si hi és.
read_sociodem_dir <- function(dir, periode, indicadors) {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(files) == 0) stop("No hi ha fitxers CSV a ", dir, call. = FALSE)
  llarg <- purrr::map(files, read_ine_adrh,
    periode = periode,
    indicadors = indicadors
  ) |>
    purrr::list_rbind()

  dup <- llarg |>
    dplyr::count(codi_seccio, variable) |>
    dplyr::filter(n > 1)
  if (nrow(dup) > 0) {
    stop("Valors duplicats per secció i indicador", call. = FALSE)
  }

  ample <- llarg |>
    tidyr::pivot_wider(
      id_cols = codi_seccio, names_from = variable,
      values_from = valor
    )
  if ("pct_espanyola" %in% names(ample)) {
    ample <- dplyr::mutate(ample, pct_estrangera = 100 - pct_espanyola)
  }
  ample
}
