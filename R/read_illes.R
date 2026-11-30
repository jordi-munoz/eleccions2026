# Lectors dels cubs de l'IBESTAT: eleccions al Parlament de les Illes Balears --
#
# Fitxers CSV descarregats de l'IBESTAT (format "cub", llarg), amb una fila per
# territori i mesura (i candidatura, al cub de candidatures):
#   · 000199A_000012: participació (ELECTORES, VOTANTES, VOTOS_VALIDOS,
#     VOTOS_NULOS, VOTOS_VALIDOS_BLANCO, VOTOS_VALIDOS_CANDIDATURA, taxes...)
#   · 000199A_000081: vots vàlids de cada candidatura
#     (VOTOS_VALIDOS_CANDIDATURA)
# El camp TERRITORIO_CODE identifica l'àmbit: ES53 (Illes Balears), ES532 i
# ES533 (Mallorca i Menorca), ES531_072 i ES531_071 (Eivissa i Formentera),
# 07001 (municipi), 20230528_07001_D01 (districte), 20230528_07001_D01_S001
# (secció), ..._MA (mesa) i ..._RA (vot de l'exterior, CERA, per illa).

# Codis de territori de les illes al cub de l'IBESTAT
ILLES_IBESTAT <- c(
  mallorca = "ES532", menorca = "ES533",
  eivissa = "ES531_072", formentera = "ES531_071"
)
PATRO_SECCIO_IBESTAT <- "^\\d{8}_(\\d{2})(\\d{3})_D(\\d{2})_S(\\d{3})$"

#' Llegeix un cub de l'IBESTAT en CSV
#'
#' @return Taula territori, nom_territori, mesura, valor (numèric; NA si no
#'   disponible) i, si n'hi ha, candidatura (nom en català).
read_ibestat_cub <- function(path) {
  d <- data.table::fread(path,
    encoding = "UTF-8", colClasses = "character", showProgress = FALSE
  )
  falten <- setdiff(c("TERRITORIO_CODE", "MEDIDAS_CODE", "OBS_VALUE"), names(d))
  if (length(falten) > 0) {
    stop("Format inesperat a ", basename(path), ": falten ",
      paste(falten, collapse = ", "),
      call. = FALSE
    )
  }
  out <- tibble::tibble(
    territori = d$TERRITORIO_CODE,
    nom_territori = d[["TERRITORIO#ca"]],
    mesura = d$MEDIDAS_CODE,
    valor = suppressWarnings(as.numeric(d$OBS_VALUE))
  )
  if ("CANDIDATURA#ca" %in% names(d)) out$candidatura <- d[["CANDIDATURA#ca"]]
  out
}

#' Codi de secció de 10 dígits a partir del codi de territori de l'IBESTAT
#'
#' @return Codi (província, municipi, districte, secció) o NA si el territori
#'   no és una secció.
codi_seccio_ibestat <- function(territori) {
  m <- regmatches(territori, regexec(PATRO_SECCIO_IBESTAT, territori))
  vapply(m, \(x) {
    if (length(x) == 5) paste0(x[2], x[3], x[4], x[5]) else NA_character_
  }, "")
}

#' Sigles d'una candidatura: el darrer parèntesi del nom
#'
#' "Partido Popular (PP)" -> "PP"; "Sa Unió de Formentera (PP-Compromís)
#' (SA UNIÓ)" -> "SA UNIÓ".
sigles_ibestat <- function(nom) {
  sub("^.*\\(([^()]*)\\)\\s*$", "\\1", nom)
}

#' Resultats per secció de les eleccions al Parlament de les Illes Balears
#'
#' @param participacio Sortida de read_ibestat_cub() del cub de participació.
#' @param candidatures Sortida de read_ibestat_cub() del cub de candidatures.
#' @return Llista amb `seccions` (una fila per secció) i `vots` (format llarg:
#'   codi_seccio, sigles, nom, vots). Falla si els totals no són coherents.
seccions_illes <- function(participacio, candidatures) {
  mesures <- c(
    cens = "ELECTORES", votants = "VOTANTES", vots_valids = "VOTOS_VALIDOS",
    vots_nuls = "VOTOS_NULOS", vots_blanc = "VOTOS_VALIDOS_BLANCO",
    vots_candidatures = "VOTOS_VALIDOS_CANDIDATURA"
  )
  p <- participacio |>
    dplyr::mutate(codi_seccio = codi_seccio_ibestat(territori)) |>
    dplyr::filter(!is.na(codi_seccio), mesura %in% mesures)
  seccions <- p |>
    dplyr::mutate(municipi = sub("^.* - ", "", nom_territori)) |>
    tidyr::pivot_wider(
      id_cols = c(codi_seccio, municipi),
      names_from = mesura, values_from = valor
    ) |>
    dplyr::rename(dplyr::all_of(mesures)) |>
    dplyr::mutate(
      codi_prov = substr(codi_seccio, 1, 2),
      codi_mun = substr(codi_seccio, 3, 5),
      districte = substr(codi_seccio, 6, 7),
      seccio = substr(codi_seccio, 8, 10),
      .after = codi_seccio
    )
  incoherents <- seccions |>
    dplyr::filter(
      votants != vots_valids + vots_nuls |
        vots_valids != vots_candidatures + vots_blanc
    )
  if (nrow(incoherents) > 0) {
    stop(nrow(incoherents), " seccions amb totals incoherents", call. = FALSE)
  }

  vots <- candidatures |>
    dplyr::filter(
      mesura == "VOTOS_VALIDOS_CANDIDATURA", candidatura != "Total"
    ) |>
    dplyr::mutate(codi_seccio = codi_seccio_ibestat(territori)) |>
    dplyr::filter(!is.na(codi_seccio), !is.na(valor)) |>
    dplyr::transmute(
      codi_seccio,
      sigles = sigles_ibestat(candidatura), nom = candidatura, vots = valor
    )
  suma <- vots |> dplyr::summarise(suma = sum(vots), .by = codi_seccio)
  dif <- seccions |>
    dplyr::left_join(suma, by = "codi_seccio") |>
    dplyr::filter(dplyr::coalesce(suma, 0) != vots_candidatures)
  if (nrow(dif) > 0) {
    stop("Els vots per candidatura no sumen els vots a candidatures a ",
      nrow(dif), " seccions",
      call. = FALSE
    )
  }
  list(seccions = seccions, vots = vots)
}

#' Compara la suma de les seccions de cada illa amb els totals de l'IBESTAT
#'
#' Les seccions no inclouen el vot de l'exterior (CERA), que el cub dona per
#' illa (codi <illa>_RA): el total de l'illa ha de ser la suma de les seccions
#' més el CERA.
#'
#' @param seccions Taula de seccions amb codi_mun i les mesures de
#'   seccions_illes().
#' @param participacio Sortida de read_ibestat_cub() del cub de participació.
#' @param municipis_illa Taula codi_mun, illa.
#' @return Taula de diferències per illa i mesura (buida si tot quadra).
valida_illes <- function(seccions, participacio, municipis_illa) {
  mesures <- c(
    cens = "ELECTORES", votants = "VOTANTES", vots_valids = "VOTOS_VALIDOS"
  )
  suma <- seccions |>
    dplyr::left_join(municipis_illa, by = "codi_mun") |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(names(mesures)), sum),
      .by = illa
    ) |>
    tidyr::pivot_longer(-illa, names_to = "concepte", values_to = "seccions")
  totals <- participacio |>
    dplyr::filter(
      territori %in% c(ILLES_IBESTAT, paste0(ILLES_IBESTAT, "_RA")),
      mesura %in% mesures
    ) |>
    dplyr::mutate(
      illa = names(ILLES_IBESTAT)[
        match(sub("_RA$", "", territori), ILLES_IBESTAT)
      ],
      cera = grepl("_RA$", territori),
      concepte = names(mesures)[match(mesura, mesures)]
    ) |>
    dplyr::summarise(
      total = sum(valor[!cera], na.rm = TRUE),
      cera = sum(valor[cera], na.rm = TRUE),
      .by = c(illa, concepte)
    )
  dplyr::full_join(suma, totals, by = c("illa", "concepte")) |>
    dplyr::filter(is.na(seccions) | is.na(total) | seccions + cera != total)
}

#' Fa servir l'illa com a unitat territorial en lloc de la província
#'
#' A les Illes Balears (una sola província), les comparacions "dins de cada
#' província" dels informes es fan dins de cada illa: codi_prov i provincia
#' passen a identificar l'illa.
#'
#' @param df Taula amb codi_seccio.
#' @param municipis_illa Taula codi_mun, illa.
#' @param noms Noms de les illes (vector amb noms = codis d'illa).
agrupa_per_illa <- function(df, municipis_illa, noms) {
  codi_mun <- substr(df$codi_seccio, 3, 5)
  illa <- municipis_illa$illa[match(codi_mun, municipis_illa$codi_mun)]
  if (anyNA(illa)) {
    stop("Seccions de municipis sense illa: ",
      paste(utils::head(df$codi_seccio[is.na(illa)]), collapse = ", "),
      call. = FALSE
    )
  }
  df$codi_prov <- illa
  df$provincia <- unname(noms[illa])
  df
}
