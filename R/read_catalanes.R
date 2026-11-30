# Lectors dels resultats per secció de les eleccions al Parlament (Generalitat) -
#
# Fitxers CSV (";", UTF-8) de la Generalitat amb una fila per secció censal:
#   · A<elecció>-Participació-SE.csv: província, vegueria, comarca, municipi
#     (codi INE de 5 dígits), districte, secció, cens, participació a les 13h,
#     18h i 20h (votants), abstenció, nuls, blancs, vots a candidatures i vàlids
#   · A<elecció>-Vots-SE.csv: format llarg, una fila per secció i candidatura
#     (sigles, nom i vots)
# "Participació 20:00" és el nombre final de votants (= vàlids + nuls). Els
# fitxers per secció no contenen el vot de l'exterior (CERA). La capçalera pot
# portar més d'un BOM.

#' Llegeix un CSV de la Generalitat (tot com a text, noms sense BOM)
read_csv_gencat <- function(path) {
  x <- readr::read_delim(path,
    delim = ";", col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8"), progress = FALSE
  )
  names(x) <- sub("^\ufeff+", "", names(x))
  x
}

#' Claus de secció comunes als dos fitxers
claus_seccio_gencat <- function(x) {
  x |>
    dplyr::mutate(
      codi_prov = stringr::str_pad(.data[["Codi Província"]], 2, pad = "0"),
      codi_mun = substr(.data[["Codi Municipi"]], 3, 5),
      districte = stringr::str_pad(.data[["Districte"]], 2, pad = "0"),
      seccio = .data[["Secció"]]
    ) |>
    add_codi_seccio()
}

#' Llegeix el fitxer de participació per secció
#'
#' @return Una fila per secció amb codi_seccio, territori, cens, votants a les
#'   13h, 18h i finals, blancs, nuls i vàlids.
read_catalanes_participacio <- function(path) {
  num <- function(v) as.numeric(v)
  x <- read_csv_gencat(path) |> claus_seccio_gencat()
  out <- x |>
    dplyr::transmute(
      codi_seccio, codi_prov, codi_mun, districte, seccio,
      municipi = .data[["Nom Municipi"]],
      comarca = .data[["Nom Comarca"]],
      cens = num(Cens),
      votants_13h = num(.data[["Participació 13:00"]]),
      votants_18h = num(.data[["Participació 18:00"]]),
      votants = num(.data[["Participació 20:00"]]),
      vots_blanc = num(.data[["Vots en blanc"]]),
      vots_nuls = num(.data[["Vots nuls"]]),
      vots_candidatures = num(.data[["Vots a candidatures"]]),
      vots_valids = num(.data[["Vots vàlids"]])
    )
  incoherents <- out |>
    dplyr::filter(
      votants != vots_valids + vots_nuls |
        vots_valids != vots_candidatures + vots_blanc |
        votants > cens
    )
  if (nrow(incoherents) > 0) {
    stop(nrow(incoherents), " seccions amb totals incoherents a ",
      basename(path),
      call. = FALSE
    )
  }
  if (anyDuplicated(out$codi_seccio)) {
    stop("Seccions duplicades a ", basename(path), call. = FALSE)
  }
  out
}

#' Llegeix el fitxer de vots per candidatura i secció (format llarg)
read_catalanes_vots <- function(path) {
  read_csv_gencat(path) |>
    claus_seccio_gencat() |>
    dplyr::transmute(
      codi_seccio,
      sigles = .data[["Sigles Candidatura"]],
      nom = .data[["Nom Candidatura"]],
      vots = as.numeric(Vots)
    )
}

#' Afegeix el % de cada família de partits (sobre vots vàlids)
#'
#' @param seccions Sortida de read_catalanes_participacio().
#' @param vots Sortida de read_catalanes_vots().
#' @param partits Classificació (sigles, familia; familia buida = cap).
#' @return `seccions` amb una columna `pct_fam_<familia>` per família (0 a les
#'   seccions sense vots de la família).
afegeix_families_sigles <- function(seccions, vots, partits) {
  sense <- setdiff(unique(vots$sigles), partits$sigles)
  if (length(sense) > 0) {
    stop("Candidatures sense classificar a la taula de partits: ",
      paste(sense, collapse = ", "),
      call. = FALSE
    )
  }
  vf <- vots |>
    dplyr::inner_join(
      dplyr::filter(partits, !is.na(familia), familia != ""),
      by = "sigles"
    ) |>
    dplyr::summarise(vots = sum(vots), .by = c(codi_seccio, familia)) |>
    tidyr::pivot_wider(
      names_from = familia, values_from = vots,
      names_prefix = "vots_fam_", values_fill = 0
    )
  out <- seccions |> dplyr::left_join(vf, by = "codi_seccio")
  for (v in grep("^vots_fam_", names(out), value = TRUE)) {
    out[[sub("^vots_", "pct_", v)]] <-
      100 * dplyr::coalesce(out[[v]], 0) / out$vots_valids
  }
  dplyr::select(out, -dplyr::starts_with("vots_fam_"))
}
