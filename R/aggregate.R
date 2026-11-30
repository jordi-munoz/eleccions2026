# Agregació de mesa a secció censal i construcció de la taula d'anàlisi -------

GRUPS <- c("esquerres_sense_psoe", "psoe", "dreta", "extrema_dreta", "altres")

# Partits de dreta que s'analitzen individualment (columna `partit` de
# partits_*.csv). La resta de la dreta forma "altres dretes". El PSOE no
# cal perquè ja coincideix amb el grup "psoe".
DRETES_INDIVIDUALS <- c("pp", "vox", "salf")

#' Partits individuals definits en una taula de classificació
#'
#' @param classificacio Taula amb la columna `partit` (buida o NA si no hi
#'   ha partit individual).
#' @return Vector ordenat de codis de partit.
nivells_partit <- function(classificacio) {
  p <- classificacio$partit
  sort(unique(p[!is.na(p) & p != ""]))
}

#' Vots per grup ideològic i secció, a partir dels vots per mesa
#'
#' @param vots Sortida de read_mir_vots_mesa().
#' @param classificacio Taula amb codi_candidatura i grup.
#' @param columna Columna de `classificacio` que defineix la categoria.
#' @param nivells Categories possibles (fixen les columnes de sortida).
#' @param resta Categoria per a les candidatures sense valor; si és NULL,
#'   aquests vots es descarten (útil per a partits individuals).
#' @return Una fila per secció amb una columna vots_<categoria> per categoria.
vots_grup_seccio <- function(vots, classificacio, columna = "grup",
                             nivells = GRUPS, resta = "altres") {
  sense_classificar <- setdiff(
    unique(vots$codi_candidatura),
    classificacio$codi_candidatura
  )
  if (length(sense_classificar) > 0 && !is.null(resta)) {
    warning(length(sense_classificar),
      " candidatures sense classificar: es comptaran com a '", resta, "'.",
      call. = FALSE
    )
  }
  cls <- classificacio |>
    dplyr::select(codi_candidatura, grup = dplyr::all_of(columna)) |>
    dplyr::mutate(grup = dplyr::na_if(grup, ""))

  out <- vots |>
    dplyr::left_join(cls, by = "codi_candidatura")
  out <- if (is.null(resta)) {
    dplyr::filter(out, !is.na(grup))
  } else {
    dplyr::mutate(out, grup = dplyr::coalesce(grup, resta))
  }
  out |>
    dplyr::mutate(grup = factor(grup, levels = nivells)) |>
    dplyr::summarise(vots = sum(vots), .by = c(codi_seccio, grup)) |>
    tidyr::pivot_wider(
      names_from = grup, values_from = vots, names_prefix = "vots_",
      values_fill = 0, names_expand = TRUE
    )
}

#' Vots de cada candidatura per secció (format llarg)
#'
#' @param vots Vots per mesa i candidatura (codi_seccio, codi_candidatura,
#'   vots).
#' @param classificacio Taula de partits (codi_candidatura, sigles, grup, partit
#'   i la columna d'agrupació estatal).
#' @param col_agrupacio Nom de la columna d'agrupació estatal a `classificacio`
#'   (`codi_acum_nacional` el 2023, `codi_agrupacio` el 2026).
#' @return codi_seccio, codi_candidatura, codi_agrupacio, sigles, grup, partit,
#'   vots.
vots_candidatura_seccio <- function(vots, classificacio,
                                    col_agrupacio = "codi_agrupacio") {
  vots |>
    dplyr::summarise(
      vots = sum(vots),
      .by = c(codi_seccio, codi_candidatura)
    ) |>
    dplyr::left_join(
      classificacio |>
        dplyr::select(
          codi_candidatura,
          codi_agrupacio = dplyr::all_of(col_agrupacio),
          sigles, grup, partit
        ),
      by = "codi_candidatura"
    ) |>
    dplyr::relocate(vots, .after = dplyr::last_col())
}

#' Resultats d'unes eleccions MIR agregats per secció
#'
#' @param mesas Sortida de read_mir_mesas().
#' @param vots_grup Sortida de vots_grup_seccio() (grups ideològics).
#' @param vots_partit Opcional: sortida de vots_grup_seccio() per a partits
#'   individuals (columna `partit`).
seccions_mir <- function(mesas, vots_grup, vots_partit = NULL) {
  if (!is.null(vots_partit)) {
    vots_grup <- dplyr::left_join(vots_grup, vots_partit, by = "codi_seccio") |>
      dplyr::mutate(dplyr::across(
        dplyr::starts_with("vots_"), ~ dplyr::coalesce(.x, 0)
      ))
  }
  out <- mesas |>
    dplyr::summarise(
      n_meses = dplyr::n(),
      cens = sum(cens_escrutini),
      votants_avanc1 = sum(votants_avanc1),
      votants_avanc2 = sum(votants_avanc2),
      votants = sum(votants),
      vots_valids = sum(vots_valids),
      vots_blanc = sum(vots_blanc),
      vots_nuls = sum(vots_nuls),
      .by = c(codi_seccio, codi_prov, codi_mun, districte, seccio)
    ) |>
    dplyr::left_join(vots_grup, by = "codi_seccio") |>
    dplyr::mutate(
      part_14h = 100 * votants_avanc1 / cens,
      part_18h = 100 * votants_avanc2 / cens,
      part_final = 100 * votants / cens,
      # Pes dels votants absents de l'avanç de les 18h (vot tardà + correu)
      pct_votants_post18h = 100 * (votants - votants_avanc2) / votants,
      pct_blanc = 100 * vots_blanc / vots_valids,
      pct_nuls = 100 * vots_nuls / votants,
      dplyr::across(
        dplyr::starts_with("vots_") &
          !dplyr::any_of(c("vots_valids", "vots_blanc", "vots_nuls")),
        ~ 100 * .x / vots_valids,
        .names = "pct_{sub('vots_', '', .col)}"
      ),
      pct_bloc_esquerra = pct_psoe + pct_esquerres_sense_psoe,
      pct_bloc_dreta = pct_dreta + pct_extrema_dreta
    )
  individuals <- intersect(paste0("pct_", DRETES_INDIVIDUALS), names(out))
  if (length(individuals) > 0) {
    # Dretes diferents de les analitzades individualment (Junts, PNB, UPN...)
    out$pct_altres_dretes <- out$pct_bloc_dreta -
      rowSums(as.matrix(out[individuals]))
  }
  out
}

#' Avanç de participació agregat per secció
#'
#' Els votants s'estimen com cens x participació (%) de cada mesa. Només es
#' tenen en compte les meses que han informat a l'hora corresponent.
seccions_avanc <- function(avanc) {
  # Nota: `cens` es resumeix al final perquè, dins de summarise(), una columna
  # resumida emmascara l'original en les expressions següents.
  avanc |>
    dplyr::summarise(
      n_meses = dplyr::n(),
      cens_informat_14h = sum(cens[informa_14h]),
      cens_informat_18h = sum(cens[informa_18h]),
      votants_14h = sum((cens * part_14h / 100)[informa_14h]),
      votants_18h = sum((cens * part_18h / 100)[informa_18h]),
      cens = sum(cens),
      .by = c(codi_seccio, codi_prov, codi_mun, districte, seccio)
    ) |>
    dplyr::mutate(
      part_14h = 100 * votants_14h / cens_informat_14h,
      part_18h = 100 * votants_18h / cens_informat_18h
    )
}

#' Uneix 2023 i 2026 per secció i calcula els canvis
#'
#' @param s23 Sortida de seccions_mir() per al 2023.
#' @param s26 Sortida de seccions_avanc() o de seccions_mir() per al 2026.
#' @param max_canvi_cens Canvi relatiu màxim del cens per considerar que la
#'   secció no s'ha redibuixat.
uneix_seccions <- function(s23, s26, max_canvi_cens = 0.15) {
  s23 <- dplyr::rename_with(
    s23, ~ paste0(.x, "_23"),
    -c(codi_seccio, codi_prov, codi_mun, districte, seccio)
  )
  s26 <- dplyr::rename_with(
    s26, ~ paste0(.x, "_26"),
    -c(codi_seccio, codi_prov, codi_mun, districte, seccio)
  )
  out <- dplyr::full_join(s23, s26,
    by = c("codi_seccio", "codi_prov", "codi_mun", "districte", "seccio")
  ) |>
    dplyr::mutate(
      a_2023 = !is.na(cens_23),
      a_2026 = !is.na(cens_26),
      canvi_cens = cens_26 / cens_23 - 1,
      seccio_estable = a_2023 & a_2026 & abs(canvi_cens) <= max_canvi_cens,
      dif_14h = part_14h_26 - part_14h_23,
      dif_18h = part_18h_26 - part_18h_23
    )
  # Participació final: només si tots dos anys tenen resultats definitius
  if (all(c("part_final_23", "part_final_26") %in% names(out))) {
    out$dif_final <- out$part_final_26 - out$part_final_23
  }
  out
}

#' Afegeix informació de context a una taula de seccions
#'
#' Uneix, per secció o municipi: noms de província i comunitat, nom del
#' municipi, indicadors sociodemogràfics de l'INE per secció i població
#' municipal (amb el tram de mida).
#'
#' @param df Taula amb codi_seccio, codi_prov i codi_mun.
#' @param provincies Taula de referència de províncies.
#' @param municipis Noms de municipi (codi_prov, codi_mun, municipi).
#' @param sociodem Indicadors per secció (codi_seccio, ...).
#' @param sociodem_mun Indicadors per municipi (codi_municipi, poblacio, ...).
afegeix_context <- function(df, provincies, municipis, sociodem, sociodem_mun) {
  df |>
    dplyr::left_join(provincies, by = "codi_prov") |>
    dplyr::left_join(municipis, by = c("codi_prov", "codi_mun")) |>
    # Els indicadors de l'INE s'uneixen pel codi de secció vigent a l'any de
    # referència: les seccions redibuixades després quedaran amb NA.
    dplyr::left_join(sociodem, by = "codi_seccio") |>
    dplyr::mutate(te_sociodem = !is.na(renda_neta_persona)) |>
    dplyr::left_join(
      sociodem_mun |>
        dplyr::transmute(
          codi_prov = substr(codi_municipi, 1, 2),
          codi_mun = substr(codi_municipi, 3, 5),
          poblacio_mun = poblacio
        ),
      by = c("codi_prov", "codi_mun")
    ) |>
    dplyr::mutate(mida_mun = mida_municipi(poblacio_mun))
}

#' Quintils (1-5); NA si la variable no té variació
quintils_segurs <- function(x) {
  if (sum(!is.na(x)) < 5 || isTRUE(stats::sd(x, na.rm = TRUE) == 0)) {
    return(rep(NA_integer_, length(x)))
  }
  dplyr::ntile(x, 5)
}

#' Afegeix mesures relatives a la província
#'
#' Per a cada província calcula el canvi agregat de participació a les 18h
#' (sobre les seccions analitzables) i la diferència de cada secció respecte
#' d'aquest canvi (dif_18h_rel), així com el quintil intraprovincial de cada
#' variable de perfil electoral.
afegeix_relatius_provincia <- function(df, vars_quintil) {
  df |>
    dplyr::mutate(
      dif_18h_prov = 100 * sum(votants_18h_26) / sum(cens_informat_18h_26) -
        100 * sum(votants_avanc2_23) / sum(cens_23),
      dif_18h_rel = dif_18h - dif_18h_prov,
      rank_prov = rank(-dif_18h_rel, ties.method = "min"),
      n_seccions_prov = dplyr::n(),
      # Si la variable no varia dins la província (p. ex. un partit que no s'hi
      # presentava), els quintils no tenen sentit i es deixen buits.
      dplyr::across(dplyr::all_of(vars_quintil), quintils_segurs,
        .names = "q_{.col}"
      ),
      .by = codi_prov
    )
}
