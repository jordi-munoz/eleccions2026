# Agregació de mesa a secció censal i construcció de la taula d'anàlisi -------

GRUPS <- c("esquerres_sense_psoe", "psoe", "dreta", "extrema_dreta", "altres")

# Partits que s'analitzen individualment (columna `partit` de partits_*.csv).
# El PSOE no hi és perquè ja coincideix amb el grup "psoe".
PARTITS <- c("pp", "vox")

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
      .by = c(codi_seccio, codi_prov, codi_mun, districte, seccio)
    ) |>
    dplyr::left_join(vots_grup, by = "codi_seccio") |>
    dplyr::mutate(
      part_14h = 100 * votants_avanc1 / cens,
      part_18h = 100 * votants_avanc2 / cens,
      part_final = 100 * votants / cens,
      # Pes dels votants absents de l'avanç de les 18h (vot tardà + correu)
      pct_votants_post18h = 100 * (votants - votants_avanc2) / votants,
      dplyr::across(
        dplyr::starts_with("vots_") & !dplyr::any_of("vots_valids"),
        ~ 100 * .x / vots_valids,
        .names = "pct_{sub('vots_', '', .col)}"
      ),
      pct_bloc_esquerra = pct_psoe + pct_esquerres_sense_psoe,
      pct_bloc_dreta = pct_dreta + pct_extrema_dreta
    )
  if (all(c("pct_pp", "pct_vox") %in% names(out))) {
    # Dretes diferents del PP i Vox (Junts, PNB, UPN, PDeCAT, PAR i Falange)
    out <- dplyr::mutate(
      out,
      pct_altres_dretes = pct_bloc_dreta - pct_pp - pct_vox
    )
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
#' @param s26 Sortida de seccions_avanc() per al 2026.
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
  dplyr::full_join(s23, s26,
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
