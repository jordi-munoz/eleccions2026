# Famílies de partits comparables entre eleccions ------------------------------
#
# Els codis de candidatura i algunes coalicions canvien d'una elecció a l'altra.
# data/reference/families_partits.csv assigna cada agrupació estatal d'un any a
# una "família" comparable (p. ex. Sumar 2023 -> Frente Amplio + Podemos 2026).

#' Llegeix la taula de famílies de partits
read_families <- function() {
  read_reference("families_partits.csv") |>
    dplyr::mutate(any = as.integer(any))
}

#' Vots de cada família per secció i any
#'
#' @param vots Format llarg amb any, codi_seccio, codi_agrupacio i vots.
#' @param families Taula any, codi_agrupacio, familia.
vots_families <- function(vots, families) {
  vots |>
    dplyr::inner_join(
      dplyr::select(families, any, codi_agrupacio, familia),
      by = c("any", "codi_agrupacio")
    ) |>
    dplyr::summarise(vots = sum(vots), .by = c(any, codi_seccio, familia))
}

#' Afegeix a la taula de seccions el % de cada família i el canvi
#'
#' Crea, per a cada família, `pct_fam_<familia>_23`, `pct_fam_<familia>_26`
#' (% sobre vots vàlids) i `dif_fam_<familia>` (punts percentuals). Una família
#' que no es presentava un any té 0 % aquell any a les seccions existents.
#'
#' @param seccions Taula amb codi_seccio, a_2023, a_2026, vots_valids_23/_26.
#' @param vf Sortida de vots_families().
#' @param families Vector de famílies a afegir.
afegeix_families <- function(seccions, vf, families) {
  out <- seccions
  for (f in families) {
    for (yy in c("23", "26")) {
      v <- vf |>
        dplyr::filter(familia == f, any == as.integer(paste0("20", yy))) |>
        dplyr::select(codi_seccio, vots)
      vots_col <- out |>
        dplyr::select(codi_seccio) |>
        dplyr::left_join(v, by = "codi_seccio") |>
        dplyr::pull(vots)
      existeix <- out[[paste0("a_20", yy)]]
      vots_col <- dplyr::if_else(
        existeix, dplyr::coalesce(vots_col, 0), NA_real_
      )
      out[[paste0("pct_fam_", f, "_", yy)]] <-
        100 * vots_col / out[[paste0("vots_valids_", yy)]]
    }
    out[[paste0("dif_fam_", f)]] <-
      out[[paste0("pct_fam_", f, "_26")]] - out[[paste0("pct_fam_", f, "_23")]]
  }
  out
}

# Anàlisi per als informes de resultats ----------------------------------------

#' Filtra les seccions d'un àmbit territorial
#'
#' @param df Taula de seccions amb codi_ca (codi MIR de comunitat).
#' @param ambit "espanya" (totes) o una comunitat de `CODI_CA_AMBIT`.
filtra_ambit <- function(df, ambit = c("espanya", names(CODI_CA_AMBIT))) {
  ambit <- match.arg(ambit)
  if (ambit == "espanya") df else dplyr::filter(df, codi_ca == CODI_CA_AMBIT[[ambit]])
}

#' Codis de comunitat (Ministeri de l'Interior) dels àmbits territorials
CODI_CA_AMBIT <- c(
  catalunya = "09", pais_valencia = "17", euskadi = "14", navarra = "13",
  illes_balears = "04"
)

#' Seccions comparables entre 2023 i 2026
#'
#' Estables (sense redibuixar), amb un mínim de 100 electors i amb votants els
#' dos anys.
seccions_comparables <- function(df) {
  dplyr::filter(
    df, seccio_estable, cens_23 >= 100, cens_26 >= 100,
    votants_23 > 0, votants_26 > 0
  )
}

#' Participació i % de cada família agregats (totes les seccions de l'àmbit)
#'
#' @param df Taula de seccions.
#' @param families Famílies a resumir.
#' @param by Agrupació (p. ex. "provincia") o NULL per al total.
#' @return Una fila per grup amb part_23, part_26, dif_part i, per a cada
#'   família, pct_<f>_23, pct_<f>_26 i dif_<f>.
agrega_resultats <- function(df, families, by = NULL) {
  # % agregat d'una família: vots (= % x vàlids) sumats / vàlids sumats
  pct_agregat <- function(pct, valids) {
    sum(pct * valids, na.rm = TRUE) / sum(valids, na.rm = TRUE)
  }
  df <- dplyr::group_by(df, dplyr::across(dplyr::all_of(by)))
  out <- dplyr::summarise(df,
    part_23 = 100 * sum(votants_23, na.rm = TRUE) / sum(cens_23, na.rm = TRUE),
    part_26 = 100 * sum(votants_26, na.rm = TRUE) / sum(cens_26, na.rm = TRUE),
    .groups = "drop"
  )
  for (f in families) {
    p <- dplyr::summarise(df,
      "pct_{f}_23" := pct_agregat(
        .data[[paste0("pct_fam_", f, "_23")]], vots_valids_23
      ),
      "pct_{f}_26" := pct_agregat(
        .data[[paste0("pct_fam_", f, "_26")]], vots_valids_26
      ),
      .groups = "drop"
    )
    out <- dplyr::bind_cols(out, dplyr::select(p, -dplyr::any_of(by)))
    out[[paste0("dif_", f)]] <- out[[paste0("pct_", f, "_26")]] -
      out[[paste0("pct_", f, "_23")]]
  }
  out$dif_part <- out$part_26 - out$part_23
  out
}

#' Afegeix quintils intraprovincials (columnes q_<var>)
afegeix_quintils <- function(df, vars) {
  dplyr::mutate(df,
    dplyr::across(dplyr::all_of(vars), quintils_segurs, .names = "q_{.col}"),
    .by = codi_prov
  )
}

#' Afegeix la desviació respecte de la mitjana provincial (columnes <y>_rel)
#'
#' Mitjana ponderada pel cens de 2023 de les seccions de cada província.
afegeix_relatius <- function(df, ys) {
  dplyr::mutate(df,
    dplyr::across(
      dplyr::all_of(ys),
      ~ .x - stats::weighted.mean(.x, cens_23, na.rm = TRUE),
      .names = "{.col}_rel"
    ),
    .by = codi_prov
  )
}

#' Matriu de correlacions intraprovincials (format llarg)
#'
#' @param pes Columna de ponderació (vegeu correlacions()).
#' @return Una fila per parella x-y amb r i interval de confiança.
matriu_correlacions <- function(df, xs, ys, pes = "cens_23") {
  purrr::map(ys, \(y) {
    correlacions(df, xs, y, pes = pes) |>
      dplyr::select(x = variable, r, conf.low, conf.high) |>
      dplyr::mutate(y = y)
  }) |>
    purrr::list_rbind()
}

#' Coeficients estandarditzats d'un model amb efectes fixos de província
#'
#' Totes les variables explicatives s'estandarditzen (mitjana 0, desviació 1):
#' cada coeficient és el canvi en `y` (pp) associat a una desviació típica més
#' de la variable, a igualtat de les altres. Ponderat pel cens (columna `pes`,
#' per defecte el de 2023); errors agrupats per municipi.
coeficients_estandard <- function(df, y, xs, pes = "cens_23") {
  d <- df |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(c(y, xs)), ~ !is.na(.x))) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(xs), ~ as.numeric(scale(.x))))
  fml <- stats::as.formula(
    paste(y, "~", paste(xs, collapse = " + "), "| codi_prov")
  )
  m <- fixest::feols(fml, d,
    weights = stats::as.formula(paste0("~", pes)), cluster = ~codi_mun
  )
  ct <- fixest::coeftable(m)
  est <- unname(ct[, "Estimate"])
  se <- unname(ct[, "Std. Error"])
  tibble::tibble(
    x = rownames(ct),
    estimate = est,
    conf.low = est - 1.96 * se,
    conf.high = est + 1.96 * se,
    r2_within = unname(fixest::r2(m, "wr2"))
  )
}

#' Etiquetes de les variables dels informes de resultats
#'
#' @param v Noms de variable.
#' @param lang "ca", "es" o "en".
#' @param etiq_families Taula etiquetes_families.csv.
#' @param ambit "espanya" o una comunitat. Si `etiq_families` té una columna
#'   `<lang>_<ambit>`, se'n fan servir els noms (p. ex. PSC en lloc de PSOE).
etiqueta_variable <- function(v, lang = c("ca", "es", "en"), etiq_families,
                              ambit = "espanya") {
  lang <- match.arg(lang)
  fixes <- list(
    ca = c(
      renda_neta_persona = "Renda per persona",
      log_renda = "Renda per persona",
      pct_65mes = "% 65 anys o més",
      pct_estrangera = "% població estrangera",
      pct_llars_unipersonals = "% llars unipersonals",
      log_poblacio_mun = "Població del municipi",
      part_final_23 = "Participació 2023",
      dif_final = "Canvi de participació"
    ),
    es = c(
      renda_neta_persona = "Renta por persona",
      log_renda = "Renta por persona",
      pct_65mes = "% 65 años o más",
      pct_estrangera = "% población extranjera",
      pct_llars_unipersonals = "% hogares unipersonales",
      log_poblacio_mun = "Población del municipio",
      part_final_23 = "Participación 2023",
      dif_final = "Cambio de participación"
    ),
    en = c(
      renda_neta_persona = "Income per person",
      log_renda = "Income per person",
      pct_65mes = "% aged 65+",
      pct_estrangera = "% foreign nationals",
      pct_llars_unipersonals = "% single-person households",
      log_poblacio_mun = "Municipality population",
      part_final_23 = "Turnout 2023",
      dif_final = "Change in turnout"
    )
  )[[lang]]
  col_ambit <- paste0(lang, "_", ambit)
  col <- if (col_ambit %in% names(etiq_families)) col_ambit else lang
  noms_fam <- stats::setNames(etiq_families[[col]], etiq_families$familia)
  vot <- c(ca = "Vot", es = "Voto", en = "Vote")[[lang]]
  purrr::map_chr(v, \(x) {
    f <- sub("^(pct_fam_|dif_fam_)(.*?)(_23|_26)?$", "\\2", x, perl = TRUE)
    if (x %in% names(fixes)) {
      fixes[[x]]
    } else if (grepl("^pct_fam_.*_23$", x)) {
      if (lang == "en") paste("2023", noms_fam[[f]], "vote") else paste(vot, noms_fam[[f]], "2023")
    } else if (grepl("^(dif_fam_|pct_fam_)", x)) {
      noms_fam[[f]]
    } else {
      x
    }
  })
}
