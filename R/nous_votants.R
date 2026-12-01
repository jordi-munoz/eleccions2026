# Nous votants: població que ha fet 18 anys entre dues eleccions --------------
#
# Fonts: Cens de Població de l'INE (operació 463), taules descarregades en CSV
# separat per ";" (format espanyol de nombres) a data/raw/censo_poblacion/:
#   · una taula per província (65042, 69097, 69105-69297, 69345): població per
#     sexe i edat quinquennal per secció censal
#     (Provincias; Municipios; Secciones; Sexo; Edad; Periodo; Total)
#   · 68542: població per sexe i edat any a any per municipi
#     (Total Nacional; Provincias; Municipios; Sexo; Edad; Periodo; Total)
#   · 68519: edat any a any i nacionalitat per província
#     (Total Nacional; Comunidades...; Provincias; Sexo; Edad; Nacionalidad;
#     Periodo; Total)
#   · 68543: edat any a any i nacionalitat a les capitals de província i
#     ciutats principals
#     (Capitales...; Sexo; Edad; Nacionalidad; Periodo; Total)
# El cens té data de referència l'1 de gener de cada any.

#' Edats (anys complets a l'1 de gener) que formen els grups quinquennals
#' de l'INE que poden contenir nous votants
GRUPS_EDAT_CENS <- list(
  "De 15 a 19 años" = 15:19,
  "De 20 a 24 años" = 20:24
)

#' Pes de cada edat simple en la cohort de nous votants
#'
#' La cohort són els nascuts entre `naix_ini` i `naix_fi` (inclosos). A
#' l'1 de gener de l'any `any_cens`, l'edat `a` correspon (llevat dels nascuts
#' l'1 de gener) als nascuts l'any `any_cens - 1 - a`. Se suposa que els
#' naixements es reparteixen uniformement dins de l'any.
#'
#' @return Vector amb la fracció (0-1) de cada edat que pertany a la cohort.
pesos_cohort <- function(edats, naix_ini, naix_fi, any_cens) {
  naix_ini <- as.Date(naix_ini)
  naix_fi <- as.Date(naix_fi)
  vapply(edats, function(a) {
    any_naix <- any_cens - 1 - a
    inici <- as.Date(sprintf("%d-01-01", any_naix))
    final <- as.Date(sprintf("%d-12-31", any_naix))
    dies <- as.numeric(min(final, naix_fi) - max(inici, naix_ini)) + 1
    max(dies, 0) / (as.numeric(final - inici) + 1)
  }, numeric(1))
}

#' Data de naixement límit per votar: qui fa 18 anys el dia `data` o abans
naix_limit_18 <- function(data) {
  data <- as.POSIXlt(as.Date(data))
  data$year <- data$year - 18
  as.Date(data)
}

#' Converteix l'etiqueta d'edat simple de l'INE ("18 años", "1 año") a enter
edat_simple <- function(x) {
  suppressWarnings(as.integer(stringr::str_extract(x, "^\\d+(?= años?$)")))
}

#' Llegeix un CSV del cens i en comprova les columnes
read_ine_censo <- function(path, columnes) {
  d <- data.table::fread(path,
    sep = ";", encoding = "UTF-8",
    colClasses = "character", showProgress = FALSE
  )
  noms <- sub("^\ufeff", "", names(d))
  if (!identical(noms, columnes)) {
    stop("Format inesperat a ", basename(path), ": ",
      paste(noms, collapse = " | "),
      call. = FALSE
    )
  }
  data.table::setnames(d, noms)
  d
}

#' Indica si un CSV és una taula del cens per secció i edat quinquennal
es_taula_seccions <- function(path) {
  capcalera <- sub("^\ufeff", "", readLines(path, n = 1, encoding = "UTF-8"))
  startsWith(capcalera, "Provincias;Municipios;Secciones;Sexo;Edad")
}

#' Població per secció en els grups d'edat de GRUPS_EDAT_CENS
#'
#' @return Una fila per secció: codi_seccio, codi_municipi, codi_prov,
#'   poblacio, pob_15_19, pob_20_24.
read_censo_seccions <- function(path, periode) {
  d <- read_ine_censo(path, c(
    "Provincias", "Municipios", "Secciones", "Sexo", "Edad", "Periodo", "Total"
  ))
  d <- d[d$Secciones != "" & d$Sexo == "Total" &
    d$Periodo == as.character(periode) &
    d$Edad %in% c("Todas las edades", names(GRUPS_EDAT_CENS)), ]
  if (nrow(d) == 0) {
    stop("No hi ha dades de secció per al període ", periode,
      " a ", basename(path),
      call. = FALSE
    )
  }
  tibble::as_tibble(d) |>
    dplyr::transmute(
      codi_seccio = stringr::str_extract(Secciones, "^\\d{10}"),
      edat = dplyr::recode(Edad,
        "Todas las edades" = "poblacio",
        "De 15 a 19 años" = "pob_15_19",
        "De 20 a 24 años" = "pob_20_24"
      ),
      valor = parse_num_es(Total)
    ) |>
    tidyr::pivot_wider(names_from = edat, values_from = valor) |>
    # Seccions d'anys anteriors que ja no existeixen: fila amb el total buit
    dplyr::filter(!is.na(poblacio)) |>
    dplyr::mutate(
      codi_municipi = substr(codi_seccio, 1, 5),
      codi_prov = substr(codi_seccio, 1, 2),
      .after = codi_seccio
    )
}

#' Població per municipi i edat simple (ambdós sexes)
#'
#' @return Taula llarga: codi_municipi, edat, n.
read_censo_edat_municipis <- function(path, periode, edats) {
  d <- read_ine_censo(path, c(
    "Total Nacional", "Provincias", "Municipios", "Sexo", "Edad", "Periodo",
    "Total"
  ))
  d <- d[d$Municipios != "" & d$Sexo == "Total" &
    d$Periodo == as.character(periode), ]
  tibble::as_tibble(d) |>
    dplyr::transmute(
      codi_municipi = stringr::str_extract(Municipios, "^\\d{5}"),
      edat = edat_simple(Edad),
      n = parse_num_es(Total)
    ) |>
    dplyr::filter(edat %in% edats)
}

#' Població per edat simple i nacionalitat, per província (68519) o per
#' ciutat (68543)
#'
#' @return Taula llarga: codi (2 o 5 dígits), edat (NA = totes les edats),
#'   total, estrangera.
read_censo_nacionalitat <- function(path, periode, nivell = c("prov", "ciutat")) {
  nivell <- match.arg(nivell)
  if (nivell == "prov") {
    d <- read_ine_censo(path, c(
      "Total Nacional", "Comunidades y Ciudades Autónomas", "Provincias",
      "Sexo", "Edad", "Nacionalidad", "Periodo", "Total"
    ))
    d <- d[d$Provincias != "", ]
    d$codi <- stringr::str_extract(d$Provincias, "^\\d{2}")
  } else {
    d <- read_ine_censo(path, c(
      "Capitales de provincia y principales ciudades", "Sexo", "Edad",
      "Nacionalidad", "Periodo", "Total"
    ))
    d$codi <- stringr::str_extract(
      d[["Capitales de provincia y principales ciudades"]], "^\\d{5}"
    )
  }
  d <- d[d$Sexo == "Total" & d$Periodo == as.character(periode) &
    d$Nacionalidad %in% c("Total", "Extranjera"), ]
  tibble::as_tibble(d) |>
    dplyr::transmute(
      codi,
      edat = edat_simple(Edad),
      tot_edats = Edad == "Todas las edades",
      nacionalitat = dplyr::if_else(Nacionalidad == "Total", "total", "estrangera"),
      n = parse_num_es(Total)
    ) |>
    dplyr::filter(tot_edats | !is.na(edat)) |>
    dplyr::select(-tot_edats) |>
    tidyr::pivot_wider(names_from = nacionalitat, values_from = n)
}

#' Fracció de cada grup quinquennal que pertany a la cohort, per municipi
#'
#' @param edat_mun Sortida de read_censo_edat_municipis().
#' @param pesos Vector amb noms (edats) de pesos_cohort().
#' @return Una fila per municipi: codi_municipi, pes_15_19, pes_20_24 (NA si
#'   el grup és buit).
pesos_grups_municipi <- function(edat_mun, pesos) {
  edat_mun |>
    dplyr::mutate(
      grup = dplyr::if_else(edat <= 19, "pes_15_19", "pes_20_24"),
      cohort = n * pesos[as.character(edat)]
    ) |>
    dplyr::summarise(
      pes = dplyr::if_else(sum(n) > 0, sum(cohort) / sum(n), NA_real_),
      .by = c(codi_municipi, grup)
    ) |>
    tidyr::pivot_wider(names_from = grup, values_from = pes)
}

#' Quant més (o menys) estrangera és la cohort que el conjunt de la població
#'
#' @param nac Sortida de read_censo_nacionalitat().
#' @return Una fila per codi: pct_estr_cohort (% d'estrangers a la cohort),
#'   pct_estr_total (% a tota la població), rati_estr (quocient).
rati_estrangers_cohort <- function(nac, pesos) {
  total <- nac |>
    dplyr::filter(is.na(edat)) |>
    dplyr::transmute(codi, pct_estr_total = 100 * estrangera / total)
  nac |>
    dplyr::filter(edat %in% as.integer(names(pesos))) |>
    dplyr::mutate(p = pesos[as.character(edat)]) |>
    dplyr::summarise(
      pct_estr_cohort = 100 * sum(p * estrangera) / sum(p * total),
      .by = codi
    ) |>
    dplyr::inner_join(total, by = "codi") |>
    dplyr::mutate(rati_estr = pct_estr_cohort / pct_estr_total)
}
