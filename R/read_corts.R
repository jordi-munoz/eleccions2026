# Lector dels resultats per secció de les eleccions a les Corts Valencianes ----
#
# Fitxer de la Generalitat Valenciana (Secciones_A2023.ods) amb un full per
# província (Seccions_Alacant, Seccions_Castelló, Seccions_València). Cada full:
#   fila 1       títol
#   fila 2       capçalera: MUNICIPI, COMARCA, DISTRICTE, SECCIÓ, VOTANTS,
#                ABSTENCIONS, NULS, VALIDS, BLANCS, CANDIDATURES, CENS i una
#                columna de vots per candidatura (sigles)
#   fila 3       total de la província (s'hi descarta)
#   resta        una fila per secció
# Els municipis només hi consten pel nom (sense codi INE): es codifiquen amb
# codifica_municipis(). Les dades per secció no inclouen el vot de l'exterior.

FULLS_CORTS <- c(
  Seccions_Alacant = "03", "Seccions_Castelló" = "12", "Seccions_València" = "46"
)
COLS_TOTALS_CORTS <- c(
  "VOTANTS", "ABSTENCIONS", "NULS", "VALIDS", "BLANCS", "CANDIDATURES", "CENS"
)

#' Llegeix els fulls de seccions del fitxer de les Corts
#'
#' @return Llista amb `seccions` (una fila per secció: codi_prov, municipi_gva,
#'   districte, seccio i totals) i `vots` (format llarg: una fila per secció i
#'   candidatura).
read_corts_seccions <- function(path) {
  fulls <- purrr::imap(FULLS_CORTS, \(prov, full) {
    x <- readODS::read_ods(path, sheet = full, skip = 1, col_types = NA, .name_repair = "minimal")
    x <- tibble::as_tibble(x)
    falten <- setdiff(c("MUNICIPI", "DISTRICTE", "SECCIÓ", COLS_TOTALS_CORTS), names(x))
    if (length(falten) > 0) {
      stop("Falten columnes al full ", full, ": ", paste(falten, collapse = ", "), call. = FALSE)
    }
    x |>
      dplyr::filter(!is.na(MUNICIPI), !grepl("^Total", MUNICIPI)) |>
      dplyr::mutate(
        codi_prov = prov,
        districte = sprintf("%02d", as.integer(DISTRICTE)),
        seccio = sprintf("%03d", as.integer(.data[["SECCIÓ"]]))
      )
  })
  cands <- purrr::map(fulls, \(x) {
    setdiff(names(x), c("MUNICIPI", "COMARCA", "DISTRICTE", "SECCIÓ", "codi_prov",
                        "districte", "seccio", COLS_TOTALS_CORTS))
  })
  vots <- purrr::map2(fulls, cands, \(x, cs) {
    x |>
      dplyr::select(codi_prov, municipi_gva = MUNICIPI, districte, seccio, dplyr::all_of(cs)) |>
      tidyr::pivot_longer(dplyr::all_of(cs), names_to = "sigles", values_to = "vots") |>
      dplyr::mutate(vots = as.numeric(vots))
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(!is.na(vots))
  seccions <- purrr::map(fulls, \(x) {
    x |>
      dplyr::transmute(
        codi_prov, municipi_gva = MUNICIPI, districte, seccio,
        cens = as.numeric(CENS), votants = as.numeric(VOTANTS),
        vots_nuls = as.numeric(NULS), vots_valids = as.numeric(VALIDS),
        vots_blanc = as.numeric(BLANCS), vots_candidatures = as.numeric(CANDIDATURES),
        abstencio = as.numeric(ABSTENCIONS)
      )
  }) |>
    purrr::list_rbind()

  incoherents <- seccions |>
    dplyr::filter(
      votants != vots_valids + vots_nuls |
        vots_valids != vots_candidatures + vots_blanc |
        cens != votants + abstencio
    )
  if (nrow(incoherents) > 0) {
    stop(nrow(incoherents), " seccions amb totals incoherents a ", basename(path), call. = FALSE)
  }
  list(seccions = dplyr::select(seccions, -abstencio), vots = vots)
}

#' Variants normalitzades d'un nom de municipi per comparar-lo amb un altre
#'
#' Separa els noms bilingües ("Elx / Elche"), anteposa l'article posposat
#' ("Campello, el" -> "el Campello") i treu accents, espais i signes.
variants_municipi <- function(nom) {
  parts <- trimws(unlist(strsplit(nom, "/")))
  parts <- c(
    parts,
    sub("^(.*), (l')$", "\\2\\1", parts),
    sub("^(.*), (el|la|els|les|los|las)$", "\\2 \\1", parts)
  )
  unique(tolower(gsub("[^[:alnum:]]", "", iconv(parts, to = "ASCII//TRANSLIT"))))
}

#' Codi INE de cada municipi a partir del nom
#'
#' @param noms Taula codi_prov, municipi_gva.
#' @param municipis Referència codi_prov, codi_mun, municipi (Ministeri de
#'   l'Interior).
#' @param manual Taula codi_prov, municipi_gva, codi_mun per als noms que no
#'   coincideixen (p. ex. grafies diferents: "Alfarb" i "Alfarp").
#' @return `noms` amb codi_mun. Falla si algun nom queda sense codi o en té
#'   més d'un.
codifica_municipis <- function(noms, municipis, manual) {
  noms <- dplyr::distinct(noms, codi_prov, municipi_gva)
  ref <- municipis |>
    dplyr::rowwise() |>
    dplyr::reframe(codi_prov, codi_mun, k = variants_municipi(municipi))
  auto <- noms |>
    dplyr::rowwise() |>
    dplyr::reframe(codi_prov, municipi_gva, k = variants_municipi(municipi_gva)) |>
    dplyr::inner_join(ref, by = c("codi_prov", "k"), relationship = "many-to-many") |>
    dplyr::distinct(codi_prov, municipi_gva, codi_mun) |>
    dplyr::anti_join(manual, by = c("codi_prov", "municipi_gva"))
  out <- dplyr::bind_rows(auto, dplyr::select(manual, codi_prov, municipi_gva, codi_mun)) |>
    dplyr::semi_join(noms, by = c("codi_prov", "municipi_gva"))
  ambigus <- out |> dplyr::filter(dplyr::n() > 1, .by = c(codi_prov, municipi_gva))
  if (nrow(ambigus) > 0) {
    stop("Municipis amb més d'un codi: ", paste(unique(ambigus$municipi_gva), collapse = ", "),
      call. = FALSE
    )
  }
  sense <- dplyr::anti_join(noms, out, by = c("codi_prov", "municipi_gva"))
  if (nrow(sense) > 0) {
    stop("Municipis sense codi (afegiu-los a la taula manual): ",
      paste0(sense$municipi_gva, " (", sense$codi_prov, ")", collapse = ", "),
      call. = FALSE
    )
  }
  dplyr::left_join(noms, out, by = c("codi_prov", "municipi_gva"))
}
