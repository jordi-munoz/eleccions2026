# Lectors dels resultats per mesa del Parlament Basc i del Parlament de Navarra -
#
# Parlament Basc 2024 (Gobierno Vasco, Cas-csv/MesPv24_c.csv): CSV ";" en
# latin1, una fila per mesa.
#   fila 1       títol i, a partir de la columna 14, el nom de cada candidatura
#                (repetit a les tres columnes del seu bloc)
#   fila 2       capçalera: TH (territori), Municipio, Cod Municipio, Distrito,
#                Sección, Mesa, Censo, Votos, Nulos, Válidos, Blancos,
#                Votos Candidaturas, Abstención i, per candidatura, vots, % sobre
#                candidatures i % sobre vàlids
#   resta        una fila per mesa (els codis porten un tabulador al davant; les
#                caselles buides són zeros)
# Parlament de Navarra 2023 (Gobierno de Navarra, navarra-2023.csv): CSV ","
# en UTF-8, una fila per mesa amb Codmun (INE), Mesa ("districte-secció-mesa"),
# Censo_Total, Votos_Totales, Votos_Nulos, Votos_Blancos i una columna per
# candidatura. El municipi 990 ("Residentes ausentes") és el vot de l'exterior
# i es descarta.
#
# Tots dos retornen una llista amb `seccions` (una fila per secció: codi_seccio,
# territori, cens, votants, nuls, blancs, vots a candidatures i vàlids) i `vots`
# (format llarg: codi_seccio, sigles, vots).

#' Codi de província a partir del nom del territori històric
PROV_TERRITORI_BASC <- c("Álava" = "01", "Araba" = "01", "Gipuzkoa" = "20", "Bizkaia" = "48")

#' Agrega mesa -> secció i comprova la coherència dels totals
#'
#' @param mesas Una fila per mesa amb codi_seccio, codi_prov, codi_mun,
#'   districte, seccio, municipi i els totals.
#' @param vots Format llarg per mesa: codi_seccio, sigles, vots.
agrega_mesas_autonomiques <- function(mesas, vots, font) {
  incoherents <- mesas |>
    dplyr::filter(
      votants != vots_valids + vots_nuls |
        vots_valids != vots_candidatures + vots_blanc |
        votants > cens
    )
  if (nrow(incoherents) > 0) {
    stop(nrow(incoherents), " meses amb totals incoherents a ", font, call. = FALSE)
  }
  suma <- vots |> dplyr::summarise(suma = sum(vots), .by = mesa_id)
  no_quadren <- mesas |>
    dplyr::left_join(suma, by = "mesa_id") |>
    dplyr::filter(dplyr::coalesce(suma, 0) != vots_candidatures)
  if (nrow(no_quadren) > 0) {
    stop(nrow(no_quadren), " meses on els vots per candidatura no quadren a ", font, call. = FALSE)
  }
  claus <- c("codi_seccio", "codi_prov", "codi_mun", "districte", "seccio")
  list(
    seccions = mesas |>
      dplyr::summarise(
        municipi = dplyr::first(municipi),
        dplyr::across(c(cens, votants, vots_nuls, vots_blanc, vots_candidatures, vots_valids), sum),
        n_meses = dplyr::n(),
        .by = dplyr::all_of(claus)
      ),
    vots = vots |>
      dplyr::left_join(dplyr::select(mesas, mesa_id, codi_seccio), by = "mesa_id") |>
      dplyr::summarise(vots = sum(vots), .by = c(codi_seccio, sigles))
  )
}

#' Llegeix el fitxer de resultats per mesa del Parlament Basc
read_parlament_basc <- function(path) {
  cap <- strsplit(iconv(readLines(path, n = 1, encoding = "latin1"), "latin1", "UTF-8"), ";")[[1]]
  x <- readr::read_delim(path,
    delim = ";", col_names = FALSE, skip = 2,
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "latin1"), trim_ws = TRUE, progress = FALSE
  )
  if (ncol(x) < 16 || ncol(x) != length(cap)) {
    stop("Format inesperat a ", basename(path), call. = FALSE)
  }
  num <- function(v) as.numeric(dplyr::if_else(is.na(v) | v == "", "0", v))
  net <- function(v) gsub("[^0-9A-Za-z]", "", v)
  territori <- x$X1
  if (any(!territori %in% names(PROV_TERRITORI_BASC))) {
    stop("Territoris desconeguts: ", paste(setdiff(territori, names(PROV_TERRITORI_BASC)), collapse = ", "),
      call. = FALSE
    )
  }
  mesas <- tibble::tibble(
    mesa_id = seq_len(nrow(x)),
    codi_prov = unname(PROV_TERRITORI_BASC[territori]),
    codi_mun = sprintf("%03d", as.integer(net(x$X3))),
    districte = sprintf("%02d", as.integer(net(x$X4))),
    seccio = sprintf("%03d", as.integer(net(x$X5))),
    municipi = x$X2,
    cens = num(x$X7), votants = num(x$X8), vots_nuls = num(x$X9),
    vots_valids = num(x$X10), vots_blanc = num(x$X11), vots_candidatures = num(x$X12)
  ) |>
    dplyr::mutate(codi_seccio = paste0(codi_prov, codi_mun, districte, seccio))
  inici <- seq(14, ncol(x), by = 3)
  vots <- purrr::map(inici, \(i) {
    tibble::tibble(mesa_id = mesas$mesa_id, sigles = cap[i], vots = num(x[[i]]))
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(vots > 0)
  agrega_mesas_autonomiques(mesas, vots, basename(path))
}

#' Llegeix el fitxer de resultats per mesa del Parlament de Navarra
read_parlament_navarra <- function(path) {
  x <- readr::read_csv(path, col_types = readr::cols(.default = "c"), progress = FALSE)
  names(x) <- sub("^\ufeff", "", names(x))
  falten <- setdiff(c("Codmun", "Municipio", "Mesa", "Censo_Total", "Votos_Totales",
                      "Votos_Nulos", "Votos_Blancos"), names(x))
  if (length(falten) > 0) {
    stop("Falten columnes a ", basename(path), ": ", paste(falten, collapse = ", "), call. = FALSE)
  }
  partits <- names(x)[(match("Votos_Blancos", names(x)) + 1):ncol(x)]
  x <- dplyr::filter(x, as.integer(Codmun) != 990) # vot de l'exterior
  num <- function(v) as.numeric(v)
  parts_mesa <- stringr::str_match(x$Mesa, "^(\\d+)-(\\d+)-")
  if (anyNA(parts_mesa[, 1])) stop("Codis de mesa inesperats a ", basename(path), call. = FALSE)
  mesas <- tibble::tibble(
    mesa_id = seq_len(nrow(x)),
    codi_prov = "31",
    codi_mun = sprintf("%03d", as.integer(x$Codmun)),
    districte = sprintf("%02d", as.integer(parts_mesa[, 2])),
    seccio = sprintf("%03d", as.integer(parts_mesa[, 3])),
    municipi = x$Municipio,
    cens = num(x$Censo_Total), votants = num(x$Votos_Totales),
    vots_nuls = num(x$Votos_Nulos), vots_blanc = num(x$Votos_Blancos)
  )
  vots <- purrr::map(partits, \(p) {
    tibble::tibble(mesa_id = mesas$mesa_id, sigles = p, vots = num(x[[p]]))
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(vots > 0)
  suma <- vots |> dplyr::summarise(s = sum(vots), .by = mesa_id)
  mesas <- mesas |>
    dplyr::left_join(suma, by = "mesa_id") |>
    dplyr::mutate(
      vots_candidatures = dplyr::coalesce(s, 0),
      vots_valids = vots_candidatures + vots_blanc,
      codi_seccio = paste0(codi_prov, codi_mun, districte, seccio)
    ) |>
    dplyr::select(-s)
  agrega_mesas_autonomiques(mesas, vots, basename(path))
}
