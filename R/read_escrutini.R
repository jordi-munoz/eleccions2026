# Lectors dels resultats d'escrutini per mesa (format CSV ";", 2026) ----------
#
# Fitxers mesas_escrutinio_<elecció>_<província>.csv. Cada línia és una mesa:
#   camp 1       data i hora del fitxer (AAMMDDHHMM)
#   camps 2-3    comunitat (codi MIR) i província
#   camps 5-8    municipi, districte, secció i mesa
#   camp 9       codi complet de la mesa
#   camp 13/14   cens (INE) / cens escrutat
#   camp 15      % escrutat (centèsimes)
#   camp 16      votants
#   camp 18      abstenció
#   camp 20/21   vots en blanc / % sobre vàlids
#   camp 22/23   vots nuls / % sobre votants
#   camps 24...  blocs de 4 camps per candidatura: codi, sigles, vots, %
#                (els blocs sense candidatura tenen el codi "0000")
# No inclou les meses del CERA.
#
# Fitxer candidaturas_<elecció>.csv: codi de candidatura; codi d'agrupació
# estatal (p. ex. 0001 agrupa totes les candidatures del PSOE); sigles; nom.

#' Llegeix un fitxer d'escrutini per mesa
#'
#' @param path Fitxer CSV.
#' @return Llista amb `mesas` (una fila per mesa) i `vots` (format llarg:
#'   una fila per mesa i candidatura amb vots).
read_escrutini_mesas <- function(path) {
  # fread és molt més ràpid que readr per a fitxers amb ~340 columnes
  raw <- data.table::fread(
    path,
    sep = ";", header = FALSE, colClasses = "character",
    encoding = "UTF-8", strip.white = TRUE, showProgress = FALSE
  )
  data.table::setnames(raw, paste0("X", seq_along(raw)))
  raw <- tibble::as_tibble(raw) |>
    dplyr::filter(!is.na(X9), X9 != "")
  if (ncol(raw) < 27) {
    stop("El fitxer ", basename(path), " té ", ncol(raw),
      " camps; se n'esperaven com a mínim 27.",
      call. = FALSE
    )
  }

  mesas <- raw |>
    dplyr::transmute(
      data_fitxer = as.POSIXct(X1, format = "%y%m%d%H%M", tz = "Europe/Madrid"),
      codi_ca = X2,
      codi_prov = X3,
      codi_mun = X5,
      districte = X6,
      seccio = X7,
      mesa = X8,
      codi_mesa = X9,
      cens_ine = as.numeric(X13),
      cens_escrutini = as.numeric(X14),
      pct_escrutat = as.numeric(X15) / 100,
      votants = as.numeric(X16),
      vots_blanc = as.numeric(X20),
      vots_nuls = as.numeric(X22)
    ) |>
    dplyr::mutate(
      vots_valids = votants - vots_nuls,
      vots_candidatures = vots_valids - vots_blanc
    ) |>
    add_codi_seccio()

  # Blocs de candidatura: columnes 24, 28, 32... (codi) i +2 (vots)
  inici <- seq(24, ncol(raw) - 3, by = 4)
  vots <- purrr::map(inici, \(i) {
    tibble::tibble(
      codi_mesa = raw$X9,
      codi_candidatura = raw[[i]],
      vots = as.numeric(raw[[i + 2]])
    ) |>
      dplyr::filter(!is.na(codi_candidatura), codi_candidatura != "0000")
  }) |>
    purrr::list_rbind() |>
    dplyr::inner_join(
      dplyr::select(mesas, codi_mesa, codi_seccio, codi_prov),
      by = "codi_mesa"
    )

  list(mesas = mesas, vots = vots)
}

#' Llegeix tots els fitxers d'escrutini per mesa d'una carpeta
#'
#' Comprova que no hi hagi meses duplicades, que cada fitxer sigui d'una sola
#' província i que els vots per candidatura sumin els vots a candidatures.
read_escrutini_dir <- function(dir) {
  files <- list.files(dir,
    pattern = "^mesas_escrutinio_.*[.]csv$", full.names = TRUE
  )
  if (length(files) == 0) {
    stop("No hi ha fitxers mesas_escrutinio_*.csv a ", dir, call. = FALSE)
  }
  parts <- purrr::map(files, read_escrutini_mesas)
  n_prov <- purrr::map_int(parts, \(p) dplyr::n_distinct(p$mesas$codi_prov))
  if (any(n_prov != 1)) {
    stop("Fitxers amb més d'una província: ",
      paste(basename(files)[n_prov != 1], collapse = ", "),
      call. = FALSE
    )
  }
  mesas <- purrr::map(parts, "mesas") |> purrr::list_rbind()
  vots <- purrr::map(parts, "vots") |> purrr::list_rbind()

  if (anyDuplicated(mesas$codi_mesa)) {
    stop("Hi ha meses duplicades entre fitxers", call. = FALSE)
  }
  check <- vots |>
    dplyr::summarise(v = sum(vots), .by = codi_mesa) |>
    dplyr::right_join(dplyr::select(mesas, codi_mesa, vots_candidatures),
      by = "codi_mesa"
    ) |>
    dplyr::mutate(v = dplyr::coalesce(v, 0))
  if (any(check$v != check$vots_candidatures)) {
    stop("Els vots per candidatura no sumen els vots a candidatures a ",
      sum(check$v != check$vots_candidatures), " meses",
      call. = FALSE
    )
  }
  list(mesas = mesas, vots = vots)
}

#' Llegeix el fitxer de candidatures (format CSV ";", 2026)
read_candidatures_csv <- function(path) {
  readr::read_delim(
    path,
    delim = ";", col_names = FALSE,
    col_types = readr::cols(.default = "c"),
    trim_ws = TRUE, progress = FALSE
  ) |>
    dplyr::transmute(
      codi_candidatura = X1,
      codi_agrupacio = X2,
      sigles = X3,
      nom = X4
    )
}

#' Llegeix el fitxer de totals d'escrutini (Estat, comunitats i províncies)
#'
#' Format: camps 1-22 de capçalera (camp 2 = àmbit TO/CM/PR, camp 4 = codi
#' de província, 7 = meses, 9 = cens escrutat, 11 = votants, 15 = blancs,
#' 17 = nuls) i, a partir del camp 23, blocs de 5 camps per candidatura:
#' codi, sigles, vots, % i escons.
#'
#' @return Llista amb `ambits` (una fila per àmbit) i `vots` (format llarg).
read_totals_escrutini <- function(path) {
  raw <- data.table::fread(
    path,
    sep = ";", header = FALSE, colClasses = "character",
    encoding = "UTF-8", strip.white = TRUE, showProgress = FALSE
  )
  data.table::setnames(raw, paste0("X", seq_along(raw)))
  raw <- tibble::as_tibble(raw)

  ambits <- raw |>
    dplyr::transmute(
      ambit = X2, codi_ca = X3, codi_prov = X4, nom = X6,
      n_meses = as.numeric(X7),
      cens_escrutini = as.numeric(X9),
      votants = as.numeric(X11),
      vots_blanc = as.numeric(X15),
      vots_nuls = as.numeric(X17)
    )

  inici <- seq(23, ncol(raw) - 4, by = 5)
  vots <- purrr::map(inici, \(i) {
    tibble::tibble(
      ambit = raw$X2, codi_ca = raw$X3, codi_prov = raw$X4,
      codi_candidatura = raw[[i]],
      vots = as.numeric(raw[[i + 2]])
    ) |>
      dplyr::filter(
        !is.na(codi_candidatura),
        !codi_candidatura %in% c("", "0000")
      )
  }) |>
    purrr::list_rbind()

  list(ambits = ambits, vots = vots)
}

#' Compara les sumes per província de les meses amb els totals oficials
#'
#' @param escrutini Sortida de read_escrutini_dir().
#' @param totals Sortida de read_totals_escrutini().
#' @return Taula de diferències (buida si tot quadra).
valida_escrutini <- function(escrutini, totals) {
  meses <- escrutini$mesas |>
    dplyr::summarise(
      n_meses = dplyr::n(),
      cens_escrutini = sum(cens_escrutini),
      votants = sum(votants),
      vots_blanc = sum(vots_blanc),
      vots_nuls = sum(vots_nuls),
      .by = codi_prov
    ) |>
    tidyr::pivot_longer(-codi_prov, names_to = "concepte", values_to = "meses")
  oficial <- totals$ambits |>
    dplyr::filter(ambit == "PR") |>
    dplyr::select(
      codi_prov, n_meses, cens_escrutini, votants, vots_blanc, vots_nuls
    ) |>
    tidyr::pivot_longer(-codi_prov,
      names_to = "concepte", values_to = "oficial"
    )

  cand_meses <- escrutini$vots |>
    dplyr::summarise(meses = sum(vots), .by = c(codi_prov, codi_candidatura)) |>
    dplyr::mutate(
      concepte = paste0("vots_", codi_candidatura),
      .keep = "unused"
    )
  cand_oficial <- totals$vots |>
    dplyr::filter(ambit == "PR") |>
    dplyr::transmute(codi_prov,
      concepte = paste0("vots_", codi_candidatura),
      oficial = vots
    )

  dplyr::bind_rows(
    dplyr::full_join(meses, oficial, by = c("codi_prov", "concepte")),
    dplyr::full_join(cand_meses, cand_oficial, by = c("codi_prov", "concepte"))
  ) |>
    dplyr::mutate(dplyr::across(c(meses, oficial), ~ dplyr::coalesce(.x, 0))) |>
    dplyr::filter(meses != oficial)
}
