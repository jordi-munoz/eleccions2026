# Fixtures en el format dels cubs de l'IBESTAT ---------------------------------

cub_csv <- function(files, candidatures = FALSE) {
  cap <- c(
    "TERRITORIO#es", "TERRITORIO#ca", "TERRITORIO_CODE", "MEDIDAS#es",
    "MEDIDAS#ca", "MEDIDAS_CODE",
    if (candidatures) c("CANDIDATURA#es", "CANDIDATURA#ca", "CANDIDATURA_CODE"),
    "OBS_VALUE"
  )
  f <- tempfile(fileext = ".csv")
  writeLines(c(paste(cap, collapse = ","), files), f, useBytes = TRUE)
  f
}

#' Files de participació d'un territori: codi, nom i mesures
fila_part <- function(codi, nom, cens, votants, valids, nuls, blanc, cand) {
  m <- c(
    ELECTORES = cens, VOTANTES = votants, VOTOS_VALIDOS = valids,
    VOTOS_NULOS = nuls, VOTOS_VALIDOS_BLANCO = blanc,
    VOTOS_VALIDOS_CANDIDATURA = cand
  )
  paste(nom, nom, codi, names(m), names(m), names(m), m, sep = ",")
}
fila_cand <- function(codi, cand, vots) {
  paste("x", "x", codi, "v", "v", "VOTOS_VALIDOS_CANDIDATURA",
    cand, cand, "c", vots,
    sep = ","
  )
}

S1 <- "20230528_07001_D01_S001"
S2 <- "20230528_07024_D01_S001"

participacio_test <- function(votants_s2 = 80) {
  read_ibestat_cub(cub_csv(c(
    fila_part(S1, "Districte 01 Secció 001 - Alaró", 200, 150, 148, 2, 8, 140),
    fila_part(
      S2, "Districte 01 Secció 001 - Formentera", 100, votants_s2, 79, 1, 4, 75
    ),
    fila_part("07001", "Alaró", 200, 150, 148, 2, 8, 140),
    fila_part("ES532", "Mallorca", 210, 151, 149, 2, 8, 141),
    fila_part("ES532_RA", "Vot CERA Mallorca", 10, 1, 1, 0, 0, 1),
    fila_part("ES531_071", "Formentera", 100, 80, 79, 1, 4, 75)
  )))
}
candidatures_test <- function(vots_pp_s1 = 90) {
  read_ibestat_cub(cub_csv(c(
    fila_cand(S1, "Partido Popular (PP)", vots_pp_s1),
    fila_cand(S1, "Sa Unió de Formentera (PP-Compromís) (SA UNIÓ)", 50),
    fila_cand(S1, "Total", 140),
    fila_cand(S2, "Partido Popular (PP)", 75),
    fila_cand(S2, "Vox (VOX)", ""),
    fila_cand("ES532", "Partido Popular (PP)", 141)
  ), candidatures = TRUE))
}
municipis_illa_test <- tibble::tibble(
  codi_mun = c("001", "024"), illa = c("mallorca", "formentera")
)

test_that("read_ibestat_cub llegeix el cub i el valor com a número", {
  p <- participacio_test()
  expect_named(p, c("territori", "nom_territori", "mesura", "valor"))
  expect_equal(p$valor[p$territori == S1 & p$mesura == "ELECTORES"], 200)
  cands <- candidatures_test()
  expect_true("candidatura" %in% names(cands))
  expect_true(is.na(cands$valor[cands$candidatura == "Vox (VOX)"]))
})

test_that("read_ibestat_cub falla si no és un cub de l'IBESTAT", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("A,B", "1,2"), f)
  expect_error(read_ibestat_cub(f), "Format inesperat")
})

test_that("codi_seccio_ibestat només reconeix seccions", {
  expect_equal(
    codi_seccio_ibestat(c(S1, "20230528_07001_D01", paste0(S1, "_MA"), "ES53")),
    c("0700101001", NA, NA, NA)
  )
})

test_that("sigles_ibestat agafa el darrer parèntesi", {
  expect_equal(
    sigles_ibestat(c(
      "Partido Popular (PP)",
      "Sa Unió de Formentera (PP-Compromís) (SA UNIÓ)", "Sense sigles"
    )),
    c("PP", "SA UNIÓ", "Sense sigles")
  )
})

test_that("seccions_illes construeix les seccions i els vots", {
  r <- seccions_illes(participacio_test(), candidatures_test())
  s <- r$seccions
  expect_equal(s$codi_seccio, c("0700101001", "0702401001"))
  expect_equal(s$municipi, c("Alaró", "Formentera"))
  expect_equal(s$codi_mun, c("001", "024"))
  expect_equal(s$cens, c(200, 100))
  expect_equal(s$vots_blanc, c(8, 4))
  expect_equal(nrow(r$vots), 3) # sense el total ni els valors no disponibles
  expect_equal(sort(unique(r$vots$sigles)), c("PP", "SA UNIÓ"))
})

test_that("seccions_illes detecta totals incoherents", {
  expect_error(
    seccions_illes(participacio_test(votants_s2 = 81), candidatures_test()),
    "incoherents"
  )
  expect_error(
    seccions_illes(participacio_test(), candidatures_test(vots_pp_s1 = 91)),
    "no sumen"
  )
})

test_that("valida_illes compara les seccions més el CERA amb l'illa", {
  p <- participacio_test()
  s <- seccions_illes(p, candidatures_test())$seccions
  expect_equal(nrow(valida_illes(s, p, municipis_illa_test)), 0)
  s$cens[1] <- 199
  dif <- valida_illes(s, p, municipis_illa_test)
  expect_equal(dif$illa, "mallorca")
  expect_equal(dif$concepte, "cens")
})

test_that("agrupa_per_illa posa l'illa com a unitat territorial", {
  df <- tibble::tibble(
    codi_seccio = c("0700101001", "0702401001"), codi_prov = "07"
  )
  r <- agrupa_per_illa(df, municipis_illa_test,
    noms = c(mallorca = "Mallorca", formentera = "Formentera")
  )
  expect_equal(r$codi_prov, c("mallorca", "formentera"))
  expect_equal(r$provincia, c("Mallorca", "Formentera"))
  expect_error(
    agrupa_per_illa(
      tibble::tibble(codi_seccio = "0709901001"), municipis_illa_test, c()
    ),
    "sense illa"
  )
})
