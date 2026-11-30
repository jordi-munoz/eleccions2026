# Fixtures en el format CSV d'escrutini de 2026 --------------------------------

n8 <- function(x) formatC(x, width = 8, flag = "0")

#' Línia d'una mesa: `cands` és una llista de c(codi, sigles, vots)
linia_escrutini <- function(prov = "08", mun = "001", mesa = "A", cens = 100,
                            votants = 80, blanc = 2, nuls = 3,
                            cands = list(
                              c("0001", "PSOE", 45), c("0007", "PP", 30)
                            ),
                            n_blocs = 4) {
  blocs <- vapply(cands, \(c) {
    paste(c[1], c[2], n8(c[3]), "00000", sep = ";")
  }, "")
  buits <- rep("0000;;00000000;00000", n_blocs - length(cands))
  paste0(
    paste(
      "2611300312", "09", prov, "9", mun, "01", "001", mesa,
      paste0(prov, mun, "01001", mesa), "99", "99", "00001",
      n8(cens), n8(cens), "10000", n8(votants), "00000",
      n8(cens - votants), "00000", n8(blanc), "00000", n8(nuls), "00000",
      sep = ";"
    ),
    ";", paste(c(blocs, buits), collapse = ";"), ";"
  )
}

escriu_csv <- function(dir, nom, linies) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, nom)
  writeLines(linies, path, useBytes = TRUE)
  path
}

test_that("read_escrutini_mesas llegeix meses i vots per candidatura", {
  f <- escriu_csv(tempfile(), "mesas_escrutinio_2_X.csv", c(
    linia_escrutini(mesa = "A"),
    linia_escrutini(mesa = "B", votants = 50, blanc = 0, nuls = 0, cands = list(
      c("0001", "PSOE", 20), c("0006", "VOX", 30)
    ))
  ))
  r <- read_escrutini_mesas(f)
  expect_equal(nrow(r$mesas), 2)
  expect_equal(r$mesas$codi_seccio, rep("0800101001", 2))
  expect_equal(r$mesas$codi_mesa, c("0800101001A", "0800101001B"))
  expect_equal(r$mesas$vots_valids, c(77, 50))
  expect_equal(r$mesas$vots_candidatures, c(75, 50))
  expect_equal(r$mesas$pct_escrutat, c(100, 100))
  expect_equal(nrow(r$vots), 4)
  expect_equal(sum(r$vots$vots), 125)
  expect_false(any(r$vots$codi_candidatura == "0000"))
})

test_that("read_escrutini_mesas falla amb massa pocs camps", {
  f <- escriu_csv(tempfile(), "mesas_escrutinio_2_X.csv", "a;b;c;d;e;f;g;h;i")
  expect_error(read_escrutini_mesas(f), "camps")
})

test_that("read_escrutini_dir uneix fitxers i valida la coherència", {
  d <- tempfile()
  escriu_csv(d, "mesas_escrutinio_2_A.csv", linia_escrutini(prov = "08"))
  escriu_csv(d, "mesas_escrutinio_2_B.csv", linia_escrutini(prov = "17"))
  escriu_csv(d, "candidaturas_2.csv", "0001;0001;PSOE;PSOE")
  r <- read_escrutini_dir(d)
  expect_equal(nrow(r$mesas), 2)
  expect_setequal(r$vots$codi_prov, c("08", "17"))
})

test_that("read_escrutini_dir detecta errors", {
  expect_error(read_escrutini_dir(tempdir()), "No hi ha fitxers")

  d1 <- tempfile()
  escriu_csv(d1, "mesas_escrutinio_2_A.csv", c(
    linia_escrutini(prov = "08"), linia_escrutini(prov = "17")
  ))
  expect_error(read_escrutini_dir(d1), "més d'una província")

  d2 <- tempfile()
  escriu_csv(d2, "mesas_escrutinio_2_A.csv", linia_escrutini())
  escriu_csv(d2, "mesas_escrutinio_2_B.csv", linia_escrutini())
  expect_error(read_escrutini_dir(d2), "duplicades")

  d3 <- tempfile()
  escriu_csv(d3, "mesas_escrutinio_2_A.csv", linia_escrutini(blanc = 0))
  expect_error(read_escrutini_dir(d3), "no sumen")
})

test_that("read_candidatures_csv llegeix codi, agrupació, sigles i nom", {
  f <- escriu_csv(tempfile(), "candidaturas_2.csv", c(
    "0041;0001;PSC   ;PARTIT DELS SOCIALISTES DE CATALUNYA   ;",
    "0007;0007;PP;PARTIDO POPULAR;"
  ))
  c26 <- read_candidatures_csv(f)
  expect_equal(c26$codi_candidatura, c("0041", "0007"))
  expect_equal(c26$codi_agrupacio, c("0001", "0007"))
  expect_equal(c26$sigles, c("PSC", "PP"))
  expect_equal(c26$nom[1], "PARTIT DELS SOCIALISTES DE CATALUNYA")
})

#' Línia de totals: `cands` és una llista de c(codi, sigles, vots)
linia_totals <- function(ambit, prov, meses, cens, votants, blanc, nuls,
                         cands) {
  blocs <- vapply(cands, \(c) {
    paste(c[1], c[2], n8(c[3]), "00000", "000", sep = ";")
  }, "")
  paste0(
    paste(
      "2611300312", ambit, "09", prov, "9", "Nom", meses, n8(cens), n8(cens),
      "10000", n8(votants), "00000", n8(cens - votants), "00000", n8(blanc),
      "00000", n8(nuls), "00000", "000", "0000", "0000", "00000000",
      sep = ";"
    ),
    ";", paste(blocs, collapse = ";"), ";0000;;00000000;00000;000;"
  )
}

test_that("read_totals_escrutini i valida_escrutini comproven les sumes", {
  d <- tempfile()
  escriu_csv(d, "mesas_escrutinio_2_A.csv", linia_escrutini())
  escrutini <- read_escrutini_dir(d)
  cands <- list(c("0001", "PSOE", 45), c("0007", "PP", 30))
  bo <- escriu_csv(tempfile(), "totales.csv", c(
    linia_totals("TO", "99", "00001", 100, 80, 2, 3, cands),
    linia_totals("PR", "08", "00001", 100, 80, 2, 3, cands)
  ))
  t1 <- read_totals_escrutini(bo)
  expect_equal(t1$ambits$ambit, c("TO", "PR"))
  expect_equal(t1$ambits$vots_blanc, c(2, 2))
  expect_equal(nrow(t1$vots), 4)
  expect_equal(nrow(valida_escrutini(escrutini, t1)), 0)

  dolent <- escriu_csv(tempfile(), "totales.csv", linia_totals(
    "PR", "08", "00001", 100, 81, 2, 3,
    list(c("0001", "PSOE", 46), c("0007", "PP", 30))
  ))
  dif <- valida_escrutini(escrutini, read_totals_escrutini(dolent))
  expect_setequal(dif$concepte, c("votants", "vots_0001"))
})
