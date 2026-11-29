test_that("mida_municipi classifica per trams (límit inferior inclòs)", {
  m <- mida_municipi(c(50, 999, 1000, 4999, 20000, 99999, 500000, 3e6))
  expect_equal(as.character(m), c(
    "< 1.000", "< 1.000", "1.000-5.000", "1.000-5.000", "20.000-50.000",
    "50.000-100.000", "500.000 o més", "500.000 o més"
  ))
  expect_true(is.ordered(m))
  expect_equal(levels(m), ETIQUETES_MIDA)
  expect_true(is.na(mida_municipi(NA)))
})

test_that("resum_per_grup dona mitjana ponderada, seccions i municipis", {
  d <- tibble::tibble(
    codi_prov = "01", codi_mun = c("001", "001", "002", "003"),
    mida = factor(c("A", "A", "A", "B")),
    y = c(1, 3, 5, NA), cens_23 = c(1, 1, 2, 1)
  )
  r <- resum_per_grup(d, "mida", "y")
  expect_equal(as.character(r$categoria), "A")
  expect_equal(r$mitjana, 3.5)
  expect_equal(r$n, 3)
  expect_equal(r$n_municipis, 2)
})

adrh_municipis <- function() {
  f <- tempfile(fileext = ".csv")
  writeLines(c(
    "Municipios;Distritos;Secciones;Indicadores demográficos;Periodo;Total",
    "08001 X;;;Población;2024;12.345",
    "08001 X;D;;Población;2024;6.000",
    "08001 X;D;0800101001 X;Población;2024;1.500",
    "08002 Y;;;Población;2024;",
    "08003 Z;;;Población;2023;10"
  ), f, useBytes = TRUE)
  f
}
ind_pob <- tibble::tibble(indicador_ine = "Población", variable = "poblacio")

test_that("read_ine_adrh llegeix els totals municipals amb codi de 5 dígits", {
  d <- read_ine_adrh(adrh_municipis(), 2024, ind_pob, nivell = "municipi")
  expect_named(d, c("codi_municipi", "variable", "valor", "periode"))
  expect_equal(d$codi_municipi, c("08001", "08002"))
  expect_equal(d$valor, c(12345, NA))
})

test_that("read_ine_adrh per secció ignora les files municipals", {
  d <- read_ine_adrh(adrh_municipis(), 2024, ind_pob)
  expect_equal(d$codi_seccio, "0800101001")
  expect_equal(d$valor, 1500)
})

test_that("read_sociodem_dir funciona al nivell municipal", {
  dir <- tempfile()
  dir.create(dir)
  file.copy(adrh_municipis(), file.path(dir, "demo.csv"))
  w <- read_sociodem_dir(dir, 2024, ind_pob, nivell = "municipi")
  expect_equal(w$codi_municipi, c("08001", "08002"))
  expect_equal(w$poblacio, c(12345, NA))
})

test_that("read_ine_adrh rebutja nivells desconeguts", {
  expect_error(read_ine_adrh(adrh_municipis(), 2024, ind_pob, nivell = "barri"))
})
