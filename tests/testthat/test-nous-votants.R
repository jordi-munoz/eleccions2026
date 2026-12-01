# Estimació dels nous votants ----------------------------------------------------

test_that("pesos_cohort assigna la fracció de cada any de naixement", {
  # Cohort 24-7-2005 a 29-11-2008, edats a l'1-1-2026
  p <- pesos_cohort(16:21, "2005-07-24", "2008-11-29", 2026)
  expect_equal(p[1], 0) # 16 anys: nascuts el 2009
  expect_equal(p[2], 334 / 366) # 17 anys: 2008, de traspàs
  expect_equal(p[3:4], c(1, 1))
  expect_equal(p[5], 161 / 365) # 20 anys: 2005, del 24-7 al 31-12
  expect_equal(p[6], 0)
})

test_that("naix_limit_18 resta 18 anys a la data", {
  expect_equal(naix_limit_18("2026-11-29"), as.Date("2008-11-29"))
  expect_equal(naix_limit_18("2023-07-23") + 1, as.Date("2005-07-24"))
})

test_that("edat_simple llegeix les etiquetes de l'INE", {
  expect_equal(
    edat_simple(c("0 años", "1 año", "18 años", "100 y más años", "Todas las edades")),
    c(0L, 1L, 18L, NA, NA)
  )
})

test_that("pesos_grups_municipi pondera per la població de cada edat", {
  edat_mun <- tibble::tibble(
    codi_municipi = "08019", edat = 15:24,
    n = c(0, 0, 10, 10, 10, 10, 10, 0, 0, 0)
  )
  pesos <- setNames(c(0, 0, 0.5, 1, 1, 0.5, 0, 0, 0, 0), 15:24)
  w <- pesos_grups_municipi(edat_mun, pesos)
  expect_equal(w$pes_15_19, 25 / 30)
  expect_equal(w$pes_20_24, 5 / 20)
})

test_that("rati_estrangers_cohort compara la cohort amb tota la població", {
  nac <- tibble::tibble(
    codi = "08", edat = c(NA, 18L, 19L),
    total = c(1000, 50, 50), estrangera = c(100, 10, 20)
  )
  r <- rati_estrangers_cohort(nac, setNames(c(1, 1), 18:19))
  expect_equal(r$pct_estr_cohort, 30)
  expect_equal(r$rati_estr, 3)
})
