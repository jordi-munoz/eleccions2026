# Lector de les Corts Valencianes (fitxer .ods de la Generalitat) -------------

test_that("variants_municipi normalitza noms bilingües i articles posposats", {
  expect_true("elcampello" %in% variants_municipi("Campello, el"))
  expect_true("lalfasdelpi" %in% variants_municipi("Alfàs del Pi, l'"))
  expect_true(all(c("elx", "elche") %in% variants_municipi("Elx / Elche")))
  expect_true("elcampello" %in% variants_municipi("El Campello"))
})

test_that("codifica_municipis usa la taula manual i falla si en queda algun", {
  municipis <- tibble::tibble(
    codi_prov = c("03", "03", "46"), codi_mun = c("065", "050", "026"),
    municipi = c("Elche/Elx", "El Campello", "Alfarp")
  )
  noms <- tibble::tibble(
    codi_prov = c("03", "03", "46"),
    municipi_gva = c("Elx / Elche", "Campello, el", "Alfarb")
  )
  manual <- tibble::tibble(codi_prov = "46", municipi_gva = "Alfarb", codi_mun = "026")
  r <- codifica_municipis(noms, municipis, manual)
  expect_equal(r$codi_mun, c("065", "050", "026"))
  expect_error(codifica_municipis(noms, municipis, manual[0, ]), "Alfarb")
})

test_that("read_corts_seccions llegeix els tres fulls i descarta els totals", {
  full <- function(muni, total = 100) {
    data.frame(
      MUNICIPI = c("ELECCIONS AUTONÒMIQUES 2023", "MUNICIPI", "Total Província", muni),
      COMARCA = c("", "COMARCA", "", "1"), DISTRICTE = c("", "DISTRICTE", "", "1"),
      `SECCIÓ` = c("", "SECCIÓ", "", "2"),
      VOTANTS = c("", "VOTANTS", "999", "80"), ABSTENCIONS = c("", "ABSTENCIONS", "", "20"),
      NULS = c("", "NULS", "", "4"), VALIDS = c("", "VALIDS", "", "76"),
      BLANCS = c("", "BLANCS", "", "6"), CANDIDATURES = c("", "CANDIDATURES", "", "70"),
      CENS = c("", "CENS", "", "100"), PP = c("", "PP", "", "40"), PSOE = c("", "PSOE", "", "30"),
      check.names = FALSE
    )
  }
  f <- tempfile(fileext = ".ods")
  fulls <- list(full("Agost"), full("Benicàssim / Benicasim"), full("Alfarb"))
  names(fulls) <- names(FULLS_CORTS)
  readODS::write_ods(fulls, f, col_names = FALSE)
  r <- read_corts_seccions(f)
  expect_equal(nrow(r$seccions), 3)
  expect_equal(r$seccions$codi_prov, c("03", "12", "46"))
  expect_equal(r$seccions$seccio, rep("002", 3))
  expect_equal(r$seccions$vots_valids, rep(76, 3))
  expect_equal(sum(r$vots$vots), 3 * 70)
})
