test_that("nivells_partit ignora valors buits i NA i ordena", {
  cls <- tibble::tibble(partit = c("vox", NA, "", "pp", "salf", "pp"))
  expect_equal(nivells_partit(cls), c("pp", "salf", "vox"))
})

test_that("vots_candidatura_seccio suma per secció i classifica", {
  vots <- tibble::tibble(
    codi_seccio = c("A", "A", "A"),
    codi_candidatura = c("c1", "c1", "c2"),
    vots = c(3, 4, 5)
  )
  cls <- tibble::tibble(
    codi_candidatura = c("c1", "c2"), codi_acum_nacional = c("N1", "N2"),
    sigles = c("X", "Y"), grup = c("psoe", "dreta"), partit = c(NA, "pp")
  )
  r <- vots_candidatura_seccio(vots, cls, col_agrupacio = "codi_acum_nacional")
  expect_equal(r$vots, c(7, 5))
  expect_equal(r$codi_agrupacio, c("N1", "N2"))
  expect_equal(names(r)[ncol(r)], "vots")
})

test_that("seccions_mir calcula blancs, nuls i altres dretes amb SALF", {
  mesas <- tibble::tibble(
    codi_seccio = "X", codi_prov = "08", codi_mun = "001", districte = "01",
    seccio = "001", cens_escrutini = 100, votants_avanc1 = NA_real_,
    votants_avanc2 = NA_real_, votants = 80, vots_valids = 75,
    vots_blanc = 5, vots_nuls = 5
  )
  vots_grup <- tibble::tibble(
    codi_seccio = "X", vots_esquerres_sense_psoe = 10, vots_psoe = 20,
    vots_dreta = 20, vots_extrema_dreta = 15, vots_altres = 5
  )
  vots_partit <- tibble::tibble(
    codi_seccio = "X", vots_pp = 15, vots_salf = 3, vots_vox = 12
  )
  s <- seccions_mir(mesas, vots_grup, vots_partit)
  expect_equal(s$pct_blanc, 100 * 5 / 75)
  expect_equal(s$pct_nuls, 100 * 5 / 80)
  expect_equal(s$pct_altres_dretes, 100 * (35 - 15 - 3 - 12) / 75)
  expect_true(is.na(s$part_18h))
  expect_false("pct_valids" %in% names(s))
})

test_that("uneix_seccions calcula dif_final només si hi ha resultats finals", {
  s23 <- tibble::tibble(
    codi_seccio = "X", codi_prov = "08", codi_mun = "001", districte = "01",
    seccio = "001", cens = 100, part_14h = 30, part_18h = 50, part_final = 70
  )
  s26 <- dplyr::mutate(s23, part_final = 75)
  expect_equal(uneix_seccions(s23, s26)$dif_final, 5)
  s26_avanc <- dplyr::select(s23, -part_final)
  expect_false("dif_final" %in% names(uneix_seccions(s23, s26_avanc)))
})

test_that("afegeix_context uneix províncies, municipis, INE i mida", {
  df <- tibble::tibble(
    codi_seccio = c("0800101001", "0800201001"),
    codi_prov = "08", codi_mun = c("001", "002")
  )
  r <- afegeix_context(
    df,
    provincies = tibble::tibble(codi_prov = "08", provincia = "Barcelona"),
    municipis = tibble::tibble(
      codi_prov = "08", codi_mun = "001", municipi = "A"
    ),
    sociodem = tibble::tibble(
      codi_seccio = "0800101001", renda_neta_persona = 1
    ),
    sociodem_mun = tibble::tibble(
      codi_municipi = c("08001", "08002"), poblacio = c(500, 25000)
    )
  )
  expect_equal(r$provincia, c("Barcelona", "Barcelona"))
  expect_equal(r$municipi, c("A", NA))
  expect_equal(r$te_sociodem, c(TRUE, FALSE))
  expect_equal(r$poblacio_mun, c(500, 25000))
  expect_equal(as.character(r$mida_mun), c("< 1.000", "20.000-50.000"))
})
