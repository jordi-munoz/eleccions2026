test_that("vots_grup_seccio amb resta = NULL descarta vots sense partit", {
  vots <- tibble::tibble(
    codi_seccio = "A", codi_candidatura = c("p1", "p2", "p3"), vots = c(5, 7, 9)
  )
  cls <- tibble::tibble(
    codi_candidatura = c("p1", "p2", "p3"), partit = c("pp", NA, "")
  )
  out <- vots_grup_seccio(vots, cls,
    columna = "partit", nivells = c("pp", "vox"), resta = NULL
  )
  expect_equal(out$vots_pp, 5)
  expect_equal(out$vots_vox, 0)
})

test_that("seccions_mir agrega meses i calcula percentatges i blocs", {
  mesas <- tibble::tibble(
    codi_seccio = "0800101001", codi_prov = "08", codi_mun = "001",
    districte = "01", seccio = "001",
    cens_escrutini = c(400, 600), votants_avanc1 = c(100, 200),
    votants_avanc2 = c(200, 300), votants = c(300, 400),
    vots_valids = c(290, 390), vots_blanc = c(0, 0), vots_nuls = c(10, 10)
  )
  vots_grup <- tibble::tibble(
    codi_seccio = "0800101001",
    vots_esquerres_sense_psoe = 100, vots_psoe = 200, vots_dreta = 200,
    vots_extrema_dreta = 100, vots_altres = 80
  )
  vots_partit <- tibble::tibble(
    codi_seccio = "0800101001", vots_pp = 150, vots_vox = 90
  )
  s <- seccions_mir(mesas, vots_grup, vots_partit)
  expect_equal(s$cens, 1000)
  expect_equal(s$n_meses, 2)
  expect_equal(s$part_18h, 50)
  expect_equal(s$part_final, 70)
  expect_equal(s$pct_votants_post18h, 100 * 200 / 700)
  expect_equal(s$pct_psoe, 100 * 200 / 680)
  expect_equal(s$pct_bloc_esquerra, 100 * 300 / 680)
  expect_equal(s$pct_bloc_dreta, 100 * 300 / 680)
  expect_equal(s$pct_altres_dretes, 100 * (300 - 150 - 90) / 680)
})

test_that("seccions_mir sense partits no calcula altres dretes", {
  mesas <- tibble::tibble(
    codi_seccio = "X", codi_prov = "08", codi_mun = "001", districte = "01",
    seccio = "001", cens_escrutini = 100, votants_avanc1 = 20,
    votants_avanc2 = 40, votants = 60, vots_valids = 50,
    vots_blanc = 0, vots_nuls = 10
  )
  vots_grup <- tibble::tibble(
    codi_seccio = "X", vots_esquerres_sense_psoe = 10, vots_psoe = 10,
    vots_dreta = 10, vots_extrema_dreta = 10, vots_altres = 10
  )
  s <- seccions_mir(mesas, vots_grup)
  expect_false("pct_altres_dretes" %in% names(s))
  expect_equal(s$pct_bloc_dreta, 40)
})

test_that("seccions_mir posa zero als partits absents d'una secció", {
  mesas <- tibble::tibble(
    codi_seccio = c("X", "Y"), codi_prov = "38", codi_mun = "001",
    districte = "01", seccio = c("001", "002"), cens_escrutini = 100,
    votants_avanc1 = 20, votants_avanc2 = 40, votants = 60, vots_valids = 50,
    vots_blanc = 0, vots_nuls = 10
  )
  vots_grup <- tibble::tibble(
    codi_seccio = c("X", "Y"), vots_esquerres_sense_psoe = 10, vots_psoe = 10,
    vots_dreta = 10, vots_extrema_dreta = 10, vots_altres = 10
  )
  vots_partit <- tibble::tibble(codi_seccio = "X", vots_pp = 5, vots_vox = 5)
  s <- seccions_mir(mesas, vots_grup, vots_partit)
  expect_equal(s$pct_vox[s$codi_seccio == "Y"], 0)
})

test_that("afegeix_relatius_provincia calcula el canvi provincial i relatiu", {
  df <- tibble::tibble(
    codi_prov = rep(c("01", "02"), each = 5),
    cens_23 = 100, cens_informat_18h_26 = 100,
    votants_avanc2_23 = c(50, 50, 50, 50, 50, 40, 40, 40, 40, 40),
    votants_18h_26 = c(60, 62, 64, 66, 68, 50, 50, 50, 50, 50),
    x = c(5, 4, 3, 2, 1, 1, 1, 1, 1, 1)
  ) |>
    dplyr::mutate(
      dif_18h = 100 * votants_18h_26 / cens_informat_18h_26 -
        100 * votants_avanc2_23 / cens_23
    )
  r <- afegeix_relatius_provincia(df, "x")
  expect_equal(unique(r$dif_18h_prov[r$codi_prov == "01"]), 14)
  expect_equal(r$dif_18h_rel[1:5], c(-4, -2, 0, 2, 4))
  expect_equal(r$rank_prov[1:5], c(5, 4, 3, 2, 1))
  expect_equal(unique(r$n_seccions_prov), 5)
  expect_equal(r$q_x[1:5], c(5L, 4L, 3L, 2L, 1L))
  # Província sense variació en x: quintils buits
  expect_true(all(is.na(r$q_x[6:10])))
})
