avanc_fixture <- function() {
  tibble::tibble(
    codi_prov = "08", codi_mun = "001", districte = "01", seccio = "001",
    codi_seccio = "0800101001",
    cens = c(400, 600),
    informa_14h = TRUE, part_14h = c(40, 50),
    informa_18h = c(TRUE, TRUE), part_18h = c(60, 70)
  )
}

test_that("seccions_avanc pondera la participació pel cens de cada mesa", {
  s <- seccions_avanc(avanc_fixture())
  expect_equal(s$cens, 1000)
  expect_equal(s$votants_18h, 400 * 0.60 + 600 * 0.70)
  expect_equal(s$part_18h, 66)
})

test_that("seccions_avanc ignora les meses que no han informat", {
  a <- avanc_fixture()
  a$informa_18h <- c(TRUE, FALSE)
  s <- seccions_avanc(a)
  expect_equal(s$cens, 1000)
  expect_equal(s$cens_informat_18h, 400)
  expect_equal(s$part_18h, 60)
})

test_that("vots_grup_seccio classifica i omple amb zeros", {
  vots <- tibble::tibble(
    codi_seccio = c("A", "A", "A", "B"),
    codi_candidatura = c("p1", "p2", "p3", "p1"),
    vots = c(10, 20, 5, 7)
  )
  cls <- tibble::tibble(
    codi_candidatura = c("p1", "p2", "p3"),
    grup = c("extrema_dreta", "psoe", "altres")
  )
  out <- vots_grup_seccio(vots, cls)
  expect_setequal(names(out), c("codi_seccio", paste0("vots_", GRUPS)))
  expect_equal(out$vots_extrema_dreta[out$codi_seccio == "A"], 10)
  expect_equal(out$vots_psoe[out$codi_seccio == "B"], 0)
})

test_that("vots_grup_seccio avisa de candidatures sense classificar", {
  vots <- tibble::tibble(codi_seccio = "A", codi_candidatura = "nou", vots = 3)
  cls <- tibble::tibble(codi_candidatura = "p1", grup = "dreta")
  expect_warning(out <- vots_grup_seccio(vots, cls), "sense classificar")
  expect_equal(out$vots_altres, 3)
})

test_that("uneix_seccions marca seccions redibuixades i calcula el canvi", {
  s23 <- tibble::tibble(
    codi_seccio = c("X", "Y"), codi_prov = "08", codi_mun = "001",
    districte = "01", seccio = c("001", "002"),
    cens = c(1000, 1000), part_14h = 40, part_18h = c(50, 50)
  )
  s26 <- tibble::tibble(
    codi_seccio = c("X", "Y"), codi_prov = "08", codi_mun = "001",
    districte = "01", seccio = c("001", "002"),
    cens = c(1050, 1500), part_14h = 45, part_18h = c(65, 60)
  )
  u <- uneix_seccions(s23, s26, max_canvi_cens = 0.15)
  expect_equal(u$seccio_estable, c(TRUE, FALSE))
  expect_equal(u$dif_18h, c(15, 10))
})

test_that("quintils_segurs deixa NA si no hi ha variació", {
  expect_equal(quintils_segurs(1:10), rep(1:5, each = 2))
  expect_true(all(is.na(quintils_segurs(rep(0, 10)))))
})

test_that("fmt_pp posa signe i evita el zero negatiu", {
  expect_equal(fmt_pp(1.234), "+1,2 pp")
  expect_equal(fmt_pp(-0.01), "0,0 pp")
  expect_equal(fmt_pp(-2), "-2,0 pp")
})

test_that("fmt_pp no posa signe positiu a valors que s'arrodoneixen a zero", {
  expect_equal(fmt_pp(0.004), "0,0 pp")
  expect_equal(fmt_pp(0.06), "+0,1 pp")
})

test_that("cor_w coincideix amb cor() amb pesos iguals", {
  x <- c(1, 2, 3, 4, 10)
  y <- c(2, 1, 4, 3, 8)
  expect_equal(cor_w(x, y, rep(1, 5)), cor(x, y))
})

test_that("cor_w dona NA si una variable no varia", {
  expect_true(is.na(cor_w(rep(0, 5), c(2, 1, 4, 3, 8), rep(1, 5))))
})
