# Funcions de transferències de vot ------------------------------------------------

test_that("suma_matrius suma categories diferents i agrupa les territorials", {
  a <- matrix(c(10, 0, 5, 20), 2, dimnames = list(c("psoe", "erc"), c("psoe", "abst")))
  b <- matrix(c(7, 3, 1, 9), 2, dimnames = list(c("psoe", "pnv"), c("psoe", "abst")))
  s <- suma_matrius(list(a, b))
  expect_equal(rownames(s), c("psoe", "erc", "pnv"))
  expect_equal(s["psoe", "psoe"], 17)
  expect_equal(s["pnv", "abst"], 9)
  g <- suma_matrius(list(a, b), agrupa_territorials)
  expect_equal(rownames(g), c("psoe", "nacionalistes"))
  expect_equal(g["nacionalistes", "abst"], 29)
})

test_that("error_prediccio és zero si la matriu reprodueix exactament les dades", {
  prop <- matrix(c(0.8, 0.1, 0.5, 0.2, 0.9, 0.5), 3,
                 dimnames = list(c("a", "b", "NET_ENTRIES"), c("a", "b")))
  x <- cbind(a = c(100, 50), b = c(0, 50))
  y <- x %*% prop[c("a", "b"), ]
  expect_equal(error_prediccio(prop, x, y), 0)
  # Mateixos noms de columna, valors intercanviats: la predicció ja no encaixa
  y2 <- y
  y2[, ] <- y[, 2:1]
  expect_gt(error_prediccio(prop, x, y2), 0)
})

test_that("ipf ajusta la taula als dos marginals", {
  t <- matrix(c(10, 5, 2, 8), 2)
  r <- ipf(t, c(20, 10), c(12, 18))
  expect_equal(rowSums(r), c(20, 10), tolerance = 1e-6)
  expect_equal(colSums(r), c(12, 18), tolerance = 1e-6)
})

# Enquesta de prova: 40 entrevistats del PSOE (30 el tornen a votar) i 40 del PP
cis_prova <- function() {
  tibble::tibble(
    ccaa = 1L, codi_prov = "01",
    origen = rep(c("psoe", "pp"), each = 40),
    desti = c(rep("psoe", 30), rep("pp", 10), rep("pp", 40)),
    p_vot = 1, pes = 1, pes_ccaa = 1, pes_prov = 1
  )
}

test_that("taula_cis_calibrada pondera pel record i calibra al vot de 2026", {
  tc <- taula_cis_calibrada(cis_prova(), c("psoe", "pp"), c("psoe", "pp", "abst"), "pes_prov",
                            obj_origen = c(psoe = 0.75, pp = 0.25),
                            obj_desti = c(psoe = 0.5, pp = 0.5))
  # El record pesa 3 a 1 i el vot de 2026 queda repartit a la meitat
  expect_equal(unname(rowSums(tc$taula) / sum(tc$taula)), c(0.75, 0.25), tolerance = 1e-6)
  expect_equal(unname(colSums(tc$taula) / sum(tc$taula)), c(0.5, 0.5), tolerance = 1e-6)
  expect_equal(tc$n, c(40, 40))
})

test_that("prior_cis fa servir l'abstenció de les dades i el repartiment del CIS", {
  tc <- taula_cis_calibrada(cis_prova(), c("psoe", "pp"), c("psoe", "pp", "abst"), "pes_prov")
  dades <- matrix(c(0.7, 0, 0.1, 0.9, 0.2, 0.1, 0, 0), 2,
                  dimnames = list(c("psoe", "pp"), c("psoe", "pp", "abst", "NET_EXITS")))
  p0 <- prior_cis(tc, tc, c("psoe", "pp"), c("psoe", "pp", "abst"), dades)
  expect_equal(unname(p0["psoe", ]), c(0.75 * 0.8, 0.25 * 0.8, 0.2))
  expect_equal(unname(p0["pp", "pp"]), 0.9)
  # Sense prou entrevistats, la fila pren l'estimació de les dades
  poca <- taula_cis_calibrada(cis_prova()[c(1:5, 41:80), ], c("psoe", "pp"), c("psoe", "pp", "abst"), "pes_prov")
  p1 <- prior_cis(poca, poca, c("psoe", "pp"), c("psoe", "pp", "abst"), dades)
  expect_equal(unname(p1["psoe", ]), c(0.7, 0.1, 0.2))
  expect_equal(unname(attr(p1, "font")), c("dades", "província"))
})

test_that("prior_cis fixa l'abstenció dels nous votants i manté el repartiment", {
  cis <- tibble::tibble(
    ccaa = 1L, codi_prov = "01", origen = rep("nous", 40),
    desti = c(rep("psoe", 30), rep("pp", 10)),
    p_vot = 1, pes = 1, pes_ccaa = 1, pes_prov = 1
  )
  tc <- taula_cis_calibrada(cis, "nous", c("psoe", "pp", "abst"), "pes_prov")
  dades <- matrix(c(0.6, 0.4, 0, 0), 1, dimnames = list("nous", c("psoe", "pp", "abst", "NET_EXITS")))
  p0 <- prior_cis(tc, tc, "nous", c("psoe", "pp", "abst"), dades, abst_nous = 0.2)
  expect_equal(unname(p0["nous", ]), c(0.75 * 0.8, 0.25 * 0.8, 0.2))
})

test_that("prior_cis deixa sense a priori els partits que el CIS no identifica", {
  tc <- taula_cis_calibrada(cis_prova(), c("psoe", "pp"), c("psoe", "pp", "alhora", "otros", "abst"),
                            "pes_prov")
  dades <- matrix(0.2, 2, 6, dimnames = list(c("psoe", "pp"),
                                             c("psoe", "pp", "alhora", "otros", "abst", "NET_EXITS")))
  p0 <- prior_cis(tc, tc, c("psoe", "pp"), c("psoe", "pp", "alhora", "otros", "abst"), dades)
  expect_true(all(is.na(p0[, c("alhora", "otros")])))
  expect_false(anyNA(p0[, c("psoe", "pp", "abst")]))
})

test_that("percentatges_columna i error_estandard per columnes", {
  m <- matrix(c(30, 10, 20, 40), 2, dimnames = list(c("a", "b"), c("a", "b")))
  expect_equal(unname(percentatges_columna(m)[, "a"]), c(75, 25))
  m1 <- matrix(c(60, 40, 50, 50), 2, dimnames = dimnames(m))
  m2 <- matrix(c(40, 60, 50, 50), 2, dimnames = dimnames(m))
  se <- error_estandard(list(list(m1, m2)), m, "columna")
  expect_equal(se["a", "a"], 10)
  expect_equal(se["a", "b"], 0)
})

test_that("clusters_seccions respecta les mides mínima i màxima", {
  set.seed(1)
  x <- cbind(a = c(rpois(300, 80), rpois(300, 20)), b = c(rpois(300, 20), rpois(300, 80)))
  g <- clusters_seccions(x, mida_objectiu = 200, max_seccions = 250, min_seccions = 60)
  mides <- table(g)
  expect_true(all(mides <= 250))
  expect_true(all(mides >= 60))
  expect_equal(length(g), 600)
})

test_that("error_estandard surt de la diferència entre meitats", {
  ref <- matrix(c(50, 50, 50, 50), 2, dimnames = list(c("a", "b"), c("a", "b")))
  m1 <- matrix(c(60, 40, 40, 60), 2, dimnames = dimnames(ref))
  m2 <- matrix(c(40, 60, 60, 40), 2, dimnames = dimnames(ref))
  se <- error_estandard(list(list(m1, m2)), ref)
  # Diferència de 20 punts entre meitats: error estàndard de 10
  expect_equal(se["a", "a"], 10)
})

test_that("distancia_cis mesura la diferència entre partits ponderada pels vots", {
  vots <- matrix(c(80, 10, 20, 90, 5, 5), 2,
                 dimnames = list(c("psoe", "pp"), c("psoe", "pp", "abst")))
  ref <- list(prop = matrix(c(0.8, 0.1, 0.2, 0.9), 2, dimnames = list(c("psoe", "pp"), c("psoe", "pp"))))
  expect_equal(distancia_cis(vots, ref), 0)
  ref$prop["psoe", ] <- c(0.6, 0.4)
  expect_equal(distancia_cis(vots, ref), 100 * 0.2 * 100 / 200)
})
