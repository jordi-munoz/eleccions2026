# Dades sintètiques: n_prov províncies amb n seccions cadascuna
seccions_sinteticas <- function(n_prov = 3, n = 40, seed = 1) {
  set.seed(seed)
  tibble::tibble(
    codi_prov = rep(sprintf("%02d", seq_len(n_prov)), each = n),
    provincia = paste("Prov", codi_prov),
    comunitat = "C",
    cens_23 = round(stats::runif(n_prov * n, 300, 2000)),
    pct_votants_post18h_23 = stats::runif(n_prov * n, 15, 35),
    part_final_23 = stats::runif(n_prov * n, 55, 85),
    pct_vox_23 = stats::runif(n_prov * n, 5, 25)
  ) |>
    dplyr::mutate(
      efecte_prov = as.numeric(codi_prov) * 3,
      dif_18h = efecte_prov + 0.5 * pct_votants_post18h_23 -
        0.1 * part_final_23 + stats::rnorm(dplyr::n(), sd = 1)
    )
}

test_that("wmean_se calcula mitjana, error estàndard i n amb pesos iguals", {
  r <- wmean_se(c(1, 2, 3, 4), rep(1, 4))
  expect_equal(r$mitjana, 2.5)
  expect_equal(r$se, sqrt(1.25) / sqrt(4))
  expect_equal(r$n, 4)
})

test_that("wmean_se pondera i ignora els NA", {
  r <- wmean_se(c(0, 10, NA), c(3, 1, 5))
  expect_equal(r$mitjana, 2.5)
  expect_equal(r$n, 2)
})

test_that("ajusta_canvi deixa residus de mitjana zero dins de cada província", {
  d <- ajusta_canvi(seccions_sinteticas())
  mitjanes <- d |>
    dplyr::summarise(
      m = stats::weighted.mean(dif_18h_adj, cens_23),
      .by = codi_prov
    )
  expect_equal(mitjanes$m, rep(0, 3), tolerance = 1e-8)
  expect_s3_class(attr(d, "model_ajust"), "fixest")
  # El residu no està correlacionat amb els regressors
  r <- cor_w(d$pct_votants_post18h_23, d$dif_18h_adj, d$cens_23)
  expect_lt(abs(r), 1e-8)
})

test_that("resum_quintils dona la mitjana ponderada per quintil i l'etiqueta", {
  d <- tibble::tibble(
    codi_prov = "01", provincia = "P",
    pct_vox_23 = c(1, 2, 3, 4), q_pct_vox_23 = c(1L, 1L, 5L, 5L),
    y = c(0, 2, 10, 20), cens_23 = c(1, 1, 1, 3)
  )
  r <- resum_quintils(d, "pct_vox_23", "y")
  expect_equal(r$quintil, c(1L, 5L))
  expect_equal(r$mitjana, c(1, 17.5))
  expect_equal(r$valor_mitja, c(1.5, 3.75))
  expect_equal(as.character(unique(r$perfil)), "Vox")
})

test_that("resum_quintils admet agrupació addicional i descarta quintils NA", {
  d <- tibble::tibble(
    codi_prov = c("01", "01", "02"), provincia = c("A", "A", "B"),
    pct_vox_23 = c(1, 2, 0), q_pct_vox_23 = c(1L, 2L, NA),
    y = c(1, 3, 99), cens_23 = 1
  )
  r <- resum_quintils(d, "pct_vox_23", "y", by = "provincia")
  expect_equal(r$provincia, c("A", "A"))
  expect_equal(r$mitjana, c(1, 3))
})

test_that("correlacions conjunta usa només la variació intraprovincial", {
  # Dins de cada província y = x exactament, però amb nivells molt diferents
  d <- tibble::tibble(
    codi_prov = rep(c("01", "02"), each = 30),
    provincia = rep(c("A", "B"), each = 30), comunitat = "C",
    cens_23 = 1,
    pct_vox_23 = c(1:30, 101:130),
    y = c(1:30, (1:30) - 50)
  )
  r <- correlacions(d, "pct_vox_23", "y")
  expect_equal(r$r, 1)
  # Sense treure la mitjana provincial, la correlació seria negativa
  expect_lt(cor(d$pct_vox_23, d$y), 0)
  expect_equal(r$n_eff, 60)
  expect_equal(as.character(r$perfil), "Vox")
})

test_that("correlacions per província: interval i mínim de 20 seccions", {
  d <- seccions_sinteticas(n_prov = 2, n = 40)
  d <- dplyr::bind_rows(d, dplyr::mutate(utils::head(d, 10), codi_prov = "99"))
  r <- correlacions(d, "pct_votants_post18h_23", "dif_18h",
    per_provincia = TRUE
  )
  expect_setequal(r$codi_prov, c("01", "02"))
  expect_true(all(r$conf.low < r$r & r$r < r$conf.high))
  d1 <- dplyr::filter(d, codi_prov == "01")
  expect_equal(
    r$r[r$codi_prov == "01"],
    cor_w(d1$pct_votants_post18h_23, d1$dif_18h, d1$cens_23)
  )
})

test_that("correlacions dona NA per a una província sense variació", {
  d <- seccions_sinteticas(n_prov = 2, n = 25)
  d$pct_vox_23[d$codi_prov == "02"] <- 0
  r <- correlacions(d, "pct_vox_23", "dif_18h", per_provincia = TRUE)
  expect_true(is.na(r$r[r$codi_prov == "02"]))
  expect_false(is.na(r$r[r$codi_prov == "01"]))
})
