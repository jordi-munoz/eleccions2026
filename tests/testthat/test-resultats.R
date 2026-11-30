test_that("read_families llegeix la taula amb l'any com a enter", {
  f <- read_families()
  expect_type(f$any, "integer")
  principals <- c("psoe", "pp", "vox", "sumar_podemos", "salf")
  expect_true(all(principals %in% f$familia))
  expect_false(anyDuplicated(f[c("any", "codi_agrupacio")]) > 0)
})

families_test <- tibble::tibble(
  any = c(2023L, 2026L, 2026L, 2023L),
  codi_agrupacio = c("A23", "A26", "B26", "C23"),
  familia = c("fa", "fa", "fa", "nova_no")
)

test_that("vots_families suma les agrupacions de cada família", {
  vots <- tibble::tibble(
    any = c(2023L, 2026L, 2026L, 2026L),
    codi_seccio = "S1",
    codi_agrupacio = c("A23", "A26", "B26", "ZZZ"),
    vots = c(10, 4, 6, 99)
  )
  vf <- vots_families(vots, families_test)
  expect_equal(vf$vots[vf$any == 2023L], 10)
  expect_equal(vf$vots[vf$any == 2026L], 10)
  expect_false(any(vf$codi_seccio != "S1"))
})

test_that("afegeix_families calcula %, canvi i 0 si no es presentava", {
  seccions <- tibble::tibble(
    codi_seccio = c("S1", "S2", "S3"),
    a_2023 = c(TRUE, TRUE, FALSE), a_2026 = c(TRUE, TRUE, TRUE),
    vots_valids_23 = c(100, 50, NA), vots_valids_26 = c(200, 100, 80)
  )
  vf <- tibble::tibble(
    any = c(2023L, 2026L, 2026L),
    codi_seccio = c("S1", "S1", "S3"),
    familia = "fa",
    vots = c(10, 30, 8)
  )
  r <- afegeix_families(seccions, vf, "fa")
  expect_equal(r$pct_fam_fa_23, c(10, 0, NA))
  expect_equal(r$pct_fam_fa_26, c(15, 0, 10))
  expect_equal(r$dif_fam_fa, c(5, 0, NA))
})

seccions_res <- function() {
  tibble::tibble(
    codi_seccio = sprintf("%02d00101%03d", rep(c(8, 28), each = 3), 1:6),
    codi_ca = rep(c("09", "12"), each = 3),
    codi_prov = rep(c("08", "28"), each = 3),
    provincia = rep(c("Barcelona", "Madrid"), each = 3),
    codi_mun = "001",
    seccio_estable = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE),
    cens_23 = c(100, 200, 300, 100, 100, 50),
    cens_26 = c(100, 200, 300, 100, 100, 50),
    votants_23 = c(60, 120, 150, 70, 80, 0),
    votants_26 = c(80, 150, 200, 75, 85, 40),
    vots_valids_23 = c(50, 100, 140, 60, 70, 0),
    vots_valids_26 = c(80, 140, 190, 70, 80, 40),
    pct_fam_x_23 = c(10, 20, 30, 40, 50, 0),
    pct_fam_x_26 = c(20, 20, 20, 50, 50, 50)
  )
}

test_that("filtra_ambit i seccions_comparables seleccionen bé", {
  d <- seccions_res()
  expect_equal(nrow(filtra_ambit(d, "espanya")), 6)
  expect_equal(unique(filtra_ambit(d, "catalunya")$codi_prov), "08")
  expect_equal(nrow(filtra_ambit(d, "pais_valencia")), 0) # cap secció amb codi_ca 17
  expect_error(filtra_ambit(d, "franca"))
  comp <- seccions_comparables(d)
  expect_equal(nrow(comp), 4) # fora la no estable i la de 50 electors
})

test_that("agrega_resultats pondera pel cens i pels vots vàlids", {
  d <- seccions_res()
  t <- agrega_resultats(d, "x")
  expect_equal(t$part_23, 100 * 480 / 850)
  expect_equal(t$part_26, 100 * 630 / 850)
  expect_equal(t$dif_part, t$part_26 - t$part_23)
  vots_x_23 <- sum(d$pct_fam_x_23 * d$vots_valids_23 / 100)
  expect_equal(t$pct_x_23, 100 * vots_x_23 / sum(d$vots_valids_23))
  per_prov <- agrega_resultats(d, "x", by = "provincia")
  expect_equal(per_prov$provincia, c("Barcelona", "Madrid"))
  expect_equal(per_prov$part_23[1], 100 * 330 / 600)
})

test_that("afegeix_quintils i afegeix_relatius treballen per província", {
  d <- tibble::tibble(
    codi_prov = rep(c("A", "B"), each = 5),
    cens_23 = 1,
    v = c(1:5, 11:15),
    y = c(1:5, 101:105)
  )
  r <- afegeix_relatius(afegeix_quintils(d, "v"), "y")
  expect_equal(r$q_v, rep(1:5, 2))
  expect_equal(r$y_rel, rep(-2:2, 2))
})

test_that("matriu_correlacions dona una fila per parella", {
  set.seed(2)
  d <- tibble::tibble(
    codi_prov = rep(c("01", "02"), each = 30),
    provincia = codi_prov, comunitat = "C", cens_23 = 1,
    pct_fam_pp_23 = stats::runif(60), a = stats::runif(60), b = stats::runif(60)
  )
  m <- matriu_correlacions(d, c("pct_fam_pp_23", "a"), c("b", "a"))
  expect_equal(nrow(m), 4)
  expect_equal(m$r[m$x == "a" & m$y == "a"], 1)
  expect_setequal(names(m), c("x", "r", "conf.low", "conf.high", "y"))
})

test_that("coeficients_estandard recupera l'efecte d'una desviació típica", {
  set.seed(3)
  n <- 400
  d <- tibble::tibble(
    codi_prov = rep(c("01", "02"), each = n / 2),
    codi_mun = sample(sprintf("%03d", 1:40), n, replace = TRUE),
    cens_23 = 1,
    x1 = stats::rnorm(n, sd = 5),
    x2 = stats::rnorm(n)
  ) |>
    dplyr::mutate(y = 2 * as.numeric(scale(x1)) + stats::rnorm(n, sd = 0.1))
  r <- coeficients_estandard(d, "y", c("x1", "x2"))
  expect_equal(r$x, c("x1", "x2"))
  expect_equal(r$estimate[1], 2, tolerance = 0.05)
  expect_true(r$conf.low[2] < 0 && r$conf.high[2] > 0)
  expect_true(all(r$r2_within > 0.9))
})

test_that("etiqueta_variable tradueix i adapta el PSOE a Catalunya", {
  e <- read_reference("etiquetes_families.csv")
  expect_equal(
    etiqueta_variable(
      c("pct_fam_psoe_23", "dif_fam_vox", "pct_65mes", "altra"), "ca", e
    ),
    c("Vot PSOE 2023", "Vox", "% 65 anys o més", "altra")
  )
  expect_equal(
    etiqueta_variable("pct_fam_psoe_23", "ca", e, "catalunya"),
    "Vot PSC 2023"
  )
  expect_equal(
    etiqueta_variable("pct_fam_psoe_23", "ca", e, "pais_valencia"),
    "Vot PSPV-PSOE 2023"
  )
  # Àmbit sense columna pròpia: noms generals
  expect_equal(etiqueta_variable("pct_fam_psoe_23", "ca", e, "espanya"), "Vot PSOE 2023")
  expect_equal(
    etiqueta_variable(c("pct_fam_pp_23", "renda_neta_persona"), "es", e),
    c("Voto PP 2023", "Renta por persona")
  )
  expect_error(etiqueta_variable("x", "fr", e))
})
