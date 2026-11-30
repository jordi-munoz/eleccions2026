# Fixtures en el format CSV de la Generalitat (resultats per secció) -----------

# Els fitxers originals comencen amb dos BOM
BOM <- strrep(intToUtf8(0xFEFF), 2)
CAP_PART <- paste(
  paste0(BOM, "Codi Província"), "Nom Província", "Codi Vegueria", "Nom Vegueria",
  "Codi Comarca", "Nom Comarca", "Codi Municipi", "Nom Municipi", "Districte",
  "Secció", "Població", "Cens", "Participació 13:00", "Participació 18:00",
  "Participació 20:00", "Abstenció", "Vots nuls", "Vots en blanc",
  "Vots a candidatures", "Vots vàlids",
  sep = ";"
)
CAP_VOTS <- paste(
  paste0(BOM, "Codi Província"), "Nom Província", "Codi Vegueria", "Nom Vegueria",
  "Codi Comarca", "Nom Comarca", "Codi Municipi", "Nom Municipi", "Districte",
  "Secció", "Sigles Candidatura", "Nom Candidatura", "Vots",
  sep = ";"
)
territori <- function(sec) {
  paste("8", "Barcelona", "1", "Barcelona", "11", "Baix Llobregat", "08001",
        "Abrera", "01", sec, sep = ";")
}
escriu_gencat <- function(linies) {
  f <- tempfile(fileext = ".csv")
  writeLines(enc2utf8(linies), f, useBytes = TRUE)
  f
}

fitxer_part <- function(nuls = 4) {
  escriu_gencat(c(
    CAP_PART,
    paste(territori("001"), "", 100, 30, 50, 80, 20, nuls, 6, 70, 76, sep = ";"),
    paste(territori("002"), "", 200, 60, 100, 150, 50, 0, 10, 140, 150, sep = ";")
  ))
}
fitxer_vots <- function() {
  escriu_gencat(c(
    CAP_VOTS,
    paste(territori("001"), "PSC", "Partit dels Socialistes", 40, sep = ";"),
    paste(territori("001"), "ERC", "Esquerra", 30, sep = ";"),
    paste(territori("002"), "PSC", "Partit dels Socialistes", 100, sep = ";"),
    paste(territori("002"), "FO", "Frente Obrero", 40, sep = ";")
  ))
}

test_that("read_catalanes_participacio llegeix les seccions i treu el BOM", {
  p <- read_catalanes_participacio(fitxer_part())
  expect_equal(p$codi_seccio, c("0800101001", "0800101002"))
  expect_equal(p$codi_prov, c("08", "08"))
  expect_equal(p$votants, c(80, 150))
  expect_equal(p$vots_valids, c(76, 150))
  expect_equal(p$municipi, c("Abrera", "Abrera"))
})

test_that("read_catalanes_participacio falla si els totals no quadren", {
  expect_error(read_catalanes_participacio(fitxer_part(nuls = 5)), "incoherents")
})

test_that("afegeix_families_sigles calcula el % sobre vàlids", {
  p <- read_catalanes_participacio(fitxer_part())
  v <- read_catalanes_vots(fitxer_vots())
  partits <- tibble::tibble(
    sigles = c("PSC", "ERC", "FO"), familia = c("psoe", "erc", NA)
  )
  r <- afegeix_families_sigles(p, v, partits)
  expect_equal(r$pct_fam_psoe, 100 * c(40 / 76, 100 / 150))
  expect_equal(r$pct_fam_erc, c(100 * 30 / 76, 0))
  expect_false("pct_fam_NA" %in% names(r))
  expect_error(
    afegeix_families_sigles(p, v, partits[1:2, ]),
    "sense classificar"
  )
})

test_that("limit_rodo arrodoneix cap amunt a enters o a múltiples de 5", {
  expect_equal(limit_rodo(3.2), 4)
  expect_equal(limit_rodo(5), 5)
  expect_equal(limit_rodo(11), 15)
  expect_equal(limit_rodo(NA), 1)
})

test_that("valors_mapa amaga les seccions redibuixades i les famílies absents", {
  df <- tibble::tibble(
    codi_seccio = c("a", "b", "c"),
    cens_23 = c(100, 100, 50), votants_23 = c(60, 60, 30), part_final_23 = c(60, 60, 60),
    pct_fam_x_23 = c(10, 20, 30), pct_fam_y_23 = c(0, 0, 0),
    cens_26 = c(105, 200, 50), votants_26 = c(70, 120, 30), part_final_26 = c(66.7, 60, 60),
    pct_fam_x_26 = c(15, 25, 35), pct_fam_y_26 = c(5, 5, 5)
  )
  vm <- valors_mapa(c("c", "b", "a"), df, c("23", "26"), c("x", "y"))
  # Ordre del mapa; "b" ha doblat el cens (redibuixada)
  expect_equal(vm$valors[["23"]]$x, c(30, NA, 10))
  expect_null(vm$valors[["23"]]$y) # no es presentava el 2023
  expect_equal(vm$valors[["26"]]$y, c(5, 5, 5))
  # "c" té menys de 100 electors: es mostra però no es compara
  expect_equal(vm$comparable[["23"]], c(0L, 0L, 1L))
  expect_equal(vm$comparable[["26"]], c(0L, 1L, 1L))
})

test_that("correlacions i coeficients_estandard accepten una altra ponderació", {
  set.seed(1)
  d <- tibble::tibble(
    codi_prov = rep(c("08", "17"), each = 50), provincia = codi_prov,
    comunitat = "Catalunya", codi_mun = rep(sprintf("%03d", 1:10), 10),
    x = rnorm(100), y = x + rnorm(100), cens = runif(100, 100, 1000)
  )
  amb_pes <- correlacions(d, "x", "y", pes = "cens")
  com_23 <- correlacions(dplyr::mutate(d, cens_23 = cens), "x", "y")
  expect_equal(amb_pes$r, com_23$r)
  expect_equal(
    coeficients_estandard(d, "y", "x", pes = "cens")$estimate,
    coeficients_estandard(dplyr::mutate(d, cens_23 = cens), "y", "x")$estimate
  )
})
