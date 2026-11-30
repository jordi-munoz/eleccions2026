# Lectors del Parlament Basc i del Parlament de Navarra -------------------------

test_that("read_parlament_basc agrega meses per secció i llegeix els blocs de partits", {
  f <- tempfile(fileext = ".csv")
  cap <- c(
    paste(c("LISTADO DE RESULTADOS POR MESA", rep("", 12), rep("EAJ-PNV", 3), rep("PP", 3)), collapse = ";"),
    paste(c("TH", "Municipio", "Cod Municipio", "Distrito", "Sección", "Mesa", "Censo", "Votos",
            "Nulos", "Válidos", "Blancos", "Votos Candidaturas", "Abstención",
            rep(c("V. Candidaturas", "%V. Candidaturas", "%V. Válidos "), 2)), collapse = ";")
  )
  mesa <- function(th, mesa, pnv, pp, nuls = "") {
    paste(th, "AGURAIN", "\"\t051\"", "\"\t01\"", "\"\t001\"", paste0("\"\t", mesa, "\""),
          100, 2 + pnv + pp + (nuls != ""), nuls, pnv + pp + 2, 2, pnv + pp, 0,
          pnv, 0, 0, pp, 0, 0, sep = ";")
  }
  linies <- c(cap, mesa("Álava", "A", 40, 10, "1"), mesa("Álava", "B", 30, 20))
  writeLines(iconv(linies, "UTF-8", "latin1"), f, useBytes = TRUE)
  r <- read_parlament_basc(f)
  expect_equal(r$seccions$codi_seccio, "0105101001")
  expect_equal(r$seccions$n_meses, 2)
  expect_equal(r$seccions$vots_candidatures, 100)
  expect_equal(r$seccions$vots_nuls, 1)
  expect_equal(sort(r$vots$sigles), c("EAJ-PNV", "PP"))
  expect_equal(r$vots$vots[r$vots$sigles == "EAJ-PNV"], 70)
})

test_that("read_parlament_navarra descarta el vot de l'exterior i agrega per secció", {
  f <- tempfile(fileext = ".csv")
  writeLines(c(
    "_id,Codcir,Codmun,Municipio,Mesa,Censo,Certif_Alta,Certif_Correc,Censo_Total,Votos_Electores,Votos_Interventores,Votos_Totales,Votos_Nulos,Votos_Blancos,UPN,PSN-PSOE",
    "1,31,6,Ablitas,1-001-A,100,0,0,100,80,0,80,2,3,40,35",
    "2,31,6,Ablitas,1-001-B,100,0,0,100,70,0,70,0,0,30,40",
    "3,31,990,Residentes ausentes-Navarra,99-001-U,500,0,0,500,50,0,50,0,0,20,30"
  ), f)
  r <- read_parlament_navarra(f)
  expect_equal(r$seccions$codi_seccio, "3100601001")
  expect_equal(r$seccions$cens, 200)
  expect_equal(r$seccions$vots_valids, 148)
  expect_equal(sum(r$vots$vots), 145)
})

test_that("etiqueta_variable usa els noms de l'àmbit en castellà", {
  e <- read_reference("etiquetes_families.csv")
  expect_equal(etiqueta_variable("pct_fam_psoe_23", "es", e, "navarra"), "Voto PSN-PSOE 2023")
  expect_equal(etiqueta_variable("pct_fam_pp_23", "es", e, "navarra"), "Voto UPN + PP 2023")
  expect_equal(etiqueta_variable("pct_fam_psoe_23", "es", e, "euskadi"), "Voto PSE-EE (PSOE) 2023")
})
