indicadors_test <- tibble::tibble(
  indicador_ine = c(
    "Renta neta media por persona", "Porcentaje de población española"
  ),
  variable = c("renda_neta_persona", "pct_espanyola")
)

adrh_csv <- function(indicador_col, files) {
  f <- tempfile(fileext = ".csv")
  writeLines(c(
    paste0("Municipios;Distritos;Secciones;", indicador_col, ";Periodo;Total"),
    files
  ), f, useBytes = TRUE)
  f
}

test_that("parse_num_es entén milers amb punt i decimals amb coma", {
  expect_equal(
    parse_num_es(c("17.698", "40,8", "1.234,5", "7")),
    c(17698, 40.8, 1234.5, 7)
  )
  expect_true(all(is.na(parse_num_es(c("", "..", " ")))))
})

test_that("read_ine_adrh es queda només amb seccions i el període demanat", {
  f <- adrh_csv("Indicadores de renta media", c(
    "08001 X;;;Renta neta media por persona;2024;15.000",
    "08001 X;D;;Renta neta media por persona;2024;15.100",
    "08001 X;D;0800101001 X;Renta neta media por persona;2024;16.250",
    "08001 X;D;0800101001 X;Renta neta media por persona;2023;15.900",
    "08001 X;D;0800101002 X;Renta neta media por persona;2024;"
  ))
  d <- read_ine_adrh(f, 2024, indicadors_test)
  expect_equal(d$codi_seccio, c("0800101001", "0800101002"))
  expect_equal(d$valor, c(16250, NA))
  expect_equal(unique(d$variable), "renda_neta_persona")
})

test_that("read_ine_adrh avisa d'indicadors desconeguts", {
  f <- adrh_csv("Indicadores demográficos", c(
    "08001 X;;0800101001 X;Indicador nou;2024;3",
    "08001 X;;0800101001 X;Porcentaje de población española;2024;88,5"
  ))
  expect_warning(
    d <- read_ine_adrh(f, 2024, indicadors_test),
    "sense correspondència"
  )
  expect_equal(d$valor, 88.5)
})

test_that("read_ine_adrh falla si no hi ha dades del període", {
  f <- adrh_csv("Indicadores de renta media", c(
    "08001 X;;0800101001 X;Renta neta media por persona;2023;1"
  ))
  expect_error(read_ine_adrh(f, 2024, indicadors_test), "No hi ha dades")
})

test_that("read_sociodem_dir uneix fitxers i calcula % estrangera", {
  d <- tempfile()
  dir.create(d)
  file.copy(adrh_csv("Indicadores de renta media", c(
    "08001 X;;0800101001 X;Renta neta media por persona;2024;16.250"
  )), file.path(d, "renda.csv"))
  file.copy(adrh_csv("Indicadores demográficos", c(
    "08001 X;;0800101001 X;Porcentaje de población española;2024;88,5"
  )), file.path(d, "demo.csv"))
  w <- read_sociodem_dir(d, 2024, indicadors_test)
  expect_equal(nrow(w), 1)
  expect_equal(w$renda_neta_persona, 16250)
  expect_equal(w$pct_estrangera, 11.5)
})
