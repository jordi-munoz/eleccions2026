pad <- function(x, n) formatC(x, width = -n)

test_that("read_mir_candidatures llegeix codi, sigles i acumulació", {
  linia <- paste0(
    "02202307", "000048", pad("PP", 50), pad("PARTIT POPULAR", 150),
    "000005", "000005", "000005"
  )
  c03 <- read_mir_candidatures(write_tmp(linia))
  expect_equal(c03$codi_candidatura, "000048")
  expect_equal(c03$sigles, "PP")
  expect_equal(c03$nom, "PARTIT POPULAR")
  expect_equal(c03$codi_acum_nacional, "000005")
})

test_that("read_mir_municipis es queda només amb els totals de municipi", {
  m <- read_mir_municipis(write_tmp(c(
    paste0("02202307101", "04", "001", "99", pad("Abla", 100)),
    paste0("02202307101", "04", "001", "01", pad("Abla districte", 100))
  )))
  expect_equal(nrow(m), 1)
  expect_equal(m$municipi, "Abla")
  expect_equal(m$codi_mun, "001")
})

linia_avanc <- function(prov) {
  paste0(
    "2611291910;09;", prov, ";9;001;01;001;A;", prov, "00101001A;99;99;",
    "00001;00001;00000;00000370;00000370;00000000;00001;00000370;04675;",
    "00001;00000370;06918;"
  )
}

test_that("read_avanc_dir llegeix i uneix tots els fitxers mesas_PP.txt", {
  d <- tempfile()
  dir.create(d)
  writeLines(linia_avanc("08"), file.path(d, "mesas_08.txt"))
  writeLines(linia_avanc("17"), file.path(d, "mesas_17.txt"))
  writeLines("no és un fitxer d'avanç", file.path(d, "altres.txt"))
  a <- read_avanc_dir(d)
  expect_equal(nrow(a), 2)
  expect_setequal(a$codi_prov, c("08", "17"))
})

test_that("read_avanc_dir avisa si la província del nom no quadra", {
  d <- tempfile()
  dir.create(d)
  writeLines(linia_avanc("08"), file.path(d, "mesas_09.txt"))
  expect_warning(read_avanc_dir(d), "no coincideixen")
})

test_that("read_avanc_dir falla si no hi ha fitxers", {
  d <- tempfile()
  dir.create(d)
  expect_error(read_avanc_dir(d), "No hi ha fitxers")
})

test_that("read_avanc_mesas falla amb un format de pocs camps", {
  expect_error(read_avanc_mesas(write_tmp("a;b;c", ".txt")), "camps")
})

test_that("read_ine_adrh falla si el format no és el de l'INE", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("A;B;C", "1;2;3"), f)
  expect_error(read_ine_adrh(f, 2024, tibble::tibble()), "Format inesperat")
})

test_that("read_sociodem_dir falla sense fitxers o amb valors duplicats", {
  d <- tempfile()
  dir.create(d)
  expect_error(read_sociodem_dir(d, 2024, tibble::tibble()), "No hi ha fitxers")

  ind <- tibble::tibble(
    indicador_ine = "Renta neta media por persona",
    variable = "renda_neta_persona"
  )
  linies <- c(
    "Municipios;Distritos;Secciones;Indicadores de renta media;Periodo;Total",
    "08001 X;D;0800101001 X;Renta neta media por persona;2024;1"
  )
  writeLines(linies, file.path(d, "a.csv"))
  writeLines(linies, file.path(d, "b.csv"))
  expect_error(read_sociodem_dir(d, 2024, ind), "duplicats")
})
