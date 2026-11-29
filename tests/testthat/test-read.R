test_that("read_mir_mesas llegeix les posicions del fitxer 09", {
  m <- read_mir_mesas(write_tmp(linia_09))
  expect_equal(nrow(m), 1)
  expect_equal(m$codi_seccio, "0400101001")
  expect_equal(m$mesa, "A")
  expect_equal(m$cens_escrutini, 429)
  expect_equal(m$votants_avanc1, 187)
  expect_equal(m$votants_avanc2, 249)
  expect_equal(m$votants, 1 + 2 + 328)
  expect_equal(m$vots_valids, 1 + 328)
})

test_that("read_mir_mesas exclou les meses CERA (municipi 999)", {
  cera <- sub("^(.{13})001", "\\1999", linia_09)
  m <- read_mir_mesas(write_tmp(c(linia_09, cera)))
  expect_equal(nrow(m), 1)
  expect_false(any(m$codi_mun == "999"))
})

test_that("read_mir_vots_mesa llegeix candidatura i vots", {
  v <- read_mir_vots_mesa(write_tmp(c(
    "022023071010400101001 A0000020000122",
    "022023071010400101001 A0000050000150"
  )))
  expect_equal(v$codi_candidatura, c("000002", "000005"))
  expect_equal(v$vots, c(122, 150))
  expect_equal(unique(v$codi_seccio), "0400101001")
})

test_that("mir_file falla si no troba exactament un fitxer", {
  d <- tempfile()
  dir.create(d)
  expect_error(mir_file(d, "09"), "S'esperava 1 fitxer")
  file.create(file.path(d, "09022307.DAT"))
  expect_equal(basename(mir_file(d, "09")), "09022307.DAT")
})

test_that("read_avanc_mesas converteix centèsimes a percentatge", {
  linia <- paste0(
    "2611291910;09;08;9;001;01;001;A;0800101001A   ;99;99;00001;00001;00000;",
    "00000370;00000370;00000000;00001;00000370;04675;00001;00000370;06918;"
  )
  a <- read_avanc_mesas(write_tmp(linia, ".txt"))
  expect_equal(a$cens, 370)
  expect_equal(a$part_14h, 46.75)
  expect_equal(a$part_18h, 69.18)
  expect_true(a$informa_18h)
  expect_equal(a$codi_seccio, "0800101001")
  expect_equal(a$codi_mesa, "0800101001A")
  expect_equal(format(a$data_fitxer, "%Y-%m-%d %H:%M"), "2026-11-29 19:10")
})
