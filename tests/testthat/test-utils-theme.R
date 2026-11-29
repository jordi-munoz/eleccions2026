test_that("read_reference llegeix les taules de referència com a text", {
  p <- read_reference("provincies.csv")
  expect_equal(nrow(p), 52)
  expect_type(p$codi_prov, "character")
  expect_equal(p$provincia[p$codi_prov == "08"], "Barcelona")
})

test_that("save_processed i read_processed fan anar i tornar un objecte", {
  dir <- file.path(tempdir(), "processed_test")
  x <- tibble::tibble(a = 1:3)
  expect_message(path <- save_processed(x, "prova", dir = dir), "Desat")
  expect_true(file.exists(path))
  expect_equal(read_processed("prova", dir = dir), x)
})

test_that("read_processed avisa si no existeix el fitxer", {
  expect_error(
    read_processed("no_existeix", dir = tempdir()),
    "Executa abans"
  )
})

test_that("load_project_functions carrega tots els fitxers de R/", {
  fs <- load_project_functions()
  expect_true(all(c("aggregate.R", "analysis.R", "theme.R") %in% basename(fs)))
})

test_that("theme_informe i scale_fill_dif retornen objectes de ggplot2", {
  expect_s3_class(theme_informe(), "theme")
  s <- scale_fill_dif(limit = 3)
  expect_s3_class(s, "ScaleContinuous")
  expect_equal(s$limits, c(-3, 3))
})

test_that("fmt_num i fmt_pct fan servir el format català", {
  expect_equal(fmt_num(12345.67), "12.345,7")
  expect_equal(fmt_num(-0.04), "0,0")
  expect_equal(fmt_pct(53.123), "53,1 %")
})

test_that("desa_png desa el PNG i retorna el gràfic sense modificar", {
  dir <- file.path(tempdir(), "figures_test")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point()
  out <- desa_png(p, "prova", "Títol",
    subtitol = "Subtítol", dir = dir,
    width = 3, height = 2, dpi = 50
  )
  expect_true(file.exists(file.path(dir, "prova.png")))
  expect_identical(out, p)
  desa_png(p, "sense_subtitol", dir = dir, width = 3, height = 2, dpi = 50)
  expect_true(file.exists(file.path(dir, "sense_subtitol.png")))
})
