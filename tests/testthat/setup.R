# Carrega les funcions del projecte per als tests
for (f in list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE)) {
  sys.source(f, envir = globalenv())
}

# Línia de mesa (fitxer 09) d'Almeria del 2023, real
linia_09 <- paste0(
  "022023071010400101001 A",
  "0000429", "0000429", "0000000", "0000000", "0000187", "0000249",
  "0000001", "0000002", "0000328", "0000000", "0000000", "S"
)

# Escriu línies en un fitxer temporal (latin1, com els originals)
write_tmp <- function(lines, ext = ".DAT") {
  f <- tempfile(fileext = ext)
  con <- file(f, open = "w", encoding = "latin1")
  writeLines(lines, con)
  close(con)
  f
}
