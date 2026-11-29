# Executa tota la cadena: importació -> agregació -> informe ------------------
#
# Ús (des de l'arrel del projecte):
#   Rscript scripts/00_executa_tot.R
# o bé, des d'R:  source("scripts/00_executa_tot.R")

scripts <- c(
  "01_importa_2023.R",
  "02_importa_avanc_2026.R",
  "03_importa_sociodem.R",
  "04_construeix_analisi.R"
)

for (s in scripts) {
  message("\n== ", s, " ==")
  # Cada script s'executa en un entorn net perquè sigui independent
  sys.source(here::here("scripts", s), envir = new.env(parent = globalenv()))
}

message("\n== Renderitzant informes ==")
informes <- list.files(here::here("reports"),
  pattern = "\\.qmd$", full.names = TRUE
)
for (inf in informes) {
  status <- system2("quarto", c("render", shQuote(inf)))
  if (status != 0) stop("Ha fallat la renderització de ", basename(inf))
}

# Pàgina web (GitHub Pages, carpeta docs/): l'informe principal és la portada.
# Només conté resultats agregats; les dades no es publiquen.
message("\n== Actualitzant docs/ (GitHub Pages) ==")
dir.create(here::here("docs"), showWarnings = FALSE)
copiat <- file.copy(here::here("reports", "participacio_18h.html"),
  here::here("docs", "index.html"),
  overwrite = TRUE
)
if (!copiat) stop("No s'ha pogut copiar l'informe a docs/index.html")
file.create(here::here("docs", ".nojekyll"))
