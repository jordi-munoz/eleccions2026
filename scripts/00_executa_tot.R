# Executa tota la cadena: importació -> agregació -> informe ------------------
#
# Ús (des de l'arrel del projecte):
#   Rscript scripts/00_executa_tot.R
# o bé, des d'R:  source("scripts/00_executa_tot.R")

scripts <- c(
  "01_importa_2023.R",
  "02_importa_avanc_2026.R",
  "03_importa_sociodem.R",
  "04_construeix_analisi.R",
  "05_importa_resultats_2026.R",
  "06_construeix_seccions_2023_2026.R",
  "07_importa_catalanes_2024.R",
  "08_construeix_mapa_seccions.R",
  "09_importa_corts_2023.R",
  "10_importa_euskal_herria.R",
  "11_importa_illes_2023.R",
  "13_nous_votants.R"
)

for (s in scripts) {
  message("\n== ", s, " ==")
  # Cada script s'executa en un entorn net perquè sigui independent
  sys.source(here::here("scripts", s), envir = new.env(parent = globalenv()))
}

message("\n== Renderitzant informes ==")
# Cada informe: fitxer .qmd, paràmetres i nom de l'HTML resultant. Els
# informes de resultats es renderitzen diverses vegades amb paràmetres
# diferents; Quarto no permet canviar el nom de sortida amb embed-resources,
# així que es renderitza amb el nom per defecte i després es reanomena.
informes <- list(
  list(
    qmd = "participacio_18h.qmd", params = NULL,
    html = "participacio_18h.html"
  ),
  list(
    qmd = "resultats_2026_ca.qmd", params = c(ambit = "espanya"),
    html = "resultats_2026_espanya_ca.html"
  ),
  list(
    qmd = "resultats_2026_es.qmd", params = c(ambit = "espanya"),
    html = "resultats_2026_espanya_es.html"
  ),
  list(
    qmd = "resultats_2026_en.qmd", params = NULL,
    html = "resultats_2026_espanya_en.html"
  ),
  list(
    qmd = "resultats_2026_ca.qmd", params = c(ambit = "catalunya"),
    html = "resultats_2026_catalunya_ca.html",
    title = "Eleccions generals 2026 a Catalunya: participació i resultats"
  ),
  # País Valencià: català amb formes valencianes (params dins del .qmd)
  list(
    qmd = "resultats_2026_va.qmd", params = NULL,
    html = "resultats_2026_pais_valencia_va.html"
  ),
  # País Basc i Navarra, en castellà
  list(
    qmd = "resultats_2026_es_comunitat.qmd", params = c(ambit = "euskadi"),
    html = "resultats_2026_euskadi_es.html",
    title = "Elecciones generales 2026 en el País Vasco: participación y resultados"
  ),
  list(
    qmd = "resultats_2026_es_comunitat.qmd", params = c(ambit = "navarra"),
    html = "resultats_2026_navarra_es.html",
    title = "Elecciones generales 2026 en Navarra: participación y resultados"
  ),
  # Illes Balears, en català (params dins del .qmd)
  list(
    qmd = "resultats_2026_ib.qmd", params = NULL,
    html = "resultats_2026_illes_balears_ca.html"
  )
)
for (inf in informes) {
  arg_params <- if (length(inf$params) > 0) {
    as.vector(rbind("-P", paste0(names(inf$params), ":", inf$params)))
  }
  arg_title <- if (!is.null(inf$title)) {
    c("-M", shQuote(paste0("title:", inf$title)))
  }
  qmd <- here::here("reports", inf$qmd)
  status <- system2("quarto", c("render", shQuote(qmd), arg_params, arg_title))
  if (status != 0) stop("Ha fallat la renderització de ", inf$qmd)
  html_defecte <- sub("[.]qmd$", ".html", qmd)
  desti <- here::here("reports", inf$html)
  if (html_defecte != desti) {
    if (!file.rename(html_defecte, desti)) {
      stop("No s'ha pogut crear ", inf$html)
    }
  }
}

# Pàgina web (GitHub Pages, carpeta docs/). La portada (docs/index.html) es
# manté a mà i enllaça els informes, que es copien aquí. Només contenen
# resultats agregats; les dades no es publiquen.
message("\n== Actualitzant docs/ (GitHub Pages) ==")
dir.create(here::here("docs"), showWarnings = FALSE)
for (inf in informes) {
  copiat <- file.copy(here::here("reports", inf$html),
    here::here("docs", inf$html),
    overwrite = TRUE
  )
  if (!copiat) stop("No s'ha pogut copiar ", inf$html, " a docs/")
}
file.create(here::here("docs", ".nojekyll"))
