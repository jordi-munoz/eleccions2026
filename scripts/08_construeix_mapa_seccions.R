# 08 · Cartografia de les seccions censals per als mapes dels informes ---------
#
# Entrada:
#   · data/maps/España_Seccionado2026_ETRS89H30/SECC_CE_20260101.shp
#     (INE, contorns de les seccions censals a 1/1/2026)
# Sortida (una per àmbit de CCA_INE):
#   · data/processed/mapa_seccions_<àmbit>.rds (sf en WGS84, simplificat)
#
# Els contorns se simplifiquen perquè els mapes interactius dels informes
# (que porten la geometria incrustada a l'HTML) no pesin massa. Cada polígon se
# simplifica per separat: entre seccions veïnes hi pot haver petites
# escletxes, invisibles a les escales del mapa.

source(here::here("R", "utils.R"))
load_project_functions()

TOLERANCIA_M <- 25 # tolerància de simplificació (metres)
# Codi de comunitat de l'INE (camp CCA; no coincideix amb el del Ministeri)
CCA_INE <- c(
  catalunya = "09", pais_valencia = "10", euskadi = "16", navarra = "15",
  illes_balears = "04"
)

shp <- list.files(paths$mapes,
  pattern = "^SECC_CE_.*[.]shp$", recursive = TRUE, full.names = TRUE
)
if (length(shp) != 1) {
  stop("Cal un sol fitxer SECC_CE_*.shp a ", paths$mapes, call. = FALSE)
}
contorns <- sf::st_read(shp, quiet = TRUE)

for (ambit in names(CCA_INE)) {
  mapa <- contorns |>
    dplyr::filter(CCA == CCA_INE[[ambit]]) |>
    dplyr::transmute(codi_seccio = CUSEC, municipi_ine = NMUN) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = TOLERANCIA_M) |>
    sf::st_transform(4326) |>
    sf::st_make_valid()

  stopifnot(!anyDuplicated(mapa$codi_seccio))
  message("Seccions al mapa (", ambit, "): ", nrow(mapa))
  save_processed(mapa, paste0("mapa_seccions_", ambit))
}
