# 10 · Importa el Parlament Basc 2024 i el Parlament de Navarra 2023 per secció -
#
# Entrada:
#   · data/raw/Euskal-herria/Cas-csv/MesPv24_c.csv (Gobierno Vasco, per mesa)
#   · data/raw/Euskal-herria/Cas-csv/CirPV24_c.csv (totals per territori)
#   · data/raw/Euskal-herria/navarra-2023.csv (Gobierno de Navarra, per mesa)
#   · data/reference/partits_euskadi_2024.csv, partits_navarra_2023.csv
# Sortida:
#   · data/processed/seccions_euskadi_2024.rds, seccions_navarra_2023.rds
#   · data/processed/vots_candidatura_seccio_euskadi_2024.rds,
#     vots_candidatura_seccio_navarra_2023.rds (format llarg)

source(here::here("R", "utils.R"))
load_project_functions()

dir_eh <- paths$raw_euskal_herria

importa <- function(llegit, partits, nom) {
  seccions <- afegeix_families_sigles(
    llegit$seccions, llegit$vots, read_reference(partits)
  ) |>
    dplyr::mutate(part_final = 100 * votants / cens)
  stopifnot(!anyDuplicated(seccions$codi_seccio))
  message(
    nom, ": ", nrow(seccions), " seccions · participació ",
    round(100 * sum(seccions$votants) / sum(seccions$cens), 2), " %"
  )
  save_processed(seccions, paste0("seccions_", nom))
  save_processed(llegit$vots, paste0("vots_candidatura_seccio_", nom))
}

# Parlament Basc 2024: les meses han de sumar els totals de cada territori
basc <- read_parlament_basc(file.path(dir_eh, "Cas-csv", "MesPv24_c.csv"))
totals_th <- readr::read_delim(file.path(dir_eh, "Cas-csv", "CirPV24_c.csv"),
  delim = ";", col_names = FALSE, skip = 2, col_types = readr::cols(.default = "c"),
  locale = readr::locale(encoding = "latin1")
) |>
  dplyr::transmute(
    codi_prov = c("ARABA/ÁLAVA" = "01", "BIZKAIA" = "48", "GIPUZKOA" = "20")[X1],
    cens_oficial = as.numeric(X2), votants_oficial = as.numeric(X3)
  )
dif_th <- basc$seccions |>
  dplyr::summarise(cens = sum(cens), votants = sum(votants), .by = codi_prov) |>
  dplyr::full_join(totals_th, by = "codi_prov") |>
  dplyr::filter(cens != cens_oficial | votants != votants_oficial)
if (nrow(dif_th) > 0) {
  print(dif_th)
  stop("Les meses del Parlament Basc no quadren amb els totals per territori", call. = FALSE)
}
importa(basc, "partits_euskadi_2024.csv", "euskadi_2024")

# Parlament de Navarra 2023 (sense el vot de l'exterior)
importa(
  read_parlament_navarra(file.path(dir_eh, "navarra-2023.csv")),
  "partits_navarra_2023.csv", "navarra_2023"
)
