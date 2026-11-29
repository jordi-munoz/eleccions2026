# 03 · Importa indicadors sociodemogràfics per secció (INE, ADRH) -------------
#
# Entrada:
#   · data/raw/sociodem/*.csv (taules ADRH de l'INE)
#   · data/reference/indicadors_ine.csv (correspondència d'indicadors)
# Sortida:
#   · data/processed/sociodem.rds (per secció)
#   · data/processed/sociodem_municipis.rds (per municipi)
#
# Per canviar l'any de referència, modificar PERIODE_SOCIODEM.

PERIODE_SOCIODEM <- 2024

source(here::here("R", "utils.R"))
load_project_functions()

sociodem <- read_sociodem_dir(
  paths$raw_sociodem,
  periode = PERIODE_SOCIODEM,
  indicadors = read_reference("indicadors_ine.csv")
)
attr(sociodem, "periode") <- PERIODE_SOCIODEM

stopifnot(!anyDuplicated(sociodem$codi_seccio))
message(
  "Seccions: ", nrow(sociodem), " · amb renda per persona: ",
  sum(!is.na(sociodem$renda_neta_persona))
)

save_processed(sociodem, "sociodem")

# Totals municipals (població completa, sense el secret estadístic de secció)
sociodem_mun <- read_sociodem_dir(
  paths$raw_sociodem,
  periode = PERIODE_SOCIODEM,
  indicadors = read_reference("indicadors_ine.csv"),
  nivell = "municipi"
)
attr(sociodem_mun, "periode") <- PERIODE_SOCIODEM
stopifnot(!anyDuplicated(sociodem_mun$codi_municipi))
save_processed(sociodem_mun, "sociodem_municipis")
