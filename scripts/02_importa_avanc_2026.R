# 02 · Importa l'avanç de participació 2026 per mesa i agrega per secció ------
#
# Entrada:
#   · data/raw/2026_generals/avanc_participacio/mesas_*.txt
# Sortida:
#   · data/processed/avanc_2026_mesa.rds
#   · data/processed/seccions_avanc_2026.rds

source(here::here("R", "utils.R"))
load_project_functions()

avanc26 <- read_avanc_dir(paths$raw_2026_avanc)

message(
  "Fitxers generats a: ",
  paste(unique(format(avanc26$data_fitxer, "%d/%m/%Y %H:%M")), collapse = ", ")
)
message(
  "Meses: ", nrow(avanc26),
  " · informen a les 18h: ", sum(avanc26$informa_18h)
)

stopifnot(!anyDuplicated(avanc26$codi_mesa))

save_processed(avanc26, "avanc_2026_mesa")
save_processed(seccions_avanc(avanc26), "seccions_avanc_2026")
