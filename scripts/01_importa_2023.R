# 01 · Importa resultats de les generals 2023 per mesa i agrega per secció ----
#
# Entrada:
#   · data/raw/2023_generals/resultats_mesa/*.DAT (format MIR)
#   · data/reference/partits_2023.csv (classificació de candidatures)
# Sortida:
#   · data/processed/seccions_2023.rds
#   · data/processed/municipis.rds
#   · data/processed/vots_candidatura_seccio_2023.rds (format llarg)

source(here::here("R", "utils.R"))
load_project_functions()

dir23 <- paths$raw_2023

mesas23 <- read_mir_mesas(mir_file(dir23, "09"))
vots23 <- read_mir_vots_mesa(mir_file(dir23, "10"))
municipis <- read_mir_municipis(mir_file(dir23, "05"))
partits23 <- read_reference("partits_2023.csv")

# Comprovació: les candidatures del fitxer 03 coincideixen amb la classificació
cand23 <- read_mir_candidatures(mir_file(dir23, "03"))
stopifnot(setequal(cand23$codi_candidatura, partits23$codi_candidatura))

# Comprovació: els vots per candidatura sumen els vots a candidatures de la mesa
check <- vots23 |>
  dplyr::summarise(v = sum(vots), .by = c(codi_seccio, mesa)) |>
  dplyr::inner_join(mesas23, by = c("codi_seccio", "mesa"))
stopifnot(all(check$v == check$vots_candidatures))

seccions23 <- seccions_mir(
  mesas23,
  vots_grup = vots_grup_seccio(vots23, partits23),
  vots_partit = vots_grup_seccio(vots23, partits23,
    columna = "partit",
    nivells = nivells_partit(partits23), resta = NULL
  )
)

save_processed(seccions23, "seccions_2023")
save_processed(municipis, "municipis")
save_processed(
  vots_candidatura_seccio(vots23, partits23,
    col_agrupacio = "codi_acum_nacional"
  ),
  "vots_candidatura_seccio_2023"
)
