# 05 · Importa els resultats definitius de 2026 per mesa i agrega per secció --
#
# Entrada:
#   · data/raw/2026_generals/resultats_mesa/mesas_escrutinio_*.csv
#   · data/raw/2026_generals/resultats_mesa/candidaturas_*.csv
#   · data/raw/2026_generals/resultats_mesa/totales_escrutinio_*.csv
#   · data/reference/partits_2026.csv (classificació de candidatures)
#   · data/processed/avanc_2026_mesa.rds (avanç de participació per mesa)
# Sortida:
#   · data/processed/seccions_2026.rds
#   · data/processed/vots_candidatura_seccio_2026.rds (format llarg)

source(here::here("R", "utils.R"))
load_project_functions()

dir26 <- paths$raw_2026_resultats

escrutini <- read_escrutini_dir(dir26)
message(
  "Meses: ", nrow(escrutini$mesas), " · fitxer de ",
  format(max(escrutini$mesas$data_fitxer), "%d/%m/%Y %H:%M")
)

# Comprovació 1: sumes per província = totals oficials -------------------------
totals <- read_totals_escrutini(
  list.files(dir26,
    pattern = "^totales_escrutinio_.*[.]csv$", full.names = TRUE
  )
)
diferencies <- valida_escrutini(escrutini, totals)
if (nrow(diferencies) > 0) {
  print(diferencies)
  stop("Les meses no quadren amb els totals oficials", call. = FALSE)
}
message("Validació amb els totals oficials: OK (52 províncies)")

# Comprovació 2: totes les candidatures estan classificades -------------------
cand26 <- read_candidatures_csv(
  list.files(dir26, pattern = "^candidaturas_.*[.]csv$", full.names = TRUE)
)
partits26 <- read_reference("partits_2026.csv")
stopifnot(setequal(cand26$codi_candidatura, partits26$codi_candidatura))

# Avanç de participació per mesa (14h i 18h). No n'hi ha per a les províncies
# que no consten al fitxer d'avanç: hi quedaran NA.
avanc <- read_processed("avanc_2026_mesa") |>
  dplyr::transmute(
    codi_mesa,
    votants_avanc1 = dplyr::if_else(
      informa_14h, cens * part_14h / 100, NA_real_
    ),
    votants_avanc2 = dplyr::if_else(
      informa_18h, cens * part_18h / 100, NA_real_
    )
  )
mesas26 <- escrutini$mesas |>
  dplyr::left_join(avanc, by = "codi_mesa")
message(
  "Meses amb avanç de participació: ",
  sum(!is.na(mesas26$votants_avanc2)), " de ", nrow(mesas26)
)

seccions26 <- seccions_mir(
  mesas26,
  vots_grup = vots_grup_seccio(escrutini$vots, partits26),
  vots_partit = vots_grup_seccio(escrutini$vots, partits26,
    columna = "partit",
    nivells = nivells_partit(partits26), resta = NULL
  )
)

save_processed(seccions26, "seccions_2026")
save_processed(
  vots_candidatura_seccio(escrutini$vots, partits26),
  "vots_candidatura_seccio_2026"
)
