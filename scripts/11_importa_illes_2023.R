# 11 · Importa el Parlament de les Illes Balears 2023 per secció -------------
#
# Entrada:
#   · data/raw/2023_illes/dataset-IBESTAT_000199A_000012_*.csv (participació)
#   · data/raw/2023_illes/dataset-IBESTAT_000199A_000081_*.csv (candidatures)
#   · data/reference/partits_illes_2023.csv (sigles -> família de partits)
#   · data/reference/illes_balears_municipis.csv (illa de cada municipi)
# Sortida:
#   · data/processed/seccions_illes_2023.rds (una fila per secció)
#   · data/processed/vots_candidatura_seccio_illes_2023.rds (format llarg)
#
# Les dades per secció no inclouen el vot de l'exterior (CERA). Es validen amb
# els totals de cada illa del mateix cub (seccions + CERA = total de l'illa).

source(here::here("R", "utils.R"))
load_project_functions()

troba <- function(id) {
  f <- list.files(paths$raw_2023_illes,
    pattern = paste0("^dataset-IBESTAT_", id, "_.*[.]csv$"), full.names = TRUE
  )
  if (length(f) != 1) {
    stop("Cal un sol fitxer del cub ", id, " a ", paths$raw_2023_illes,
      call. = FALSE
    )
  }
  f
}
participacio <- read_ibestat_cub(troba("000199A_000012"))
candidatures <- read_ibestat_cub(troba("000199A_000081"))
illes <- seccions_illes(participacio, candidatures)
municipis_illa <- read_reference("illes_balears_municipis.csv")

diferencies <- valida_illes(illes$seccions, participacio, municipis_illa)
if (nrow(diferencies) > 0) {
  print(diferencies)
  stop("Les seccions no quadren amb els totals de les illes", call. = FALSE)
}
message("Validació amb els totals de cada illa: OK")

seccions <- afegeix_families_sigles(
  illes$seccions, illes$vots, read_reference("partits_illes_2023.csv")
) |>
  dplyr::mutate(part_final = 100 * votants / cens)
stopifnot(!anyDuplicated(seccions$codi_seccio))

message(
  "Seccions Parlament 2023: ", nrow(seccions), " · participació ",
  round(100 * sum(seccions$votants) / sum(seccions$cens), 2), " %"
)

save_processed(seccions, "seccions_illes_2023")
save_processed(illes$vots, "vots_candidatura_seccio_illes_2023")
