# 07 · Importa els resultats per secció de les eleccions al Parlament de 2024 --
#
# Entrada:
#   · data/raw/2024_catalanes/A20241-Participació-SE.csv
#   · data/raw/2024_catalanes/A20241-Vots-SE.csv
#   · data/reference/partits_2024.csv (sigles -> família de partits)
# Sortida:
#   · data/processed/seccions_2024.rds (una fila per secció de Catalunya)
#   · data/processed/vots_candidatura_seccio_2024.rds (format llarg)

source(here::here("R", "utils.R"))
load_project_functions()

dir24 <- paths$raw_2024_catalanes
fitxer <- function(patro) {
  f <- list.files(dir24, pattern = patro, full.names = TRUE)
  if (length(f) != 1) stop("Cal un sol fitxer ", patro, " a ", dir24, call. = FALSE)
  f
}

participacio <- read_catalanes_participacio(fitxer("-Participaci.*-SE[.]csv$"))
vots <- read_catalanes_vots(fitxer("-Vots-SE[.]csv$"))

# Comprovació: els vots per candidatura sumen els vots a candidatures
quadra <- vots |>
  dplyr::summarise(suma = sum(vots), .by = codi_seccio) |>
  dplyr::full_join(participacio, by = "codi_seccio") |>
  dplyr::filter(dplyr::coalesce(suma, 0) != vots_candidatures)
if (nrow(quadra) > 0) {
  stop(nrow(quadra), " seccions on els vots per candidatura no quadren",
    call. = FALSE
  )
}

seccions24 <- afegeix_families_sigles(
  participacio, vots, read_reference("partits_2024.csv")
) |>
  dplyr::mutate(part_final = 100 * votants / cens)

message(
  "Seccions 2024: ", nrow(seccions24), " · cens ",
  format(sum(seccions24$cens), big.mark = ".", decimal.mark = ","), " · participació ",
  round(100 * sum(seccions24$votants) / sum(seccions24$cens), 2), " %"
)

save_processed(seccions24, "seccions_2024")
save_processed(vots, "vots_candidatura_seccio_2024")
