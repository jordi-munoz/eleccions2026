# 06 · Fitxer integrat de seccions: resultats 2023 i 2026 + context -----------
#
# Entrada:
#   · data/processed/ (seccions_2023, seccions_2026, vots_candidatura_seccio_*,
#     municipis, sociodem, sociodem_municipis)
#   · data/reference/provincies.csv, families_partits.csv
# Sortida:
#   · data/processed/seccions_2023_2026.rds (una fila per secció)
#   · data/processed/vots_candidatura_seccio_2023_2026.rds (format llarg)
#   · outputs/taules/seccions_2023_2026.csv (ús local, no difondre)
#   · outputs/taules/vots_candidatura_seccio_2023_2026.csv (ús local)
#
# Diccionari de variables: DICCIONARI.md

source(here::here("R", "utils.R"))
load_project_functions()

vots <- dplyr::bind_rows(
  dplyr::mutate(read_processed("vots_candidatura_seccio_2023"), any = 2023L),
  dplyr::mutate(read_processed("vots_candidatura_seccio_2026"), any = 2026L)
) |>
  dplyr::relocate(any, codi_seccio)

seccions <- uneix_seccions(
  read_processed("seccions_2023"),
  read_processed("seccions_2026")
) |>
  afegeix_context(
    provincies = read_reference("provincies.csv"),
    municipis = read_processed("municipis"),
    sociodem = read_processed("sociodem"),
    sociodem_mun = read_processed("sociodem_municipis")
  ) |>
  dplyr::relocate(
    codi_seccio, codi_ca, comunitat, codi_prov, provincia, codi_mun, municipi,
    districte, seccio, a_2023, a_2026, seccio_estable, canvi_cens
  ) |>
  # % de cada família de partits comparable entre anys i canvi
  afegeix_families(
    vf = vots_families(vots, read_families()),
    families = unique(read_families()$familia)
  )


message(
  "Seccions: ", nrow(seccions),
  " · els dos anys: ", sum(seccions$a_2023 & seccions$a_2026),
  " · estables: ", sum(seccions$seccio_estable, na.rm = TRUE)
)

save_processed(seccions, "seccions_2023_2026")
save_processed(vots, "vots_candidatura_seccio_2023_2026")

dir_taules <- here::here("outputs", "taules")
dir.create(dir_taules, showWarnings = FALSE, recursive = TRUE)
readr::write_csv(seccions,
  file.path(dir_taules, "seccions_2023_2026.csv"),
  na = ""
)
readr::write_csv(
  vots,
  file.path(dir_taules, "vots_candidatura_seccio_2023_2026.csv")
)
