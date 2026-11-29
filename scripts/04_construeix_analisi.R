# 04 · Uneix 2023, 2026 i sociodemografia per secció; taula d'anàlisi --------
#
# Entrada:
#   · data/processed/ (seccions_2023, seccions_avanc_2026, municipis,
#     sociodem, sociodem_municipis)
#   · data/reference/provincies.csv
# Sortida:
#   · data/processed/seccions_unides.rds (totes les seccions, amb indicadors)
#   · data/processed/analisi_participacio_18h.rds (seccions analitzables)
#   · outputs/taules/seccions_participacio_18h.csv (ús local, no difondre)

source(here::here("R", "utils.R"))
load_project_functions()

provincies <- read_reference("provincies.csv")
municipis <- read_processed("municipis")

unides <- uneix_seccions(
  read_processed("seccions_2023"),
  read_processed("seccions_avanc_2026")
) |>
  dplyr::left_join(provincies, by = "codi_prov") |>
  dplyr::left_join(municipis, by = c("codi_prov", "codi_mun")) |>
  # Indicadors sociodemogràfics (INE ADRH). S'uneixen pel codi de secció
  # vigent a l'any de referència: les seccions redibuixades després no
  # trobaran correspondència i quedaran amb NA.
  dplyr::left_join(read_processed("sociodem"), by = "codi_seccio") |>
  dplyr::mutate(te_sociodem = !is.na(renda_neta_persona)) |>
  # Població municipal (INE, total del municipi) i trams de mida
  dplyr::left_join(
    read_processed("sociodem_municipis") |>
      dplyr::transmute(
        codi_prov = substr(codi_municipi, 1, 2),
        codi_mun = substr(codi_municipi, 3, 5),
        poblacio_mun = poblacio
      ),
    by = c("codi_prov", "codi_mun")
  ) |>
  dplyr::mutate(mida_mun = mida_municipi(poblacio_mun))

vars_perfil <- names(ETIQUETES_PERFIL)

# Seccions analitzables: presents els dos anys, sense canvis grans de cens
# (probable redibuixat de la secció) i amb un mínim de cens per evitar
# percentatges molt sorollosos.
analisi <- unides |>
  dplyr::filter(
    seccio_estable,
    cens_23 >= 100, cens_informat_18h_26 >= 100,
    votants_23 > 0, votants_avanc2_23 > 0
  ) |>
  afegeix_relatius_provincia(vars_perfil) |>
  ajusta_canvi()

save_processed(unides, "seccions_unides")
save_processed(analisi, "analisi_participacio_18h")

# Exportació en CSV per consultar fora d'R
dir_taules <- here::here("outputs", "taules")
dir.create(dir_taules, showWarnings = FALSE, recursive = TRUE)
analisi |>
  dplyr::select(
    codi_seccio, comunitat, provincia, municipi, cens_23, cens_26,
    part_18h_23, part_18h_26, dif_18h, dif_18h_prov, dif_18h_rel, dif_18h_adj,
    rank_prov, part_final_23, pct_votants_post18h_23, poblacio_mun, mida_mun,
    dplyr::starts_with("pct_") & dplyr::ends_with("_23"),
    dplyr::any_of(read_reference("indicadors_ine.csv")$variable),
    dplyr::any_of("pct_estrangera")
  ) |>
  readr::write_csv(file.path(dir_taules, "seccions_participacio_18h.csv"))
