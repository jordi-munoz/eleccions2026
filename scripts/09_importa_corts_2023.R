# 09 · Importa els resultats per secció de les eleccions a les Corts de 2023 --
#
# Entrada:
#   · data/raw/2023_cortsvalencianes/Secciones_A2023.ods (Generalitat Valenciana)
#   · data/reference/partits_corts_2023.csv (sigles -> família de partits)
#   · data/reference/municipis_corts_2023.csv (codis dels noms que no
#     coincideixen amb els del Ministeri)
#   · data/processed/municipis.rds (noms i codis INE dels municipis)
# Sortida:
#   · data/processed/seccions_corts_2023.rds (una fila per secció)
#   · data/processed/vots_candidatura_seccio_corts_2023.rds (format llarg)
#
# Al fitxer, la suma dels vots de les candidatures supera en 0-18 vots el camp
# CANDIDATURES en aproximadament la meitat de les seccions (un 0,2 % del total).
# Els percentatges es calculen sobre els vots de les candidatures més els
# blancs, perquè siguin coherents entre ells; la participació, amb els votants
# i el cens del fitxer.

source(here::here("R", "utils.R"))
load_project_functions()

f <- list.files(paths$raw_2023_corts, pattern = "[.]ods$", full.names = TRUE)
if (length(f) != 1) stop("Cal un sol fitxer .ods a ", paths$raw_2023_corts, call. = FALSE)

corts <- read_corts_seccions(f)

codis <- codifica_municipis(
  corts$seccions,
  municipis = read_processed("municipis") |> dplyr::filter(codi_prov %in% FULLS_CORTS),
  manual = read_reference("municipis_corts_2023.csv")
)
afegeix_codi <- function(df) {
  df |>
    dplyr::left_join(codis, by = c("codi_prov", "municipi_gva")) |>
    dplyr::mutate(codi_seccio = paste0(codi_prov, codi_mun, districte, seccio))
}
seccions <- afegeix_codi(corts$seccions)
vots <- afegeix_codi(corts$vots) |> dplyr::select(codi_seccio, sigles, vots)
stopifnot(!anyDuplicated(seccions$codi_seccio))

# Vots vàlids recalculats a partir de les candidatures (vegeu la capçalera)
suma <- vots |> dplyr::summarise(suma = sum(vots), .by = codi_seccio)
seccions <- seccions |>
  dplyr::left_join(suma, by = "codi_seccio") |>
  dplyr::mutate(
    dif_candidatures = dplyr::coalesce(suma, 0) - vots_candidatures,
    vots_candidatures = dplyr::coalesce(suma, 0),
    vots_valids = vots_candidatures + vots_blanc
  ) |>
  dplyr::select(-suma)
message(
  "Vots de candidatures per sobre del camp CANDIDATURES: ",
  sum(seccions$dif_candidatures), " en ", sum(seccions$dif_candidatures != 0),
  " seccions (", round(100 * sum(seccions$dif_candidatures) / sum(seccions$vots_candidatures), 2), " %)"
)

seccions_corts <- afegeix_families_sigles(
  seccions, dplyr::mutate(vots, nom = sigles), read_reference("partits_corts_2023.csv")
) |>
  dplyr::mutate(part_final = 100 * votants / cens) |>
  dplyr::select(-dif_candidatures)

message(
  "Seccions Corts 2023: ", nrow(seccions_corts), " · participació ",
  round(100 * sum(seccions_corts$votants) / sum(seccions_corts$cens), 2), " %"
)

save_processed(seccions_corts, "seccions_corts_2023")
save_processed(vots, "vots_candidatura_seccio_corts_2023")
