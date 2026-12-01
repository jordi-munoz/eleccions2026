# 13 · Estima els nous votants per secció (cens de població de l'INE) ---------
#
# Nous votants: espanyols que no podien votar a les generals de 2023 (no
# tenien 18 anys el 23-7-2023) i sí a les de 2026 (en tenen 18 el 29-11-2026),
# és a dir, els nascuts entre el 24-7-2005 i el 29-11-2008. L'1 de gener de
# 2026 tenen entre 17 i 20 anys.
#
# Entrada:
#   · data/raw/censo_poblacion/*.csv (Cens de Població, INE; vegeu
#     R/nous_votants.R per a les taules)
#   · data/processed/sociodem.rds i sociodem_municipis.rds (% d'estrangers,
#     ADRH; script 03)
#   · data/processed/seccions_2026.rds (només per comprovar els codis; script 05)
# Sortida:
#   · data/processed/nous_votants.rds (una fila per secció)
#
# Mètode:
#   1. Per secció, població de 15-19 i 20-24 anys a l'1-1-2026.
#   2. Fracció de cada grup que pertany a la cohort segons l'edat any a any del
#      municipi (68542), amb els naixements repartits uniformement dins l'any.
#      Població de la cohort = pes_15_19 * pob_15_19 + pes_20_24 * pob_20_24.
#   3. Correcció per nacionalitat: % d'estrangers de la secció (ADRH) per la
#      ràtio entre el % d'estrangers de la cohort i el de tota la població. La
#      ràtio és la de la ciutat (68543) si és a la taula i, si no, la de la
#      província (68519). Sense dada de secció, s'usa la del municipi.
#   4. Calibratge per província perquè el total d'espanyols de la cohort
#      coincideixi amb el de 68519 (factor_calibratge).
# Supòsits: no es té en compte la mortalitat ni la migració entre l'1-1-2026 i
# les eleccions, ni els espanyols residents a l'estranger (CERA).

source(here::here("R", "utils.R"))
load_project_functions()
suppressMessages(library(dplyr))

PERIODE_CENS <- 2026
DATA_ANTERIOR <- as.Date("2023-07-23") # generals 2023
DATA_ELECCIO <- as.Date("2026-11-29") # generals 2026

naix_ini <- naix_limit_18(DATA_ANTERIOR) + 1
naix_fi <- naix_limit_18(DATA_ELECCIO)
edats <- unlist(GRUPS_EDAT_CENS, use.names = FALSE)
pesos <- setNames(pesos_cohort(edats, naix_ini, naix_fi, PERIODE_CENS), edats)
message(
  "Cohort: nascuts entre ", naix_ini, " i ", naix_fi, ". Pesos per edat a l'1-1-",
  PERIODE_CENS, ": ",
  paste0(names(pesos)[pesos > 0], " anys = ", round(pesos[pesos > 0], 3),
    collapse = ", "
  )
)

# 1. Població per secció -------------------------------------------------------
fitxers <- list.files(paths$raw_censo, pattern = "\\.csv$", full.names = TRUE)
fitxers_seccio <- fitxers[vapply(fitxers, es_taula_seccions, logical(1))]
seccions <- bind_rows(lapply(fitxers_seccio, read_censo_seccions,
  periode = PERIODE_CENS
))
stopifnot(
  !anyDuplicated(seccions$codi_seccio),
  n_distinct(seccions$codi_prov) == 52
)

# 2. Pes de la cohort dins de cada grup quinquennal, per municipi --------------
edat_mun <- read_censo_edat_municipis(
  file.path(paths$raw_censo, "68542.csv"), PERIODE_CENS, edats
)
pesos_mun <- pesos_grups_municipi(edat_mun, pesos)
# Municipis sense ningú en un grup: pes del conjunt de la província
pesos_prov <- edat_mun |>
  mutate(codi_municipi = substr(codi_municipi, 1, 2)) |>
  pesos_grups_municipi(pesos) |>
  rename(codi_prov = codi_municipi, pes_15_19_prov = pes_15_19,
         pes_20_24_prov = pes_20_24)

# 3. Correcció per nacionalitat --------------------------------------------------
nac_prov <- read_censo_nacionalitat(file.path(paths$raw_censo, "68519.csv"),
  PERIODE_CENS, "prov"
)
rati_prov <- rati_estrangers_cohort(nac_prov, pesos)
rati_ciutat <- rati_estrangers_cohort(
  read_censo_nacionalitat(file.path(paths$raw_censo, "68543.csv"),
    PERIODE_CENS, "ciutat"
  ),
  pesos
)
estr_seccio <- read_processed("sociodem") |>
  select(codi_seccio, pct_estrangera_seccio = pct_estrangera)
estr_mun <- read_processed("sociodem_municipis") |>
  select(codi_municipi, pct_estrangera_mun = pct_estrangera)

nous_votants <- seccions |>
  left_join(pesos_mun, by = "codi_municipi") |>
  left_join(pesos_prov, by = "codi_prov") |>
  mutate(
    pes_15_19 = coalesce(pes_15_19, pes_15_19_prov),
    pes_20_24 = coalesce(pes_20_24, pes_20_24_prov),
    cohort_total = pes_15_19 * pob_15_19 + pes_20_24 * pob_20_24
  ) |>
  left_join(estr_seccio, by = "codi_seccio") |>
  left_join(estr_mun, by = "codi_municipi") |>
  left_join(select(rati_ciutat, codi_municipi = codi, rati_ciutat = rati_estr),
    by = "codi_municipi"
  ) |>
  left_join(select(rati_prov, codi_prov = codi, rati_prov = rati_estr),
    by = "codi_prov"
  ) |>
  mutate(
    font_estrangers = case_when(
      !is.na(pct_estrangera_seccio) ~ "seccio",
      !is.na(pct_estrangera_mun) ~ "municipi",
      .default = NA_character_
    ),
    font_rati = if_else(is.na(rati_ciutat), "provincia", "ciutat"),
    pct_estrangera_cohort = pmin(
      coalesce(pct_estrangera_seccio, pct_estrangera_mun) *
        coalesce(rati_ciutat, rati_prov),
      100
    ),
    nous_votants = cohort_total * (1 - pct_estrangera_cohort / 100)
  )

# 4. Calibratge: el total d'espanyols de la cohort de cada província ha de
# coincidir amb el del cens de 2026 (68519); el % d'estrangers de l'ADRH és
# d'un any anterior
espanyols_prov <- nac_prov |>
  filter(edat %in% edats) |>
  summarise(
    espanyols_ref = sum(pesos[as.character(edat)] * (total - estrangera)),
    .by = codi
  )
nous_votants <- nous_votants |>
  left_join(espanyols_prov, by = c("codi_prov" = "codi")) |>
  mutate(
    factor_calibratge = espanyols_ref / sum(nous_votants),
    .by = codi_prov
  ) |>
  mutate(nous_votants = nous_votants * factor_calibratge) |>
  select(
    codi_seccio, codi_municipi, codi_prov, poblacio, pob_15_19, pob_20_24,
    pes_15_19, pes_20_24, cohort_total, pct_estrangera_cohort, nous_votants,
    factor_calibratge, font_estrangers, font_rati
  )
attr(nous_votants, "periode_cens") <- PERIODE_CENS
attr(nous_votants, "naixement") <- c(naix_ini, naix_fi)

# Comprovacions ------------------------------------------------------------------
if (anyNA(nous_votants$nous_votants)) {
  stop("Hi ha seccions sense estimació (falta el % d'estrangers de l'ADRH)",
    call. = FALSE
  )
}

# La cohort de les seccions (edat quinquennal x pesos municipals) ha de sumar
# el mateix que la de la taula provincial d'edat any a any
cohort_ref <- nac_prov |>
  filter(edat %in% edats) |>
  summarise(cohort = sum(pesos[as.character(edat)] * total))
message(
  "Cohort (totes les nacionalitats): ", round(sum(nous_votants$cohort_total)),
  " a les seccions vs ", round(cohort_ref$cohort), " a 68519"
)
message(
  "Nous votants espanyols: ", round(sum(nous_votants$nous_votants)),
  ". Factor de calibratge per província: entre ",
  round(min(nous_votants$factor_calibratge), 3), " i ",
  round(max(nous_votants$factor_calibratge), 3)
)

seccions_2026 <- read_processed("seccions_2026")
message(
  "Seccions electorals de 2026 amb estimació: ",
  sum(seccions_2026$codi_seccio %in% nous_votants$codi_seccio), " de ",
  nrow(seccions_2026), " (les altres s'han creat després de l'1-1-",
  PERIODE_CENS, ")"
)

save_processed(nous_votants, "nous_votants")
