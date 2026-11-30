# Diccionari de dades: fitxer integrat de seccions 2023-2026

Fitxers generats per `scripts/06_construeix_seccions_2023_2026.R` (no es
publiquen; vegeu `.gitignore`):

| Fitxer | Contingut |
|---|---|
| `data/processed/seccions_2023_2026.rds` (i `outputs/taules/seccions_2023_2026.csv`) | Una fila per secció censal (codi de 10 dígits) present el 2023, el 2026 o tots dos anys |
| `data/processed/vots_candidatura_seccio_2023_2026.rds` (i `.csv`) | Format llarg: vots de cada candidatura a cada secció, els dos anys |

## Clau i identificació

| Variable | Descripció |
|---|---|
| `codi_seccio` | Codi de secció censal: província (2) + municipi (3) + districte (2) + secció (3). Clau per unir amb altres fonts (INE, cartografia...) |
| `codi_ca`, `comunitat` | Comunitat autònoma (codi del Ministeri de l'Interior) i nom |
| `codi_prov`, `provincia`, `provincia_es` | Província (codi INE) i nom en català i en castellà |
| `codi_mun`, `municipi` | Municipi (codi INE, 3 dígits dins la província) i nom (del fitxer de 2023; buit en municipis creats després) |
| `districte`, `seccio` | Districte i secció |
| `a_2023`, `a_2026` | La secció existeix aquell any |
| `canvi_cens` | Canvi relatiu del cens entre anys (`cens_26 / cens_23 - 1`) |
| `seccio_estable` | Present els dos anys i amb un canvi de cens de ±15 % com a màxim. Les altres probablement s'han redibuixat: la comparació entre anys no és fiable |

## Resultats electorals (sufix `_23` = 2023, `_26` = 2026)

Tots els resultats exclouen el CERA (vot exterior).

| Variable | Descripció |
|---|---|
| `n_meses` | Nombre de meses de la secció |
| `cens` | Cens escrutat |
| `votants_avanc1`, `votants_avanc2` | Votants als avanços de les 14h i de les 18h. El 2023 provenen del fitxer de meses del MIR; el 2026, de l'avanç per mesa (cens × %), i són buits on no hi ha avanç |
| `votants` | Votants totals (inclou el vot per correu) |
| `vots_valids` | Vots a candidatures + vots en blanc |
| `vots_blanc`, `vots_nuls` | Vots en blanc i nuls |
| `vots_<grup>` | Vots per grup: `psoe`, `esquerres_sense_psoe`, `dreta`, `extrema_dreta`, `altres` |
| `vots_<partit>` | Vots dels partits analitzats individualment: `pp`, `vox` (2023 i 2026) i `salf` (només 2026) |
| `part_14h`, `part_18h`, `part_final` | Participació (% sobre el cens) a les 14h, a les 18h i final |
| `pct_votants_post18h` | % de votants que no consten a l'avanç de les 18h (vot per correu + vot entre les 18h i les 20h) |
| `pct_blanc` | % de vots en blanc sobre vàlids |
| `pct_nuls` | % de vots nuls sobre votants |
| `pct_<grup>`, `pct_<partit>` | % sobre vots vàlids. Els grups sumen 100 − `pct_blanc` |
| `pct_bloc_esquerra` | `pct_psoe` + `pct_esquerres_sense_psoe` |
| `pct_bloc_dreta` | `pct_dreta` + `pct_extrema_dreta` |
| `pct_altres_dretes` | Bloc de dretes menys els partits analitzats individualment (PP, Vox i, el 2026, SALF): Junts, PNB, UPN (2023), Falange... |

La classificació de cada candidatura en grups i partits és a
`data/reference/partits_2023.csv` i `data/reference/partits_2026.csv`
(columnes `grup`, `partit` i, el 2026, `nota` amb les decisions discutibles).

## Famílies de partits comparables entre anys

Per comparar partits concrets entre 2023 i 2026, cada agrupació s'assigna a una
família (`data/reference/families_partits.csv`, amb notes que expliquen les
decisions): `psoe`, `pp` (inclou UPN el 2023 i UPN-PP el 2026), `vox`, `salf`
(només 2026), `sumar_podemos` (Sumar 2023; Frente Amplio, Podemos, Compromís i
NC-BC-Podemos-IU-Sumar 2026), `erc`, `junts`, `bildu`, `pnv`, `bng`, `cc`,
`adelante` i `cup` (només 2023).

| Variable | Descripció |
|---|---|
| `pct_fam_<família>_23`, `pct_fam_<família>_26` | % sobre vots vàlids (0 si la família no es presentava aquell any) |
| `dif_fam_<família>` | Canvi 2023-2026 (punts percentuals) |

## Canvis entre anys

| Variable | Descripció |
|---|---|
| `dif_14h`, `dif_18h` | Canvi de participació a les 14h i a les 18h (punts percentuals) |
| `dif_final` | Canvi de participació final (punts percentuals) |

## Context sociodemogràfic (INE, Atles de Distribució de Renda de les Llars, 2024)

S'uneix pel codi de secció de 2024. Les seccions creades o redibuixades després
queden sense dades (`te_sociodem = FALSE`).

| Variable | Descripció |
|---|---|
| `renda_neta_persona`, `renda_neta_llar` | Renda neta mitjana per persona i per llar (euros) |
| `renda_uc_mitjana`, `renda_uc_mediana` | Renda per unitat de consum: mitjana i mediana (euros) |
| `renda_bruta_persona`, `renda_bruta_llar` | Renda bruta mitjana per persona i per llar (euros) |
| `edat_mitjana` | Edat mitjana de la població |
| `pct_menors18`, `pct_65mes` | % de població menor de 18 anys i de 65 anys o més |
| `mida_llar` | Mida mitjana de la llar |
| `pct_llars_unipersonals` | % de llars unipersonals |
| `poblacio` | Població de la secció |
| `pct_espanyola`, `pct_estrangera` | % de població de nacionalitat espanyola i estrangera |
| `te_sociodem` | La secció té dades de l'INE |
| `poblacio_mun` | Població total del municipi (fila municipal de l'INE) |
| `mida_mun` | Tram de mida del municipi: < 1.000, 1.000-5.000, 5.000-20.000, 20.000-50.000, 50.000-100.000, 100.000-500.000, 500.000 o més |

## Fitxer de vots per candidatura (format llarg)

| Variable | Descripció |
|---|---|
| `any` | 2023 o 2026 |
| `codi_seccio` | Codi de secció |
| `codi_candidatura` | Codi de la candidatura en aquella elecció (els codis canvien d'una elecció a l'altra) |
| `codi_agrupacio` | Codi d'agrupació estatal (p. ex. totes les candidatures del PSOE). El 2023 té 6 dígits i el 2026, 4; no són comparables entre anys |
| `sigles` | Sigles de la candidatura |
| `grup`, `partit` | Classificació (vegeu més amunt) |
| `vots` | Vots a la secció |

Per comparar un partit concret entre anys cal fer servir `grup`, `partit` o
les sigles, no els codis.

## Parlament de Catalunya 2024

Fitxers generats per `scripts/07_importa_catalanes_2024.R` a partir dels
resultats per secció de la Generalitat (sense vot de l'exterior):

| Fitxer | Contingut |
|---|---|
| `data/processed/seccions_2024.rds` | Una fila per secció de Catalunya |
| `data/processed/vots_candidatura_seccio_2024.rds` | Format llarg: `codi_seccio`, `sigles`, `nom`, `vots` |
| `data/processed/mapa_seccions_<àmbit>.rds` | Contorns simplificats de les seccions de Catalunya (`catalunya`) i del País Valencià (`pais_valencia`) (sf, WGS84): `codi_seccio`, `municipi_ine` (generat per `08_construeix_mapa_seccions.R`) |

| Variable | Descripció |
|---|---|
| `codi_seccio`, `codi_prov`, `codi_mun`, `districte`, `seccio` | Com al fitxer integrat |
| `municipi`, `comarca` | Noms de la Generalitat |
| `cens` | Cens electoral |
| `votants_13h`, `votants_18h` | Votants als avanços de les 13h i les 18h |
| `votants` | Votants finals ("Participació 20:00" = vàlids + nuls) |
| `vots_blanc`, `vots_nuls`, `vots_candidatures`, `vots_valids` | Com al fitxer integrat |
| `part_final` | Participació (% sobre el cens) |
| `pct_fam_<família>` | % sobre vots vàlids de cada família: `psoe` (PSC), `junts`, `erc`, `pp`, `vox`, `sumar_podemos` (Comuns Sumar), `cup` i `alianca` (Aliança Catalana) |

La classificació és a `data/reference/partits_2024.csv` (sigles -> família;
buida = cap família). Les famílies són les mateixes que les de les generals,
de manera que `pct_fam_<família>` es pot comparar amb `pct_fam_<família>_23`
i `_26` del fitxer integrat.

## Corts Valencianes 2023

Fitxers generats per `scripts/09_importa_corts_2023.R` a partir dels resultats
per secció de la Generalitat Valenciana (eleccions del 28 de maig de 2023,
sense vot de l'exterior):

| Fitxer | Contingut |
|---|---|
| `data/processed/seccions_corts_2023.rds` | Una fila per secció del País Valencià |
| `data/processed/vots_candidatura_seccio_corts_2023.rds` | Format llarg: `codi_seccio`, `sigles`, `vots` |

| Variable | Descripció |
|---|---|
| `codi_seccio`, `codi_prov`, `codi_mun`, `districte`, `seccio` | Com al fitxer integrat (el codi de municipi s'obté del nom) |
| `municipi_gva` | Nom del municipi al fitxer de la Generalitat |
| `cens`, `votants`, `vots_nuls`, `vots_blanc` | Del fitxer |
| `vots_candidatures`, `vots_valids` | Recalculats: suma dels vots de les candidatures (i més els blancs). Al fitxer, el camp CANDIDATURES és un 0,2 % inferior a la suma de les candidatures |
| `part_final` | Participació (% sobre el cens) |
| `pct_fam_<família>` | % sobre vots vàlids: `pp`, `psoe` (PSPV-PSOE), `vox`, `sumar_podemos` (Compromís + Unides Podem-EUPV) |

La classificació és a `data/reference/partits_corts_2023.csv`. Als informes,
aquestes columnes porten el sufix `_23c`.

## Parlament Basc 2024 i Parlament de Navarra 2023

Fitxers generats per `scripts/10_importa_euskal_herria.R` a partir dels
resultats per mesa del Gobierno Vasco (21 d'abril de 2024) i del Gobierno de
Navarra (28 de maig de 2023), sense vot de l'exterior:

| Fitxer | Contingut |
|---|---|
| `data/processed/seccions_euskadi_2024.rds` | Una fila per secció del País Basc |
| `data/processed/seccions_navarra_2023.rds` | Una fila per secció de Navarra |
| `data/processed/vots_candidatura_seccio_euskadi_2024.rds`, `..._navarra_2023.rds` | Format llarg: `codi_seccio`, `sigles`, `vots` |

| Variable | Descripció |
|---|---|
| `codi_seccio`, `codi_prov`, `codi_mun`, `districte`, `seccio`, `municipi` | Com al fitxer integrat |
| `cens`, `votants`, `vots_nuls`, `vots_blanc`, `vots_candidatures`, `vots_valids` | Suma de les meses de la secció |
| `n_meses` | Nombre de meses |
| `part_final` | Participació (% sobre el cens) |
| `pct_fam_<família>` | % sobre vots vàlids. País Basc: `pnv`, `bildu`, `psoe` (PSE-EE), `pp`, `sumar_podemos` (Sumar + Podemos), `vox`. Navarra: `pp` (UPN + PP), `psoe` (PSN), `bildu`, `gbai` (Geroa Bai), `sumar_podemos` (Contigo-Zurekin), `vox` |

La classificació és a `data/reference/partits_euskadi_2024.csv` i
`partits_navarra_2023.csv`. Als informes, aquestes columnes porten el sufix
`_24` (País Basc) i `_23n` (Navarra). La família `gbai` (Geroa Bai) s'afegeix
també al fitxer integrat (`pct_fam_gbai_23`, `pct_fam_gbai_26`).

## Parlament de les Illes Balears 2023

Fitxers generats per `scripts/11_importa_illes_2023.R` a partir dels cubs de
l'IBESTAT de les eleccions del 28 de maig de 2023 (participació i vots de cada
candidatura per secció), sense vot de l'exterior:

| Fitxer | Contingut |
|---|---|
| `data/processed/seccions_illes_2023.rds` | Una fila per secció de les Illes Balears |
| `data/processed/vots_candidatura_seccio_illes_2023.rds` | Format llarg: `codi_seccio`, `sigles`, `nom`, `vots` |

| Variable | Descripció |
|---|---|
| `codi_seccio`, `codi_prov`, `codi_mun`, `districte`, `seccio`, `municipi` | Com al fitxer integrat (el nom del municipi, de l'IBESTAT) |
| `cens`, `votants`, `vots_nuls`, `vots_blanc`, `vots_candidatures`, `vots_valids` | Electors, votants i vots de la secció |
| `part_final` | Participació (% sobre el cens) |
| `pct_fam_<família>` | % sobre vots vàlids: `pp` (PP i Sa Unió de Formentera), `psoe` (PSIB-PSOE i GxF+PSIB-PSOE), `vox`, `sumar_podemos` (Més per Mallorca, Més per Menorca i Unidas Podemos) |

La classificació és a `data/reference/partits_illes_2023.csv`, i l'illa de
cada municipi, a `data/reference/illes_balears_municipis.csv`. Als informes,
aquestes columnes porten el sufix `_23i`.

