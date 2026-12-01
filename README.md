# Eleccions generals 2026: anàlisi de participació per secció censal

Comparació de l'avanç de participació a les 18h de les eleccions generals de 2026
amb el de 2023, per secció censal i dins de cada província, segons el perfil
electoral (PSOE, PP, Vox, esquerres sense el PSOE) i sociodemogràfic de cada secció
i la mida del seu municipi.

**Informes:** <https://jordi-munoz.github.io/eleccions2026/> (portada amb els enllaços a tots els informes)

> **Les dades no són en aquest repositori.** Els fitxers originals (resultats per
> mesa, avanç de participació i indicadors de l'INE) i totes les taules derivades
> queden exclosos via `.gitignore`. Els informes publicats contenen resultats
> agregats (per província i per quintil), excepte els mapes interactius de
> l'informe de Catalunya, que porten incrustats els resultats electorals per
> secció (dades públiques del Ministeri de l'Interior i de la Generalitat; cap
> indicador de l'INE per secció).

## Estructura

```
eleccions2026/
├── data/
│   ├── raw/                         # Dades originals (NO al repositori)
│   │   ├── 2023_generals/resultats_mesa/       # Fitxers MIR 02202307 (.DAT)
│   │   ├── 2026_generals/avanc_participacio/   # mesas_PP.txt (avanç 14h i 18h)
│   │   ├── 2026_generals/resultats_mesa/       # Escrutini per mesa, candidatures i totals (CSV)
│   │   ├── 2024_catalanes/          # Parlament 2024 per secció (Generalitat, CSV A20241-*-SE)
│   │   ├── 2023_cortsvalencianes/   # Corts Valencianes 2023 per secció (Generalitat Valenciana, .ods)
│   │   ├── Euskal-herria/           # Parlament Basc 2024 (Cas-csv/MesPv24_c.csv) i de Navarra 2023, per mesa
│   │   ├── 2023_illes/              # Parlament de les Illes Balears 2023 (cubs de l'IBESTAT, CSV)
│   │   ├── cis_pre/                 # Preelectoral del CIS, generals 2026 (estudi 3584, 3584.sav)
│   │   ├── censo_poblacion/         # INE Cens de Població 2021-2026: edat quinquennal per secció
│   │   │                            #   (una taula per província), edat any a any per municipi (68542)
│   │   │                            #   i per nacionalitat a les ciutats principals (68543)
│   │   └── sociodem/                # INE ADRH per secció (taules 30824, 30832)
│   ├── maps/                        # Contorns de seccions de l'INE (SECC_CE_*.shp; NO al repositori)
│   ├── reference/                   # Taules editables a mà (sí al repositori)
│   │   ├── indicadors_ine.csv       # Indicadors INE -> noms de variable
│   │   ├── partits_2023.csv         # Classificació de candidatures 2023 (grup i partit)
│   │   ├── partits_2026.csv         # Classificació de candidatures 2026 (amb notes)
│   │   ├── partits_2024.csv         # Candidatures del Parlament 2024 -> família
│   │   ├── partits_corts_2023.csv   # Candidatures de les Corts 2023 -> família
│   │   ├── municipis_corts_2023.csv # Codis INE dels noms de municipi de les Corts que no coincideixen
│   │   ├── partits_euskadi_2024.csv # Candidatures del Parlament Basc 2024 -> família
│   │   ├── partits_navarra_2023.csv # Candidatures del Parlament de Navarra 2023 -> família
│   │   ├── partits_illes_2023.csv   # Candidatures del Parlament de les Illes Balears 2023 -> família
│   │   ├── illes_balears_municipis.csv # Illa de cada municipi de les Balears
│   │   ├── families_partits.csv     # Famílies de partits comparables 2023-2026
│   │   ├── etiquetes_families.csv   # Noms (ca/es) i colors de les famílies
│   │   └── provincies.csv           # Codis INE, noms i comunitat
│   └── processed/                   # Generat pels scripts (.rds, NO al repositori)
│                                    #   inclou sociodem_municipis.rds (població municipal)
├── R/                               # Funcions reutilitzables
│   ├── read_mir.R                   # Lectors de fitxers MIR (03, 05, 09, 10)
│   ├── read_avanc.R                 # Lector de l'avanç de participació
│   ├── read_escrutini.R             # Lector de l'escrutini 2026 (CSV) i validació
│   ├── read_sociodem.R              # Lector de l'Atles de Renda (INE ADRH)
│   ├── read_catalanes.R             # Lector dels resultats per secció de la Generalitat
│   ├── read_corts.R                 # Lector de les Corts Valencianes i codificació de municipis
│   ├── read_euskal_herria.R         # Lectors del Parlament Basc i del Parlament de Navarra (per mesa)
│   ├── read_illes.R                 # Lector dels cubs de l'IBESTAT (Parlament de les Illes Balears)
│   ├── transferencies.R             # Transferències de vot (lphom), a priori del CIS i validació
│   ├── nous_votants.R               # Lectors del Cens de Població i pesos de la cohort de nous votants
│   ├── mapa.R                       # Dades i widgets dels mapes interactius per secció
│   ├── aggregate.R                  # Mesa -> secció, unió entre eleccions
│   ├── analysis.R                   # Ajust, quintils, correlacions
│   ├── resultats.R                  # Famílies de partits i anàlisi de resultats 2026
│   ├── theme.R                      # Estil gràfic, format de nombres, desat de PNG
│   └── utils.R                      # Rutes i lectura/escriptura
├── scripts/                         # Cadena de processament numerada
│   ├── 00_executa_tot.R
│   ├── 01_importa_2023.R
│   ├── 02_importa_avanc_2026.R
│   ├── 03_importa_sociodem.R
│   ├── 04_construeix_analisi.R      # Taula d'anàlisi de l'informe de les 18h
│   ├── 05_importa_resultats_2026.R  # Resultats definitius 2026 per secció
│   ├── 06_construeix_seccions_2023_2026.R  # Fitxer integrat de seccions
│   ├── 07_importa_catalanes_2024.R  # Parlament 2024 per secció
│   ├── 08_construeix_mapa_seccions.R  # Contorns simplificats de Catalunya i del País Valencià (mapes)
│   ├── 09_importa_corts_2023.R      # Corts Valencianes 2023 per secció
│   ├── 10_importa_euskal_herria.R   # Parlament Basc 2024 i Parlament de Navarra 2023 per secció
│   ├── 11_importa_illes_2023.R      # Parlament de les Illes Balears 2023 per secció
│   ├── 12_estima_transferencies.R   # Transferències de vot per província (lent; no és a 00_executa_tot.R)
│   └── 13_nous_votants.R            # Nous votants (18 anys entre 2023 i 2026) per secció
├── reports/                         # Informes Quarto (.qmd)
│   ├── participacio_18h.qmd         # Avanç de les 18h (2026 vs 2023)
│   ├── resultats_2026_ca.qmd        # Resultats 2026, en català (Espanya o Catalunya)
│   ├── resultats_2026_es.qmd        # Resultats 2026, en castellà (Espanya)
│   ├── resultats_2026_va.qmd        # Resultats 2026 al País Valencià, en valencià
│   ├── resultats_2026_es_comunitat.qmd  # Resultats 2026 al País Basc o a Navarra, en castellà
│   ├── resultats_2026_ib.qmd        # Resultats 2026 a les Illes Balears, en català
│   ├── transferencies_2026.qmd      # Transferències de vot (esborrany, no publicat)
│   ├── _resultats_setup.qmd         # Càlculs i gràfics comuns dels informes de resultats
│   ├── _multi_setup.qmd             # Dades per secció de totes les eleccions d'una comunitat
│   ├── _autonomiques.qmd            # Apartat de les autonòmiques (Parlament 2024, Corts 2023)
│   ├── _mapes_seccions.qmd          # Mapes interactius per secció (Catalunya i País Valencià)
│   ├── _perfil_vot.qmd              # Perfil sociodemogràfic del vot i correlacions entre partits
│   └── _mapa_seccions.js            # Codi dels mapes interactius (selectors, colors, llegenda)
├── docs/                            # Pàgina web (GitHub Pages): portada (index.html, a mà) i informes
├── outputs/                         # NO al repositori
│   ├── figures/                     # Gràfics de l'informe en PNG
│   └── taules/                      # Exportacions CSV per secció (no difondre)
├── tests/testthat/                  # Tests de lectors i agregació
└── DICCIONARI.md                    # Variables del fitxer integrat de seccions
```

### Fitxer integrat de seccions 2023-2026

`scripts/06_construeix_seccions_2023_2026.R` genera
`data/processed/seccions_2023_2026.rds` (i una còpia CSV a `outputs/taules/`):
una fila per secció censal amb els resultats de 2023 i de 2026 (participació,
avanços, vots i percentatges per grup i partit), els canvis entre anys, els
indicadors sociodemogràfics de l'INE i la mida del municipi. També genera els
vots de cada candidatura per secció en format llarg. Totes les variables són a
[DICCIONARI.md](DICCIONARI.md).

Els resultats de 2026 es validen contra el fitxer oficial de totals: les sumes
de les meses han de coincidir, província a província, en meses, cens, votants,
blancs, nuls i vots de cada candidatura; si no, la cadena s'atura.

La documentació dels formats dels fitxers originals és al costat de les dades
(`data/raw/2023_generals/MIR_format_fitxers_FICHEROS.doc` i
`data/raw/2026_generals/avanc_participacio_2026_format.jpg`), i el format
s'explica també als comentaris de `R/read_mir.R` i `R/read_avanc.R`.

## Ús

Cal tenir les dades a `data/raw/` amb l'estructura de dalt. Des de l'arrel del
projecte:

```bash
Rscript scripts/00_executa_tot.R                      # cadena + informe + docs/
Rscript -e 'testthat::test_dir("tests/testthat")'     # tests
```

Paquets: `dplyr`, `tidyr`, `readr`, `purrr`, `stringr`, `here`, `data.table`,
`fixest`, `ggplot2`, `ggrepel`, `plotly`, `modelsummary`, `knitr`, `scales`,
`forcats`, `sf`, `geojsonsf`, `jsonlite`, `leaflet`, `htmlwidgets`, `htmltools`, `readODS`,
`lphom`, `haven`,
`testthat`, i Quarto.

### Informes de resultats 2026

`resultats_2026_ca.qmd`, `resultats_2026_es.qmd` i `resultats_2026_va.qmd`
comparteixen càlculs i gràfics (`_resultats_setup.qmd`) i tenen dos
paràmetres: `ambit` (`espanya`, `catalunya` o `pais_valencia`) i `lang` (`ca`,
`es` o `va`). `va` és català amb formes valencianes. Els apartats comuns dels
informes de comunitat tenen els textos en les tres variants amb `txt(ca, es, va)`.
`resultats_2026_es_comunitat.qmd` és la versió en castellà per al País Basc
(`ambit: euskadi`) i Navarra (`ambit: navarra`), i `resultats_2026_ib.qmd`, la
de les Illes Balears en català (`ambit: illes_balears`). `00_executa_tot.R` genera
aquestes versions a `reports/`:

| Fitxer | Àmbit | Llengua |
|---|---|---|
| `resultats_2026_espanya_ca.html` | Espanya | català |
| `resultats_2026_espanya_es.html` | Espanya | castellà |
| `resultats_2026_espanya_en.html` | Espanya | anglès (`resultats_2026_en.qmd`) |
| `resultats_2026_catalunya_ca.html` | Catalunya | català |
| `resultats_2026_pais_valencia_va.html` | País Valencià | català (valencià) |
| `resultats_2026_euskadi_es.html` | País Basc | castellà |
| `resultats_2026_navarra_es.html` | Navarra | castellà |
| `resultats_2026_illes_balears_ca.html` | Illes Balears | català |

Per renderitzar-ne una a mà: `quarto render reports/resultats_2026_ca.qmd -P ambit:catalunya`.

Els informes de comunitat (Catalunya i País Valencià) hi afegeixen uns
apartats comuns, amb les dades per secció de totes les eleccions disponibles
(`_multi_setup.qmd`): a Catalunya, generals 2023, Parlament 2024 i generals
2026; al País Valencià, Corts 2023 (maig), generals 2023 (juliol) i generals
2026; al País Basc, generals 2023, Parlament Basc 2024 i generals 2026; a
Navarra, Parlament de Navarra 2023 (maig), generals 2023 i 2026; a les Illes
Balears, Parlament 2023 (maig), generals 2023 i 2026. Les eleccions
s'identifiquen pel sufix de les columnes (`23`, `24`, `26`, `23c` per a les
Corts, `23n` per al Parlament de Navarra i `23i` per al de les Illes Balears).
Navarra és uniprovincial: les comparacions "dins de cada província" hi són dins
de la comunitat i l'informe no hi mostra el mapa de calor per províncies. Les
Illes Balears també són una sola província, però hi fa de "província" l'illa
(`agrupa_per_illa()`): les comparacions es fan dins de cada illa i els textos
comuns hi diuen "illa" en lloc de "província" (`u_()` a `_resultats_setup.qmd`). L'apartat 3 (`_autonomiques.qmd`) compara
l'autonòmica de cada comunitat amb les generals.

Els mapes (`_mapes_seccions.qmd`) són dos: resultats de cada partit a cada
elecció i canvis entre parelles d'eleccions. Fan servir els contorns
de l'INE a l'1/1/2026; els resultats de 2023 i de 2024 només es mostren a les
seccions amb el mateix codi i un cens que no varia més d'un ±15 % respecte de
2026. La geometria i els valors s'incrusten una sola vegada a l'HTML (uns
4-5 MB) i els dos mapes la comparteixen. El fons del mapa (Esri) es carrega
d'internet.

L'apartat del perfil del vot (`_perfil_vot.qmd`) analitza el *nivell* de vot
de cada partit i la participació a cada elecció: correlacions intraprovincials amb el
perfil de l'INE, vot per quintils i per mida del municipi, un model amb totes
les variables alhora, correlacions entre parells de partits i estabilitat de la
geografia de cada partit entre eleccions. Usa les seccions amb dades de l'INE i
100 electors o més, ponderades pel cens de cada elecció.
Els textos interpretatius es generen a partir de les dades, de manera que
s'adapten a l'àmbit i a les actualitzacions. Els gràfics es desen també en PNG a
`outputs/figures/resultats_2026_<àmbit>_<llengua>/`.

### Actualitzar la pàgina web

La portada, `docs/index.html`, és una pàgina estàtica mantinguda a mà que
enllaça els informes. `00_executa_tot.R` copia els informes renderitzats a
`docs/` amb el mateix nom que a `reports/`. Per publicar-los cal fer commit i
push de `docs/`:

```bash
git add docs/
git commit -m "docs: actualitza els informes"
git push
```

Si s'afegeix un informe nou, cal incloure'l a la llista `informes` de
`scripts/00_executa_tot.R` i afegir-ne l'enllaç a `docs/index.html`.

## Afegir dades noves

- **Avanç 2026 actualitzat:** substituir els `mesas_*.txt` a
  `data/raw/2026_generals/avanc_participacio/` i tornar a executar la cadena.
  Si arriben les províncies que falten (Àlaba, Guipúscoa, Biscaia, Ceuta, Melilla),
  n'hi ha prou de copiar-les a la mateixa carpeta.
- **Resultats definitius 2026 actualitzats** (p. ex. amb el 100 % escrutat o
  el recompte del CERA): substituir els fitxers de
  `data/raw/2026_generals/resultats_mesa/` i tornar a executar la cadena.
- **Una elecció nova:** els resultats en format MIR (`.DAT`) es llegeixen amb
  `R/read_mir.R` i els CSV d'escrutini amb `R/read_escrutini.R`. Cal una
  classificació `data/reference/partits_<any>.csv` pròpia, perquè els codis
  de candidatura canvien a cada elecció.
- **Altres eleccions:** mateixa convenció `data/raw/<any>_<tipus>/`.
- **Indicadors sociodemogràfics (INE ADRH):** qualsevol taula de l'Atles de
  Renda descarregada en CSV (";") que es deixi a `data/raw/sociodem/` es llegeix
  automàticament. Els indicadors nous s'han d'afegir a
  `data/reference/indicadors_ine.csv` (si no, es descarten amb un avís). L'any
  es tria a `PERIODE_SOCIODEM` (`scripts/03_importa_sociodem.R`).
- **Corts Valencianes 2023:** el fitxer de la Generalitat Valenciana no porta
  el codi de municipi, només el nom. `codifica_municipis()` (`R/read_corts.R`)
  el busca entre els noms del Ministeri (noms bilingües, articles posposats,
  sense accents) i els que no coincideixen van a
  `data/reference/municipis_corts_2023.csv`; si en queda algun, la cadena
  s'atura. Al fitxer, els vots de les candidatures sumen un 0,2 % més que el
  camp CANDIDATURES: els percentatges es calculen sobre la suma de candidatures
  i blancs. Cal el paquet `readODS`.
- **Parlament Basc 2024 i Parlament de Navarra 2023:** resultats per mesa
  amb codi INE de municipi, districte i secció. Les meses del Parlament Basc
  es validen contra els totals per territori (`CirPV24_c.csv`); a Navarra es
  descarten les meses del vot de l'exterior (municipi 990). UPN i PP compten
  junts (família `pp`, com a les generals) i Geroa Bai té família pròpia
  (`gbai`).
- **Parlament de les Illes Balears 2023:** dos cubs de l'IBESTAT en CSV
  (`000199A_000012`, participació, i `000199A_000081`, vots de cada
  candidatura) amb codi de secció. Les seccions no inclouen el vot de
  l'exterior: es validen contra els totals de cada illa del cub (seccions +
  CERA = total). Més per Mallorca, Més per Menorca i Unidas Podemos compten
  com a `sumar_podemos`; Sa Unió de Formentera, com a PP, i GxF+PSIB-PSOE, com
  a PSOE.
- **Altres dades contextuals per secció:** `data/raw/<font>/`, i unir-les
  per `codi_seccio` (10 dígits).
- **Cartografia:** els contorns de seccions de l'INE (`SECC_CE_*.shp`, ETRS89
  UTM 30) van a `data/maps/<carpeta>/`; `08_construeix_mapa_seccions.R` en
  treu les comunitats de `CCA_INE` i els simplifica (`TOLERANCIA_M`). Per fer
  l'informe d'una altra comunitat cal afegir-la a `CCA_INE`, a `CODI_CA_AMBIT`
  (`R/resultats.R`, codi del Ministeri), a `FAMS` (`_resultats_setup.qmd`) i,
  si cal, una columna `ca_<àmbit>` amb els noms dels partits a
  `etiquetes_families.csv`.

### Transferències de vot

`scripts/12_estima_transferencies.R` estima, província per província, les
matrius de transferència entre les generals de 2023 i les de 2026 i entre
l'última autonòmica i les generals de 2026 (Catalunya, País Valencià, Illes
Balears, País Basc i Navarra), amb el paquet `lphom`:

- **Clústers:** dins de cada província, les seccions estables s'agrupen per
  k-means segons el vot de l'elecció d'origen (unes 300 per clúster, entre 60 i
  450) i s'estima dins de cada clúster; les matrius se sumen en vots.
- **Nous votants:** la sortida de `13_nous_votants.R` entra com a columna
  coneguda de l'elecció d'origen (`new_and_exit_voters = "regular"`). Per a les
  autonòmiques s'escala pel temps fins a les generals de 2026.
- **Mètodes:** `lphom`, `tslphom` i `tslphom` amb una matriu a priori del CIS
  (preelectoral, estudi 3584). L'a priori: intenció de vot o, per als
  indecisos, simpatia, ponderada per la probabilitat d'anar a votar;
  postestratificació pel record de vot de 2023 i calibratge (IPF) al resultat
  de 2026 de la província. El CIS només aporta el repartiment entre partits;
  l'abstenció i les baixes surten de `tslphom` sense a priori. Les files sense
  prou entrevistats prenen l'estimació de les dades. El CIS no pregunta pel
  vot a les autonòmiques: aquestes comparacions no tenen a priori.
- **Incertesa i validació:** tres divisions aleatòries de les seccions de cada
  clúster en meitats. La diferència entre meitats dóna l'error estàndard de
  cada cel·la (l'informe marca amb un asterisc les transferències l'interval
  del 95 % de les quals inclou el zero) i la predicció de l'altra meitat,
  l'error fora de mostra. També es compara amb la meitat de control dels
  entrevistats del CIS.
- Els resultats es desen a `data/processed/transferencies/` (una per
  província, es reaprofiten) i `data/processed/transferencies.rds`. La primera
  versió, sense clústers ni nous votants, és a `transferencies_v1`. Triga
  aproximadament una hora en paral·lel (`NUCLIS = 3`); no forma part de
  `00_executa_tot.R`.
- L'informe `reports/transferencies_2026.qmd` es renderitza a mà
  (`quarto render reports/transferencies_2026.qmd`) i encara no es copia a
  `docs/`.

## Decisions metodològiques

- La comparació és **18h contra 18h**: el fitxer de meses MIR de 2023 conté els
  votants del 2n avanç.
- Les seccions amb un canvi de cens superior al ±15 % es consideren redibuixades
  i s'exclouen (paràmetre `max_canvi_cens` a `uneix_seccions()`).
- Els indicadors de l'INE s'uneixen pel codi de secció de l'any de referència
  (2024). Les seccions redibuixades després queden sense dades (<0,1 %).
- La mida del municipi és la població total del municipi segons les files
  municipals de l'Atles de l'INE (que no tenen el secret estadístic de les
  seccions), en trams (`ETIQUETES_MIDA` a `R/analysis.R`).
- El vot per correu no apareix als avanços. Com que el 2023 les eleccions van
  ser al juliol, es controla pel % de votants de 2023 posteriors a les 18h.
- La classificació de partits és una decisió analítica i es pot revisar a
  `data/reference/partits_2023.csv`:
  - columna `grup`: PSOE (amb PSC i federacions); esquerres, sense el PSOE
    (Sumar, ERC, Bildu, BNG, CUP, NC, Geroa Bai, comunistes); dreta; extrema
    dreta; altres (PACMA, CCa, candidatures provincials...);
  - columna `partit`: PP i Vox, que s'analitzen individualment.
