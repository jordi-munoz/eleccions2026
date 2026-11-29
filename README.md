# Eleccions generals 2026: anàlisi de participació per secció censal

Comparació de l'avanç de participació a les 18h de les eleccions generals de 2026
amb el de 2023, per secció censal i dins de cada província, segons el perfil
electoral (PSOE, PP, Vox, esquerres sense el PSOE) i sociodemogràfic de cada secció
i la mida del seu municipi.

**Informe:** <https://jordi-munoz.github.io/eleccions2026/>

> **Les dades no són en aquest repositori.** Els fitxers originals (resultats per
> mesa, avanç de participació i indicadors de l'INE) i totes les taules derivades
> queden exclosos via `.gitignore`. L'informe publicat només conté resultats
> agregats (per província i per quintil).

## Estructura

```
eleccions2026/
├── data/
│   ├── raw/                         # Dades originals (NO al repositori)
│   │   ├── 2023_generals/resultats_mesa/       # Fitxers MIR 02202307 (.DAT)
│   │   ├── 2026_generals/avanc_participacio/   # mesas_PP.txt (avanç 14h i 18h)
│   │   └── sociodem/                # INE ADRH per secció (taules 30824, 30832)
│   ├── reference/                   # Taules editables a mà (sí al repositori)
│   │   ├── indicadors_ine.csv       # Indicadors INE -> noms de variable
│   │   ├── partits_2023.csv         # Classificació de candidatures (grup i partit)
│   │   └── provincies.csv           # Codis INE, noms i comunitat
│   └── processed/                   # Generat pels scripts (.rds, NO al repositori)
│                                    #   inclou sociodem_municipis.rds (població municipal)
├── R/                               # Funcions reutilitzables
│   ├── read_mir.R                   # Lectors de fitxers MIR (03, 05, 09, 10)
│   ├── read_avanc.R                 # Lector de l'avanç de participació
│   ├── read_sociodem.R              # Lector de l'Atles de Renda (INE ADRH)
│   ├── aggregate.R                  # Mesa -> secció, unió entre eleccions
│   ├── analysis.R                   # Ajust, quintils, correlacions
│   ├── theme.R                      # Estil gràfic, format de nombres, desat de PNG
│   └── utils.R                      # Rutes i lectura/escriptura
├── scripts/                         # Cadena de processament numerada
│   ├── 00_executa_tot.R
│   ├── 01_importa_2023.R
│   ├── 02_importa_avanc_2026.R
│   ├── 03_importa_sociodem.R
│   └── 04_construeix_analisi.R
├── reports/                         # Informes Quarto (.qmd)
│   └── participacio_18h.qmd
├── docs/                            # Pàgina web (GitHub Pages): index.html = informe
├── outputs/                         # NO al repositori
│   ├── figures/                     # Gràfics de l'informe en PNG
│   └── taules/                      # Exportacions CSV per secció (no difondre)
└── tests/testthat/                  # Tests de lectors i agregació
```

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
`fixest`, `ggplot2`, `plotly`, `modelsummary`, `knitr`, `scales`, `forcats`,
`testthat`, i Quarto.

### Actualitzar la pàgina web

`00_executa_tot.R` copia l'informe renderitzat a `docs/index.html`. Per
publicar-lo, cal fer commit i push d'aquest fitxer:

```bash
git add docs/index.html
git commit -m "docs: actualitza l'informe"
git push
```

## Afegir dades noves

- **Avanç 2026 actualitzat:** substituir els `mesas_*.txt` a
  `data/raw/2026_generals/avanc_participacio/` i tornar a executar la cadena.
  Si arriben les províncies que falten (Àlaba, Guipúscoa, Biscaia, Ceuta, Melilla),
  n'hi ha prou de copiar-les a la mateixa carpeta.
- **Resultats definitius 2026 (format MIR):** crear
  `data/raw/2026_generals/resultats_mesa/` amb els `.DAT`. Les funcions de
  `R/read_mir.R` serveixen per a qualsevol elecció en format MIR; caldrà un
  script nou (p. ex. `05_importa_resultats_2026.R`, que reutilitzi
  `seccions_mir()`) i una classificació `data/reference/partits_2026.csv`,
  perquè els codis de candidatura canvien a cada elecció.
- **Altres eleccions:** mateixa convenció `data/raw/<any>_<tipus>/`.
- **Indicadors sociodemogràfics (INE ADRH):** qualsevol taula de l'Atles de
  Renda descarregada en CSV (";") que es deixi a `data/raw/sociodem/` es llegeix
  automàticament. Els indicadors nous s'han d'afegir a
  `data/reference/indicadors_ine.csv` (si no, es descarten amb un avís). L'any
  es tria a `PERIODE_SOCIODEM` (`scripts/03_importa_sociodem.R`).
- **Altres dades contextuals per secció** (cartografia, etc.):
  `data/raw/<font>/`, i unir-les per `codi_seccio` (10 dígits).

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
