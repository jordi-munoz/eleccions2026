# 12 · Transferències de vot (lphom, tslphom i tslphom amb a priori del CIS) ---
#
# Entrada:
#   · data/processed/seccions_2023_2026.rds
#   · data/processed/nous_votants.rds (script 13)
#   · data/processed/seccions_<autonòmica>.rds (Parlament 2024, Corts 2023,
#     Parlament Basc 2024, Parlament de Navarra 2023, Parlament balear 2023)
#   · data/raw/cis_pre/3584.sav (preelectoral del CIS, generals 2026)
# Sortida:
#   · data/processed/transferencies/<comparació>_<província>.rds (una per
#     província, es reaprofiten si ja existeixen; esborreu-les per tornar a
#     estimar)
#   · data/processed/transferencies.rds (totes juntes)
#
# Comparacions:
#   · g23_g26: generals 2023 -> generals 2026, a les 52 províncies, amb els tres
#     mètodes (vegeu R/transferencies.R)
#   · aut_g26: autonòmiques -> generals 2026 a Catalunya, País Valencià, Illes
#     Balears, País Basc i Navarra, amb lphom i tslphom (el CIS no pregunta pel
#     vot a les autonòmiques)
#
# Disseny:
#   · Unitats: seccions estables amb 50 electors o més, dividides en clústers
#     de perfil electoral semblant dins de cada província (k-means sobre el
#     vot de l'elecció d'origen). S'estima dins de cada clúster i se sumen.
#   · Nous votants: columna coneguda de l'elecció d'origen (script 13). Per a
#     les autonòmiques, s'escalen pel temps entre eleccions.
#   · Incertesa i validació: REPETICIONS divisions aleatòries de les seccions
#     de cada clúster en dues meitats. Cada meitat s'estima per separat: la
#     diferència entre meitats dóna l'error estàndard de cada cel·la, i la
#     predicció dels resultats de l'altra meitat, l'error fora de mostra. Com a
#     referència, també es calcula l'error de lphom sense clústers.
#   · Acord amb el CIS: l'a priori es fa amb una meitat aleatòria dels
#     entrevistats i es compara amb l'altra meitat.
# Triga unes quantes hores; s'executa en paral·lel (NUCLIS processos). Per
# provar-ho amb algunes províncies:
#   PROVINCIES=42,31 Rscript scripts/12_estima_transferencies.R

source(here::here("R", "utils.R"))
load_project_functions()
suppressMessages(library(dplyr))

LAMBDA <- 0.5       # pes de l'a priori a tslphom
MIN_CENS <- 50      # electors mínims per secció
REPETICIONS <- 3    # divisions en meitats per a la incertesa i la validació
NUCLIS <- 3         # processos en paral·lel (cada un pot fer servir ~1 GB)
DATA_G23 <- as.Date("2023-07-23")
DATA_G26 <- as.Date("2026-11-29")
dir_out <- file.path(paths$processed, "transferencies")
dir.create(dir_out, showWarnings = FALSE)
fitxer_log <- file.path(dir_out, "log.txt")

AUTONOMIQUES <- list(
  catalunya = list(fitxer = "seccions_2024", prov = c("08", "17", "25", "43"), data = "2024-05-12"),
  pais_valencia = list(fitxer = "seccions_corts_2023", prov = c("03", "12", "46"), data = "2023-05-28"),
  illes_balears = list(fitxer = "seccions_illes_2023", prov = "07", data = "2023-05-28"),
  euskadi = list(fitxer = "seccions_euskadi_2024", prov = c("01", "20", "48"), data = "2024-04-21"),
  navarra = list(fitxer = "seccions_navarra_2023", prov = "31", data = "2023-05-28")
)

# Estimació d'una província --------------------------------------------------------

#' @param df Seccions de la província amb cens_<yy>, votants_<yy>,
#'   vots_valids_<yy>, pct_fam_<f>_<yy> de les dues eleccions i `nous`.
#' @param df_ccaa El mateix per a tota la comunitat (calibratge del CIS).
#' @param cis CIS amb meitats (NULL: sense a priori).
estima_provincia <- function(df, df_ccaa, prov, yy1, yy2, comparacio, cis = NULL) {
  fitxer <- file.path(dir_out, paste0(comparacio, "_", prov, ".rds"))
  if (file.exists(fitxer)) return(readRDS(fitxer))
  t0 <- Sys.time()
  filtra <- function(d) {
    filter(d, .data[[paste0("cens_", yy1)]] >= MIN_CENS, .data[[paste0("cens_", yy2)]] >= MIN_CENS,
           .data[[paste0("votants_", yy1)]] > 0, .data[[paste0("votants_", yy2)]] > 0) |>
      arrange(codi_seccio)
  }
  df <- filtra(df)
  cats1 <- families_presents(df, yy1)
  cats2 <- families_presents(df, yy2)
  x <- matriu_vots(df, yy1, cats1, nous = df$nous)
  y <- matriu_vots(df, yy2, cats2)
  grup <- clusters_seccions(x[, colnames(x) != "nous", drop = FALSE], seed = as.integer(prov))
  metodes <- c("lphom", "tslphom", if (!is.null(cis)) "tslphom_prior")
  # Abstenció de 2026 a la província: a priori per als nous votants
  abst_prov <- sum(y[, "abst"]) / sum(y)

  # Taules del CIS calibrades (província i comunitat; completa i meitats)
  if (!is.null(cis)) {
    dc <- filtra(df_ccaa)
    xc <- matriu_vots(dc, yy1, cats1, nous = dc$nous)
    yc <- matriu_vots(dc, yy2, cats2)
    obj <- objectius_calibratge(x, y)
    obj_c <- objectius_calibratge(xc, yc)
    ccaa <- unique(cis$ccaa[cis$codi_prov == prov])
    taules <- function(c) list(
      prov = taula_cis_calibrada(filter(c, codi_prov == prov), colnames(x), colnames(y),
                                 "pes_prov", obj$origen, obj$desti),
      ccaa = taula_cis_calibrada(filter(c, ccaa %in% !!ccaa), colnames(x), colnames(y),
                                 "pes_ccaa", obj_c$origen, obj_c$desti)
    )
    t_tot <- taules(cis)
    t_a <- taules(filter(cis, meitat == "A"))
    t_b <- taules(filter(cis, meitat == "B"))$prov
    dist_b <- distribucio_taula(t_b)
  }
  # Ajust de tots els mètodes en un conjunt de seccions d'un clúster
  ajusta_tots <- function(xs, ys, taules_cis = NULL) {
    f <- list(
      lphom = ajusta_transferencies(xs, ys, "lphom"),
      tslphom = ajusta_transferencies(xs, ys, "tslphom")
    )
    if (!is.null(taules_cis)) {
      ap <- prior_cis(taules_cis$prov, taules_cis$ccaa, colnames(xs), colnames(ys), f$tslphom$prop,
                      abst_nous = abst_prov)
      f$tslphom_prior <- ajusta_transferencies(xs, ys, "tslphom_prior", ap, LAMBDA)
      f$tslphom_prior$apriori <- ap
    }
    f
  }

  # Estimació completa, clúster per clúster
  clusters <- sort(unique(grup))
  fits <- lapply(clusters, \(g) ajusta_tots(x[grup == g, , drop = FALSE], y[grup == g, , drop = FALSE],
                                            if (!is.null(cis)) t_tot))
  pes_c <- vapply(clusters, \(g) sum(y[grup == g, ]), numeric(1))
  out <- list(
    comparacio = comparacio, codi_prov = prov, n_seccions = nrow(x), cens = sum(y),
    n_clusters = length(clusters), mida_clusters = as.vector(table(grup)),
    vots = lapply(stats::setNames(metodes, metodes), \(m) suma_matrius(lapply(fits, \(f) f[[m]]$vots))),
    HETe = vapply(metodes, \(m) sum(vapply(fits, \(f) f[[m]]$HETe, numeric(1)) * pes_c) / sum(pes_c), numeric(1))
  )
  if (!is.null(cis)) {
    out$prior <- lapply(fits, \(f) f$tslphom_prior$apriori)
    fits_a <- lapply(clusters, \(g) {
      xs <- x[grup == g, , drop = FALSE]
      ys <- y[grup == g, , drop = FALSE]
      f <- fits[[match(g, clusters)]]
      ap <- prior_cis(t_a$prov, t_a$ccaa, colnames(xs), colnames(ys), f$tslphom$prop,
                      abst_nous = abst_prov)
      ajusta_transferencies(xs, ys, "tslphom_prior", ap, LAMBDA)$vots
    })
    out$vots_prior_a <- suma_matrius(fits_a)
    # Taula de control del CIS (meitat B), en votants reals de la província,
    # perquè es pugui sumar amb les d'altres províncies
    out$cis_b <- list(
      taula = t_b$taula / sum(t_b$taula) * sum(y[, colnames(y) != "abst"]),
      n = stats::setNames(t_b$n, rownames(t_b$taula))
    )
    out$dist_cis <- c(
      vapply(c("lphom", "tslphom"), \(m) distancia_cis(out$vots[[m]], dist_b), numeric(1)),
      tslphom_prior = distancia_cis(out$vots_prior_a, dist_b)
    )
  }

  # Meitats: incertesa i error fora de mostra
  metodes_cv <- c(metodes, "lphom_sense_clusters")
  err <- stats::setNames(numeric(length(metodes_cv)), metodes_cv)
  total_obs <- 0
  meitats <- vector("list", REPETICIONS)
  for (r in seq_len(REPETICIONS)) {
    set.seed(1000 * r + as.integer(prov))
    meitat <- integer(nrow(x))
    for (g in clusters) {
      dins <- which(grup == g)
      meitat[dins] <- sample(rep(1:2, length.out = length(dins)))
    }
    meitats[[r]] <- lapply(1:2, \(h) {
      ent <- meitat == h
      prova <- !ent
      fits_h <- lapply(clusters, \(g) {
        f <- ajusta_tots(x[ent & grup == g, , drop = FALSE], y[ent & grup == g, , drop = FALSE],
                         if (!is.null(cis)) t_tot)
        # Error de predicció a les seccions de prova del mateix clúster
        sel <- prova & grup == g
        f$err <- vapply(metodes, \(m) {
          p <- prediu_desti(f[[m]]$prop, x[sel, , drop = FALSE], y[sel, , drop = FALSE])
          sum(abs(p$obs - p$pred))
        }, numeric(1))
        f
      })
      # Referència sense clústers: lphom amb totes les seccions d'entrenament
      # (agrupades en unes 450 unitats si n'hi ha més, per la memòria)
      ue <- which(ent)
      unitat <- (seq_along(ue) - 1) %/% max(1, ceiling(length(ue) / 450))
      f0 <- ajusta_transferencies(rowsum(x[ue, , drop = FALSE], unitat),
                                  rowsum(y[ue, , drop = FALSE], unitat), "lphom")
      p0 <- prediu_desti(f0$prop, x[prova, , drop = FALSE], y[prova, , drop = FALSE])
      err <<- err + c(Reduce(`+`, lapply(fits_h, `[[`, "err")), lphom_sense_clusters = sum(abs(p0$obs - p0$pred)))
      total_obs <<- total_obs + 2 * sum(p0$obs) # Σ obs de les seccions de prova, per 2 (índex)
      lapply(stats::setNames(metodes, metodes), \(m) suma_matrius(lapply(fits_h, \(f) f[[m]]$vots)))
    })
  }
  out$cv <- 100 * err / total_obs
  out$meitats <- meitats
  saveRDS(out, fitxer)
  cat(format(Sys.time(), "%H:%M"), comparacio, prov, ":", nrow(x), "seccions,", length(clusters),
      "clústers,", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n",
      file = fitxer_log, append = TRUE)
  out
}

# Dades ---------------------------------------------------------------------------
seccions <- read_processed("seccions_2023_2026") |>
  filter(seccio_estable %in% TRUE) |>
  left_join(select(read_processed("nous_votants"), codi_seccio, nous_votants), by = "codi_seccio") |>
  mutate(nous = coalesce(nous_votants, 0))
cis <- cis_amb_meitats(here::here("data", "raw", "cis_pre", "3584.sav"))
prov_ccaa <- distinct(cis, codi_prov, ccaa)
provs_ccaa <- function(p) prov_ccaa$codi_prov[prov_ccaa$ccaa %in% prov_ccaa$ccaa[prov_ccaa$codi_prov == p]]

filtre <- strsplit(Sys.getenv("PROVINCIES"), ",")[[1]]
provs <- sort(unique(seccions$codi_prov))
if (length(filtre) > 0) provs <- intersect(provs, filtre)

tasques <- lapply(provs, \(p) list(
  df = filter(seccions, codi_prov == p), df_ccaa = filter(seccions, codi_prov %in% provs_ccaa(p)),
  prov = p, yy1 = "23", yy2 = "26", comparacio = "g23_g26", cis = TRUE
))
for (ambit in names(AUTONOMIQUES)) {
  a <- AUTONOMIQUES[[ambit]]
  # Nous votants escalats pel temps entre eleccions (cohorts anuals semblants)
  escala <- as.numeric(DATA_G26 - as.Date(a$data)) / as.numeric(DATA_G26 - DATA_G23)
  aut <- read_processed(a$fitxer) |>
    select(codi_seccio, cens, votants, vots_valids, starts_with("pct_fam_")) |>
    rename_with(\(x) paste0(x, "_a"), -codi_seccio)
  df <- seccions |>
    select(codi_seccio, codi_prov, codi_mun, districte, nous, cens_26, votants_26, vots_valids_26,
           ends_with("_26") & starts_with("pct_fam_")) |>
    inner_join(aut, by = "codi_seccio") |>
    filter(abs(cens_26 / cens_a - 1) <= 0.15) |>
    mutate(nous = nous * escala)
  for (p in intersect(a$prov, provs)) {
    tasques[[length(tasques) + 1]] <- list(
      df = filter(df, codi_prov == p), df_ccaa = df, prov = p, yy1 = "a", yy2 = "26",
      comparacio = "aut_g26", cis = FALSE, ambit = ambit
    )
  }
}
# Les províncies grans primer, perquè els processos acabin alhora
tasques <- tasques[order(-vapply(tasques, \(t) nrow(t$df), numeric(1)))]

# Execució en paral·lel -----------------------------------------------------------------
cl <- parallel::makeCluster(NUCLIS)
parallel::clusterEvalQ(cl, {
  source(here::here("R", "utils.R"))
  load_project_functions()
  suppressMessages(library(dplyr))
})
parallel::clusterExport(cl, c("estima_provincia", "LAMBDA", "MIN_CENS", "REPETICIONS",
                              "dir_out", "fitxer_log", "cis"))
res <- parallel::parLapplyLB(cl, tasques, \(t) {
  r <- tryCatch(
    estima_provincia(t$df, t$df_ccaa, t$prov, t$yy1, t$yy2, t$comparacio, if (t$cis) cis),
    error = \(e) {
      cat(t$comparacio, t$prov, "ERROR:", conditionMessage(e), "\n", file = fitxer_log, append = TRUE)
      NULL
    }
  )
  if (!is.null(r) && !is.null(t$ambit)) r$ambit <- t$ambit
  r
})
parallel::stopCluster(cl)

fallen <- vapply(res, is.null, logical(1))
if (any(fallen)) stop(sum(fallen), " estimacions han fallat (vegeu ", fitxer_log, ")", call. = FALSE)
if (length(filtre) == 0) save_processed(tibble::tibble(resultat = res), "transferencies")
