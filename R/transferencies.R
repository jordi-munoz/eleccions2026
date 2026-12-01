# Transferències de vot entre eleccions (inferència ecològica amb lphom) --------
#
# Per a cada província, les seccions censals es divideixen en clústers de
# perfil electoral semblant (k-means sobre el vot de l'elecció d'origen) i les
# matrius de transferència s'estimen dins de cada clúster, amb les seccions
# com a unitats. Les matrius dels clústers (en vots) se sumen per obtenir la
# provincial, i les provincials, les de cada comunitat i d'Espanya. Mètodes:
#   · lphom: el model bàsic (homogeneïtat dins del clúster)
#   · tslphom: el model en dues etapes, que ajusta una matriu a cada unitat
#   · tslphom amb a priori: tslphom amb una matriu inicial (argument
#     `apriori`) construïda amb l'enquesta preelectoral del CIS (prior_cis())
# Els nous votants (els qui han fet 18 anys entre les dues eleccions, script
# 13) entren com a columna coneguda de la primera elecció
# (new_and_exit_voters = "regular").

# Categories ----------------------------------------------------------------------

#' Famílies que s'analitzen a Espanya i, si hi tenen pes, a cada província
FAMS_COMUNES <- c("psoe", "pp", "vox", "sumar_podemos", "salf")
FAMS_TERRITORIALS <- c(
  "erc", "junts", "cup", "alianca", "alhora", "pnv", "bildu", "gbai", "bng", "cc", "adelante"
)
#' Famílies territorials que s'analitzen per separat encara que no arribin al
#' llindar (Alhora, a Catalunya)
FAMS_SEMPRE <- c("alhora")
#' Ordre de les categories a les taules
ORDRE_CATEGORIES <- c(
  "psoe", "pp", "vox", "sumar_podemos", "salf", "erc", "junts", "cup", "alianca", "alhora",
  "pnv", "bildu", "gbai", "bng", "cc", "adelante", "nacionalistes", "otros", "abst",
  "nous", "NET_ENTRIES", "NET_EXITS"
)

#' Famílies amb columnes pct_fam_<f>_<yy> que superen un llindar en un territori
#'
#' @param df Seccions (una fila per secció) amb vots_valids_<yy> i
#'   pct_fam_<f>_<yy>.
#' @param yy Sufix de l'elecció.
#' @param min_pct % mínim sobre vàlids al territori per analitzar una família
#'   territorial per separat (les comunes i FAMS_SEMPRE s'inclouen sempre que
#'   tinguin vots).
families_presents <- function(df, yy, min_pct = 2) {
  valids <- sum(df[[paste0("vots_valids_", yy)]], na.rm = TRUE)
  pct <- vapply(c(FAMS_COMUNES, FAMS_TERRITORIALS), \(f) {
    col <- paste0("pct_fam_", f, "_", yy)
    if (!col %in% names(df)) return(0)
    100 * sum(df[[col]] * df[[paste0("vots_valids_", yy)]], na.rm = TRUE) / valids
  }, numeric(1))
  names(pct)[(names(pct) %in% c(FAMS_COMUNES, FAMS_SEMPRE) & pct > 0) | pct >= min_pct]
}

#' Matriu de vots per secció: famílies, altres (resta de candidatures, blancs i
#' nuls), abstenció i, si s'indica, nous votants (darrera columna). Les files
#' sumen el cens (més els nous votants).
matriu_vots <- function(df, yy, fams, nous = NULL) {
  valids <- df[[paste0("vots_valids_", yy)]]
  v <- vapply(fams, \(f) {
    p <- df[[paste0("pct_fam_", f, "_", yy)]]
    round(dplyr::coalesce(p, 0) * valids / 100)
  }, numeric(nrow(df)))
  v <- matrix(v, nrow = nrow(df), dimnames = list(df$codi_seccio, fams))
  votants <- df[[paste0("votants_", yy)]]
  m <- cbind(v, otros = votants - rowSums(v), abst = df[[paste0("cens_", yy)]] - votants)
  if (!is.null(nous)) m <- cbind(m, nous = round(nous))
  m[m < 0] <- 0
  m
}

# Clústers ------------------------------------------------------------------------

#' Clústers de seccions de perfil electoral semblant dins d'una província
#'
#' k-means sobre el percentatge de cada categoria sobre el cens (inclosa
#' l'abstenció). k = nombre de seccions / `mida_objectiu`; els clústers de
#' més de `max_seccions` es tornen a dividir (perquè els programes lineals de
#' lphom no superin la memòria) i els de menys de `min_seccions` s'ajunten al
#' clúster de centre més proper.
#'
#' @param x Matriu de vots de l'elecció d'origen (sense nous votants).
#' @return Vector enter amb el clúster de cada fila.
clusters_seccions <- function(x, mida_objectiu = 300, max_seccions = 450,
                              min_seccions = 60, seed = 1) {
  perfil <- x / rowSums(x)
  n <- nrow(perfil)
  k <- max(1, ceiling(n / mida_objectiu))
  set.seed(seed)
  grup <- if (k == 1) rep(1L, n) else stats::kmeans(perfil, k, nstart = 25, iter.max = 50)$cluster
  # Divideix els clústers massa grans
  repeat {
    mida <- table(grup)
    gran <- as.integer(names(mida)[mida > max_seccions])
    if (length(gran) == 0) break
    for (g in gran) {
      dins <- which(grup == g)
      sub <- stats::kmeans(perfil[dins, , drop = FALSE], 2, nstart = 10)$cluster
      grup[dins[sub == 2]] <- max(grup) + 1L
    }
  }
  # Ajunta els massa petits al clúster de centre més proper
  repeat {
    mida <- table(grup)
    if (length(mida) == 1 || all(mida >= min_seccions)) break
    g <- as.integer(names(mida)[which.min(mida)])
    centres <- rowsum(perfil, grup) / as.vector(table(grup))
    altres <- setdiff(rownames(centres), as.character(g))
    dist <- apply(centres[altres, , drop = FALSE], 1, \(c) sum((c - centres[as.character(g), ])^2))
    grup[grup == g] <- as.integer(names(which.min(dist)))
  }
  as.integer(factor(grup))
}

# Estimació -------------------------------------------------------------------------

#' Ajusta un dels mètodes i en retorna els elements que es fan servir després
#'
#' @param metode "lphom", "tslphom" o "tslphom_prior".
#' @param escenari Argument `new_and_exit_voters`: "regular" si la darrera
#'   columna de `x` són els nous votants.
#' @param apriori Matriu inicial (proporcions) per a "tslphom_prior".
ajusta_transferencies <- function(x, y, metode, apriori = NULL, lambda = 0.5,
                                  escenari = "regular") {
  m <- switch(metode,
    lphom = lphom::lphom(x, y, new_and_exit_voters = escenari, verbose = FALSE),
    tslphom = lphom::tslphom(x, y, new_and_exit_voters = escenari, verbose = FALSE),
    tslphom_prior = lphom::tslphom(x, y,
      new_and_exit_voters = escenari, apriori = apriori, lambda = lambda, verbose = FALSE
    )
  )
  list(vots = m$VTM.complete.votes, prop = m$VTM.complete, HETe = m$HETe)
}

#' Prediu la segona elecció a partir de la primera amb una matriu global
#'
#' Només es comparen les categories de la segona elecció (partits, altres i
#' abstenció), que són les observades: les sortides del cens no es coneixen.
#'
#' @param prop Proporcions per files (incloses entrades i sortides netes).
#' @return Llista amb la predicció i l'observat (mateixes columnes).
prediu_desti <- function(prop, x, y) {
  origen <- cbind(x, NET_ENTRIES = pmax(rowSums(y) - rowSums(x), 0))
  files <- intersect(colnames(origen), rownames(prop))
  cols <- intersect(colnames(y), colnames(prop))
  pred <- origen[, files, drop = FALSE] %*% prop[files, cols, drop = FALSE]
  list(pred = pred, obs = y[, cols, drop = FALSE])
}

#' Error de predicció (índex d'error, %): 100 · Σ|obs − pred| / (2 · Σ obs)
error_prediccio <- function(prop, x, y) {
  p <- prediu_desti(prop, x, y)
  100 * sum(abs(p$obs - p$pred)) / (2 * sum(p$obs))
}

# A priori de l'enquesta del CIS -----------------------------------------------

#' Codis del CIS 3584 -> categories
#'
#' Origen (RECUERDO, vot a les generals de 2023) i destinació (VOTOSIMG, vot
#' més simpatia a les de 2026: la intenció dels decidits i el partit més
#' proper dels indecisos). Els vots a partits que no s'analitzen en un
#' territori, els blancs i els nuls van a "otros". NA: no es fa servir (no
#' recorda, no sap, no contesta, sense dret a vot el 2023 per nacionalitat).
CIS_RECORD <- c(
  `1` = "psoe", `2` = "pp", `3` = "vox", `21` = "sumar_podemos", `503` = "cc",
  `901` = "erc", `902` = "junts", `1201` = "bng", `1501` = "pp", `1601` = "pnv",
  `1602` = "bildu", `6` = "otros", `8995` = "otros", `8996` = "otros",
  `9977` = "otros", `9997` = "abst", `9995` = "nous"
)
CIS_VOT <- c(
  `1` = "psoe", `2` = "pp", `3` = "vox", `8` = "sumar_podemos", `30` = "sumar_podemos",
  `404` = "sumar_podemos", `1004` = "sumar_podemos", `508` = "sumar_podemos",
  `28` = "salf", `101` = "adelante", `507` = "cc", `901` = "erc", `902` = "junts",
  `1201` = "bng", `1501` = "pp", `1502` = "gbai", `1601` = "pnv", `1602` = "bildu",
  `6` = "otros", `12` = "otros", `13` = "otros", `27` = "otros", `31` = "otros",
  `32` = "otros", `33` = "otros", `202` = "otros", `506` = "otros", `802` = "otros",
  `8995` = "otros", `8996` = "otros", `9977` = "otros"
)

#' Llegeix l'enquesta del CIS amb les variables necessàries
#'
#' Destinació: "abst" si diu que no votarà (INTENCIONGR = 9997); si no, el
#' partit de VOTOSIMG (intenció o, per als indecisos, simpatia). Els qui no
#' tenen ni intenció ni simpatia queden fora. `p_vot` és la probabilitat
#' declarada d'anar a votar (PROBVOTO / 10; 0,5 si no la diuen), que pondera
#' el vot a partits.
read_cis_transferencies <- function(path) {
  d <- haven::read_sav(path, col_select = c(
    "CCAA", "PROV", "RECUERDO", "INTENCIONGR", "VOTOSIMG", "PROBVOTO",
    "PESO", "PESOCCAA", "PESOPROV"
  ))
  intencio <- as.integer(d$INTENCIONGR)
  probvot <- as.numeric(d$PROBVOTO)
  tibble::tibble(
    ccaa = as.integer(d$CCAA),
    codi_prov = sprintf("%02d", as.integer(d$PROV)),
    origen = unname(CIS_RECORD[as.character(as.integer(d$RECUERDO))]),
    desti = dplyr::if_else(intencio == 9997, "abst",
                           unname(CIS_VOT[as.character(as.integer(d$VOTOSIMG))])),
    indecis = intencio %in% c(9998, 9999),
    p_vot = dplyr::if_else(probvot <= 10, probvot / 10, 0.5),
    pes = as.numeric(d$PESO), pes_ccaa = as.numeric(d$PESOCCAA),
    pes_prov = as.numeric(d$PESOPROV)
  ) |>
    dplyr::filter(!is.na(origen), !is.na(desti))
}

#' CIS amb dues meitats aleatòries dels entrevistats (A: a priori; B: control)
#'
#' La llavor fixa fa que l'script d'estimació i l'informe facin servir les
#' mateixes meitats.
cis_amb_meitats <- function(path, seed = 2026) {
  cis <- read_cis_transferencies(path)
  set.seed(seed)
  cis$meitat <- sample(c("A", "B"), nrow(cis), replace = TRUE)
  cis
}

#' Ajust iteratiu proporcional d'una taula a uns marginals de files i columnes
ipf <- function(t, files, cols, iter = 200, tol = 1e-8) {
  for (i in seq_len(iter)) {
    rf <- rowSums(t)
    t <- t * ifelse(rf > 0, files / rf, 0)
    cf <- colSums(t)
    t <- sweep(t, 2, ifelse(cf > 0, cols / cf, 0), `*`)
    if (max(abs(rowSums(t) - files)) < tol * sum(files)) break
  }
  t
}

#' Taula del CIS calibrada als resultats electorals
#'
#' 1. Les categories que no són a `cats1` / `cats2` van a "otros".
#' 2. Postestratificació pel record de vot: el pes de cada categoria d'origen
#'    (incloses l'abstenció i els nous votants) passa a ser el resultat de 2023
#'    del territori (`obj_origen`, proporcions sobre el cens més els nous).
#' 3. Entre els qui voten un partit el 2026 (ponderats per `p_vot`), ajust
#'    iteratiu proporcional perquè el vot de 2026 sumi el resultat del
#'    territori (`obj_desti`, proporcions sobre els votants) mantenint la
#'    composició per origen del pas 2.
#'
#' @return Llista: `taula` (origen x partits de 2026, en pes) i `n` (entrevistats
#'   per fila que voten un partit).
taula_cis_calibrada <- function(cis, cats1, cats2, pes, obj_origen = NULL, obj_desti = NULL) {
  partits2 <- setdiff(cats2, "abst")
  o <- factor(ifelse(cis$origen %in% cats1, cis$origen, "otros"), cats1)
  d <- ifelse(cis$desti %in% cats2, cis$desti, "otros")
  w <- cis[[pes]]
  if (!is.null(obj_origen)) {
    mostra <- tapply(w, o, sum)
    mostra[is.na(mostra)] <- 0
    f <- ifelse(mostra > 0, obj_origen[cats1] / (mostra / sum(mostra)), 0)
    w <- w * f[as.character(o)]
  }
  vota <- d != "abst"
  wv <- w[vota] * cis$p_vot[vota]
  t <- tapply(wv, list(o[vota], factor(d[vota], partits2)), sum)
  t[is.na(t)] <- 0
  if (!is.null(obj_desti)) {
    # Els partits sense codi a l'enquesta (p. ex. Alhora) hi són dins de "otros"
    sense <- setdiff(partits2, c(CIS_VOT, "otros"))
    obj <- obj_desti[partits2]
    if (length(sense) > 0 && "otros" %in% partits2) {
      obj["otros"] <- obj["otros"] + sum(obj[sense])
      obj[sense] <- 0
    }
    t <- ipf(t, rowSums(t), sum(t) * obj / sum(obj))
  }
  list(taula = t, n = as.vector(table(o[vota])))
}

#' Matriu a priori per a un clúster a partir del CIS
#'
#' Les enquestes preelectorals subestimen molt l'abstenció, de manera que
#' l'enquesta (calibrada amb taula_cis_calibrada()) només aporta com es
#' reparteix entre partits el vot de 2026 de cada grup d'origen. L'abstenció
#' i les sortides del cens de cada fila surten de les dades electorals (la
#' matriu de tslphom sense a priori, `prop_dades`):
#'   p0[j, partit] = P_CIS(partit | j, vota) · (1 − abst_j − sortides_j)
#'   p0[j, abst]   = abst_j
#' Cada fila es fa amb la taula de la província si hi ha `min_n` entrevistats
#' o més que voten un partit; si no, amb la de la comunitat i, si tampoc, NA.
#' Si alguna família d'origen no té codi propi al record de vot del CIS (CUP,
#' Geroa Bai...), els seus votants són a "otro partido" de l'enquesta i la
#' fila "otros" de l'a priori no seria comparable: queda sense CIS.
#' Les files sense informació del CIS prenen com a a priori la mateixa
#' estimació de tslphom sense a priori: si quedessin lliures, el programa
#' lineal hi descarregaria els vots que l'a priori mou a les altres files.
#'
#' Si algun partit de 2026 no té codi a la intenció de vot del CIS (Alhora),
#' les seves cel·les i les de "otros" queden sense a priori (NA).
#' Excepció: les dades electorals no identifiquen l'abstenció dels nous
#' votants (lphom i tslphom la deixen gairebé a zero, perquè l'abstenció de
#' 2026 ja l'"expliquen" els abstencionistes de 2023). A la fila "nous", l'a
#' priori suposa que s'abstenen com el conjunt de l'electorat (`abst_nous`).
#'
#' @param t_prov,t_ccaa Sortides de taula_cis_calibrada() de la província i de
#'   la comunitat.
#' @param abst_nous Proporció d'abstenció per a la fila dels nous votants
#'   (NULL: la de les dades).
#' @return Matriu J1 x K2 (sense entrades ni sortides netes).
prior_cis <- function(t_prov, t_ccaa, cats1, cats2, prop_dades, min_n = 30, abst_nous = NULL) {
  partits2 <- setdiff(cats2, "abst")
  sense_codi <- setdiff(cats1, c(CIS_RECORD, "otros"))
  # Partits de 2026 sense codi a l'enquesta: hi són dins de "otros", de manera
  # que ni la seva columna ni la de "otros" tenen a priori
  sense_codi_desti <- setdiff(partits2, c(CIS_VOT, "otros"))
  cols_na <- if (length(sense_codi_desti) > 0) c("otros", sense_codi_desti) else character(0)
  sortides_de <- function(j) {
    if ("NET_EXITS" %in% colnames(prop_dades)) prop_dades[j, "NET_EXITS"] else 0
  }
  # Abstenció de cada fila: la de les dades; per als nous votants, el supòsit
  abst_de <- function(j) if (j == "nous" && !is.null(abst_nous)) abst_nous else prop_dades[j, "abst"]
  p0 <- matrix(NA_real_, length(cats1), length(cats2), dimnames = list(cats1, cats2))
  font <- rep(NA_character_, length(cats1))
  for (j in seq_along(cats1)) {
    cj <- cats1[j]
    if (!cj %in% rownames(prop_dades)) next
    if (cj == "otros" && length(sense_codi) > 0) {
      fila <- NULL
    } else if (t_prov$n[j] >= min_n) {
      font[j] <- "província"
      fila <- t_prov$taula[j, ]
    } else if (t_ccaa$n[j] >= min_n) {
      font[j] <- "comunitat"
      fila <- t_ccaa$taula[j, ]
    } else {
      fila <- NULL
    }
    if (is.null(fila) || sum(fila) == 0) {
      # Sense CIS: l'estimació de les dades (si no, el programa lineal hi
      # descarregaria els vots que l'a priori mou a les altres files)
      cols <- intersect(cats2, colnames(prop_dades))
      p0[j, cols] <- prop_dades[cj, cols]
      font[j] <- "dades"
      if (cj == "nous" && !is.null(abst_nous)) {
        resta <- sum(p0[j, partits2])
        if (resta > 0) p0[j, partits2] <- p0[j, partits2] / resta * max(1 - abst_nous - sortides_de(cj), 0)
        p0[j, "abst"] <- abst_nous
      }
      next
    }
    abst <- abst_de(cj)
    p0[j, partits2] <- fila / sum(fila) * max(1 - abst - sortides_de(cj), 0)
    p0[j, "abst"] <- abst
    p0[j, cols_na] <- NA
  }
  # Les solucions dels programes lineals poden tenir valors com -1e-17
  p0[!is.na(p0) & p0 < 0] <- 0
  attr(p0, "font") <- stats::setNames(font, cats1)
  p0
}

#' Distribució entre partits del vot de 2026 per grup d'origen, d'una taula
#' calibrada (files amb menys de `min_n` entrevistats: NA)
distribucio_taula <- function(tc, min_n = 30) {
  p <- tc$taula / rowSums(tc$taula)
  p[tc$n < min_n | rowSums(tc$taula) == 0, ] <- NA
  list(prop = p, n = tc$n)
}

#' Distància entre la distribució entre partits de l'estimació i la del CIS
#'
#' Mitjana, ponderada pels vots de cada fila, de la meitat de la suma de
#' diferències absolutes (en punts) entre les proporcions condicionades a
#' votar un partit el 2026.
distancia_cis <- function(vots, dist_cis) {
  cats1 <- rownames(dist_cis$prop)
  partits2 <- colnames(dist_cis$prop)
  v <- vots[intersect(cats1, rownames(vots)), intersect(partits2, colnames(vots)), drop = FALSE]
  est <- v / rowSums(v)
  ref <- dist_cis$prop[rownames(est), colnames(est), drop = FALSE]
  pes <- rowSums(v)
  ok <- stats::complete.cases(ref) & is.finite(rowSums(est))
  dif <- rowSums(abs(est[ok, , drop = FALSE] - ref[ok, , drop = FALSE])) / 2
  100 * sum(dif * pes[ok]) / sum(pes[ok])
}

#' Resultats electorals d'un territori en proporcions (objectius de calibratge)
#'
#' @param x,y Matrius de vots (seccions) de les dues eleccions; `x` amb la
#'   columna de nous votants.
#' @return Llista: origen (proporcions sobre el cens més els nous) i destí
#'   (proporcions sobre els votants, sense abstenció).
objectius_calibratge <- function(x, y) {
  o <- colSums(x)
  d <- colSums(y[, setdiff(colnames(y), "abst"), drop = FALSE])
  list(origen = o / sum(o), desti = d / sum(d))
}

# Agregació -----------------------------------------------------------------------

#' Suma matrius de vots amb categories diferents (les absents compten 0)
#'
#' @param matrius Llista de matrius de vots (files: origen; columnes: destí).
#' @param recodifica Funció que rep noms de categoria i en retorna de nous
#'   (p. ex. per agrupar les famílies territorials a Espanya).
suma_matrius <- function(matrius, recodifica = identity) {
  matrius <- lapply(Filter(Negate(is.null), matrius), \(m) {
    rownames(m) <- recodifica(rownames(m))
    colnames(m) <- recodifica(colnames(m))
    m <- rowsum(m, rownames(m))
    t(rowsum(t(m), colnames(m)))
  })
  files <- intersect(ORDRE_CATEGORIES, unique(unlist(lapply(matrius, rownames))))
  cols <- intersect(ORDRE_CATEGORIES, unique(unlist(lapply(matrius, colnames))))
  out <- matrix(0, length(files), length(cols), dimnames = list(files, cols))
  for (m in matrius) out[rownames(m), colnames(m)] <- out[rownames(m), colnames(m)] + m
  out
}

#' Agrupa les famílies territorials en "nacionalistes" (taules d'Espanya)
agrupa_territorials <- function(x) ifelse(x %in% FAMS_TERRITORIALS, "nacionalistes", x)

#' Percentatges per files (destinació del vot de cada opció d'origen)
percentatges_fila <- function(m) 100 * m / rowSums(m)

#' Percentatges per columnes (origen del vot de cada opció de destinació)
percentatges_columna <- function(m) 100 * sweep(m, 2, colSums(m), "/")

#' Error estàndard (punts) de cada cel·la a partir d'estimacions en meitats
#'
#' Per a cada repetició r hi ha dues matrius estimades amb meitats disjuntes
#' de les seccions. La variància de l'estimació amb totes les seccions
#' s'aproxima per la meitat de la variància de l'estimació en una meitat:
#' Var ≈ mitjana_r (P_r1 − P_r2)^2 / 4.
#'
#' @param meitats Llista de repeticions; cada una, llista de dues matrius de
#'   vots ja agregades al territori.
#' @param ref Matriu de vots de l'estimació completa (dóna files i columnes).
#' @param per "fila" (% per files) o "columna" (% per columnes).
error_estandard <- function(meitats, ref, per = c("fila", "columna")) {
  per <- match.arg(per)
  pct <- if (per == "fila") percentatges_fila else percentatges_columna
  quad <- lapply(meitats, \(par) {
    p <- lapply(par, \(m) {
      m <- m[intersect(rownames(ref), rownames(m)), intersect(colnames(ref), colnames(m)), drop = FALSE]
      out <- matrix(0, nrow(ref), ncol(ref), dimnames = dimnames(ref))
      out[rownames(m), colnames(m)] <- m
      pct(out)
    })
    (p[[1]] - p[[2]])^2
  })
  sqrt(Reduce(`+`, quad) / length(quad) / 4)
}

# Per als informes de resultats ------------------------------------------------------

#' Matriu de vots d'una comparació, sumada a les províncies indicades
#'
#' @param res Llista de resultats (data/processed/transferencies.rds).
#' @param comparacio "g23_g26" o "aut_g26".
#' @param provs Codis de província (NULL: totes).
#' @param recodifica Funció per agrupar categories (p. ex. agrupa_territorials).
matriu_transferencies <- function(res, comparacio, provs, metode, recodifica = identity) {
  rs <- Filter(\(r) r$comparacio == comparacio && (is.null(provs) || r$codi_prov %in% provs), res)
  suma_matrius(lapply(rs, \(r) r$vots[[metode]]), recodifica)
}

#' Error estàndard (punts) de cada cel·la, en % per files o per columnes
error_transferencies <- function(res, comparacio, provs, metode, recodifica = identity,
                                 per = "fila") {
  rs <- Filter(\(r) r$comparacio == comparacio && (is.null(provs) || r$codi_prov %in% provs), res)
  meitats <- lapply(seq_along(rs[[1]]$meitats), \(r) lapply(1:2, \(h) {
    suma_matrius(lapply(rs, \(x) x$meitats[[r]][[h]][[metode]]), recodifica)
  }))
  error_estandard(meitats, suma_matrius(lapply(rs, \(r) r$vots[[metode]]), recodifica), per)
}

#' Mapa de calor d'una matriu de transferències
#'
#' @param m Matriu de vots (files: origen; columnes: destinació).
#' @param se Errors estàndard (punts) en la mateixa orientació que `per`.
#' @param noms Funció que tradueix les categories en etiquetes.
#' @param per "fila" (on va el vot de cada opció) o "columna" (d'on ve).
#' @param z Valor crític: les cel·les amb % < z · se porten un asterisc.
fig_transferencies <- function(m, se, noms, per = "fila", titol_files = NULL,
                               titol_cols = NULL, z = 1.96) {
  if (per == "columna") {
    m <- m[, setdiff(colnames(m), "NET_EXITS"), drop = FALSE]
    se <- se[, colnames(m), drop = FALSE]
    p <- percentatges_columna(m)
  } else {
    p <- percentatges_fila(m)
  }
  milers <- function(x) paste0(" (", format(round(x / 1000), big.mark = ".", decimal.mark = ","), "k)")
  etq_files <- noms(rev(rownames(p)))
  if (per == "fila") etq_files <- paste0(etq_files, milers(rowSums(m)[rev(rownames(p))]))
  etq_cols <- noms(colnames(p))
  if (per == "columna") etq_cols <- paste0(etq_cols, milers(colSums(m)))
  d <- as.data.frame(as.table(p), stringsAsFactors = FALSE) |>
    stats::setNames(c("origen", "desti", "pct")) |>
    dplyr::mutate(
      soroll = pct < z * se[cbind(origen, desti)],
      etiqueta = ifelse(pct >= 0.5, paste0(format(round(pct), trim = TRUE), ifelse(soroll, "*", "")), ""),
      origen = factor(origen, levels = rev(rownames(p)), labels = etq_files),
      desti = factor(desti, levels = colnames(p), labels = etq_cols)
    )
  ggplot2::ggplot(d, ggplot2::aes(desti, origen, fill = pct)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = etiqueta, colour = pct > 55), size = 2.8, show.legend = FALSE) +
    ggplot2::scale_fill_gradient(low = "#f3f6fb", high = PAL$div_pos, limits = c(0, 100)) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = PAL$text)) +
    ggplot2::scale_x_discrete(position = "top", labels = \(x) stringr::str_wrap(x, 11)) +
    ggplot2::labs(x = titol_cols, y = titol_files) +
    theme_informe(base_size = 10) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "none")
}
