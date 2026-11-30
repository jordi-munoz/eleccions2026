# Funcions d'anàlisi ----------------------------------------------------------

#' Etiquetes llegibles de les variables de perfil
ETIQUETES_PERFIL <- c(
  pct_psoe_23 = "PSOE",
  pct_pp_23 = "PP",
  pct_vox_23 = "Vox",
  pct_esquerres_sense_psoe_23 = "Esquerres, sense el PSOE",
  part_final_23 = "Participació final 2023",
  pct_votants_post18h_23 = "Votants 2023 després de les 18h o per correu",
  # Sociodemografia (INE ADRH)
  renda_neta_persona = "Renda neta per persona",
  pct_65mes = "% població de 65 anys o més",
  pct_estrangera = "% població estrangera",
  pct_llars_unipersonals = "% llars unipersonals"
)

VARS_IDEOL <- c(
  "pct_psoe_23", "pct_pp_23", "pct_vox_23",
  "pct_esquerres_sense_psoe_23"
)
#' Trams de població municipal (habitants)
TRAMS_MIDA <- c(0, 1e3, 5e3, 2e4, 5e4, 1e5, 5e5, Inf)
ETIQUETES_MIDA <- c(
  "< 1.000", "1.000-5.000", "5.000-20.000", "20.000-50.000",
  "50.000-100.000", "100.000-500.000", "500.000 o més"
)

#' Classifica municipis per trams de població
#'
#' @param poblacio Població del municipi.
#' @return Factor ordenat amb els trams de `ETIQUETES_MIDA`.
mida_municipi <- function(poblacio) {
  cut(as.numeric(poblacio),
    breaks = TRAMS_MIDA, labels = ETIQUETES_MIDA,
    right = FALSE, ordered_result = TRUE
  )
}

#' Canvi mitjà per categoria d'una variable de grup (p. ex. mida del municipi)
#'
#' @param df Taula d'anàlisi.
#' @param grup Nom de la columna categòrica.
#' @param y Variable de resultat.
#' @return Una fila per categoria: mitjana ponderada pel cens, error estàndard,
#'   nombre de seccions i de municipis.
resum_per_grup <- function(df, grup, y = "dif_18h_rel") {
  df |>
    dplyr::filter(!is.na(.data[[grup]]), !is.na(.data[[y]])) |>
    dplyr::group_by(categoria = .data[[grup]]) |>
    dplyr::reframe(
      wmean_se(.data[[y]], cens_23),
      n_municipis = dplyr::n_distinct(codi_prov, codi_mun)
    ) |>
    dplyr::arrange(categoria)
}

VARS_SOCIODEM <- c(
  "renda_neta_persona", "pct_65mes", "pct_estrangera",
  "pct_llars_unipersonals"
)

#' Canvi de participació ajustat
#'
#' Residu d'una regressió (ponderada pel cens) del canvi a les 18h sobre
#' factors no ideològics que condicionen la comparació, amb efectes fixos de
#' província. Per construcció, té mitjana ~0 dins de cada província.
#'   - pct_votants_post18h_23: pes del vot per correu i del vot tardà el 2023
#'     (eleccions al juliol, rècord de vot per correu, absent de l'avanç).
#'   - part_final_23: participació final 2023 (regressió a la mitjana / sostre).
#'   - log(cens_23): mida de la secció.
ajusta_canvi <- function(df) {
  model <- fixest::feols(
    dif_18h ~ pct_votants_post18h_23 + part_final_23 + log(cens_23) | codi_prov,
    data = df, weights = ~cens_23
  )
  df$dif_18h_adj <- stats::resid(model, na.rm = FALSE)
  attr(df, "model_ajust") <- model
  df
}

#' Mitjana ponderada i error estàndard aproximat
wmean_se <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]
  w <- w[ok]
  m <- stats::weighted.mean(x, w)
  # Mida mostral efectiva de Kish
  n_eff <- sum(w)^2 / sum(w^2)
  s <- sqrt(sum(w * (x - m)^2) / sum(w))
  tibble::tibble(mitjana = m, se = s / sqrt(n_eff), n = length(x))
}

#' Canvi mitjà per quintil intraprovincial de cada variable de perfil
#'
#' @param df Taula d'anàlisi (amb columnes q_<var>).
#' @param vars Variables de perfil.
#' @param y Variable de resultat.
#' @param by Agrupació addicional (p. ex. "provincia") o NULL.
resum_quintils <- function(df, vars, y = "dif_18h_rel", by = NULL) {
  purrr::map(vars, \(v) {
    df |>
      dplyr::filter(!is.na(.data[[paste0("q_", v)]])) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(by, paste0("q_", v))))) |>
      dplyr::reframe(
        wmean_se(.data[[y]], cens_23),
        valor_mitja = stats::weighted.mean(.data[[v]], cens_23)
      ) |>
      dplyr::rename(quintil = dplyr::all_of(paste0("q_", v))) |>
      dplyr::mutate(variable = v, .before = 1)
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(perfil = factor(ETIQUETES_PERFIL[variable],
      levels = unname(ETIQUETES_PERFIL)
    ))
}

#' Correlació de Pearson ponderada (NA si alguna variable no varia)
cor_w <- function(x, y, w) {
  ok <- !is.na(x) & !is.na(y) & !is.na(w)
  if (sum(ok) < 3 || stats::sd(x[ok]) == 0 || stats::sd(y[ok]) == 0) {
    return(NA_real_)
  }
  cw <- stats::cov.wt(cbind(x[ok], y[ok]), wt = w[ok] / sum(w[ok]), cor = TRUE)
  cw$cor[1, 2]
}

#' Correlacions intraprovincials entre variables de perfil i canvi
#'
#' Correlació ponderada pel cens entre cada variable i `y`.
#' - Amb `per_provincia = FALSE`: una sola correlació conjunta, calculada
#'   sobre les desviacions respecte de la mitjana de cada província (és a dir,
#'   només amb la variació *dins* de les províncies).
#' - Amb `per_provincia = TRUE`: una correlació per província.
#' L'interval de confiança (95 %) usa la transformació de Fisher amb la mida
#' mostral efectiva de Kish, que té en compte la ponderació.
#'
#' @param pes Columna de ponderació (per defecte, el cens de 2023).
correlacions <- function(df, vars, y = "dif_18h_adj", per_provincia = FALSE,
                         pes = "cens_23") {
  ic <- function(r, n_eff) {
    se <- 1 / sqrt(pmax(n_eff - 3, 1))
    tibble::tibble(
      r = r, conf.low = tanh(atanh(r) - 1.96 * se),
      conf.high = tanh(atanh(r) + 1.96 * se), n_eff = n_eff
    )
  }
  kish <- function(w) sum(w)^2 / sum(w^2)

  purrr::map(vars, \(v) {
    d <- df |>
      dplyr::filter(!is.na(.data[[v]]), !is.na(.data[[y]])) |>
      dplyr::select(codi_prov, provincia, comunitat,
        w = dplyr::all_of(pes), x = dplyr::all_of(v), y = dplyr::all_of(y)
      )
    if (per_provincia) {
      d |>
        dplyr::group_by(codi_prov, provincia, comunitat) |>
        dplyr::filter(dplyr::n() >= 20) |>
        dplyr::reframe(ic(cor_w(x, y, w), kish(w))) |>
        dplyr::mutate(variable = v)
    } else {
      d |>
        dplyr::mutate(
          x = x - stats::weighted.mean(x, w),
          y = y - stats::weighted.mean(y, w),
          .by = codi_prov
        ) |>
        dplyr::reframe(ic(cor_w(x, y, w), kish(w))) |>
        dplyr::mutate(variable = v)
    }
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(perfil = factor(ETIQUETES_PERFIL[variable],
      levels = unname(ETIQUETES_PERFIL)
    ))
}
