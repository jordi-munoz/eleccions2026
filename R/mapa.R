# Mapes interactius per secció censal --------------------------------------------
#
# Les dades (geometria i valors) s'escriuen una sola vegada a la pàgina
# (window.MAPA_SECCIONS, amb script_mapa_seccions()) i els mapes (mapa_seccions())
# les comparteixen. El dibuix, els selectors i la llegenda són a
# reports/_mapa_seccions.js.

#' Límit "rodó" per a una escala: enter fins a 5 i múltiple de 5 a partir d'aquí
limit_rodo <- function(x) {
  if (!is.finite(x) || x <= 0) return(1)
  if (x <= 5) ceiling(x) else 5 * ceiling(x / 5)
}

#' Valors per secció de cada elecció, en l'ordre de les seccions del mapa
#'
#' @param ordre Codis de secció en l'ordre del mapa.
#' @param df Taula de seccions amb, per a cada any `yy`, cens_<yy>,
#'   votants_<yy>, part_final_<yy> i pct_fam_<familia>_<yy>, i cens_<ref>.
#' @param anys Sufixos dels anys (p. ex. c("23", "24", "26")).
#' @param fams Famílies a incloure. Una família sense cap vot un any no es
#'   presentava: no s'hi inclou.
#' @param ref Any de la geometria del mapa. Els altres anys només es mostren a
#'   les seccions el cens de les quals no canvia més de `max_canvi_cens` respecte
#'   del de `ref` (les altres probablement s'han redibuixat).
#' @param min_cens Mínim d'electors per calcular canvis entre anys.
#' @return Llista amb `valors` ({any: {familia: vector}}) i `comparable`
#'   ({any: vector 0/1}).
valors_mapa <- function(ordre, df, anys, fams, ref = utils::tail(anys, 1),
                        max_canvi_cens = 0.15, min_cens = 100) {
  d <- df[match(ordre, df$codi_seccio), ]
  cens_ref <- d[[paste0("cens_", ref)]]
  valors <- list()
  comparable <- list()
  for (yy in anys) {
    cens <- d[[paste0("cens_", yy)]]
    mostra <- !is.na(cens) & !is.na(cens_ref) &
      (yy == ref | abs(cens / cens_ref - 1) <= max_canvi_cens)
    v <- list(part = ifelse(mostra, d[[paste0("part_final_", yy)]], NA))
    for (f in fams) {
      col <- paste0("pct_fam_", f, "_", yy)
      if (col %in% names(d) && sum(d[[col]], na.rm = TRUE) > 0) {
        v[[f]] <- ifelse(mostra, d[[col]], NA)
      }
    }
    valors[[yy]] <- v
    comparable[[yy]] <- as.integer(
      mostra & cens >= min_cens & d[[paste0("votants_", yy)]] > 0
    )
  }
  list(valors = valors, comparable = comparable)
}

#' Límits de les escales de color
#'
#' Resultats: de 0 (participació: percentil 5) al percentil 95, comú a totes
#' les eleccions. Canvis: percentil 95 del canvi absolut de cada comparació.
#'
#' @param vm Sortida de valors_mapa().
#' @param comparacions Llista de c(de, a).
limits_mapa <- function(vm, comparacions) {
  fams <- unique(unlist(lapply(vm$valors, names)))
  q <- function(x, p) stats::quantile(x, p, na.rm = TRUE, names = FALSE)
  lim_res <- purrr::map(stats::setNames(fams, fams), \(f) {
    x <- unlist(lapply(vm$valors, `[[`, f))
    lo <- if (f == "part") 5 * floor(q(x, 0.05) / 5) else 0
    c(lo, limit_rodo(q(x, 0.95)))
  })
  lim_dif <- purrr::map(comparacions, \(c) {
    purrr::map(stats::setNames(fams, fams), \(f) {
      v0 <- vm$valors[[c[1]]][[f]]
      v1 <- vm$valors[[c[2]]][[f]]
      if (is.null(v0) && is.null(v1)) return(NULL)
      # Absent un dels dos anys: el canvi és tot el resultat de l'altre
      if (is.null(v0)) v0 <- 0
      if (is.null(v1)) v1 <- 0
      ok <- vm$comparable[[c[1]]] == 1 & vm$comparable[[c[2]]] == 1
      limit_rodo(q(abs(v1 - v0)[ok], 0.95))
    }) |> purrr::compact()
  })
  names(lim_dif) <- vapply(comparacions, paste, "", collapse = "_")
  list(lim_res = lim_res, lim_dif = lim_dif)
}

#' Etiqueta <script> amb les dades dels mapes i el codi JavaScript
#'
#' @param geo sf amb una fila per secció, en l'ordre de `dades$valors`, i
#'   columnes `municipi` i `seccio_etq` (text del tooltip).
#' @param dades Llista amb valors, comparable, eleccions, comparacions, fams,
#'   lim_res i lim_dif (vegeu reports/_mapa_seccions.js).
#' @param js Fitxer JavaScript dels mapes.
script_mapa_seccions <- function(geo, dades, js) {
  props <- geo |>
    dplyr::transmute(i = seq_len(dplyr::n()) - 1L, m = municipi, s = seccio_etq)
  geojson <- geojsonsf::sf_geojson(props, atomise = FALSE, digits = 5)
  json <- jsonlite::toJSON(dades, auto_unbox = TRUE, digits = 1, na = "null")
  json <- sub("^\\{", paste0("{\"geo\":", geojson, ","), json)
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(CSS_MAPA)),
    htmltools::tags$script(htmltools::HTML(paste0("window.MAPA_SECCIONS = ", json, ";"))),
    htmltools::includeScript(js)
  )
}

# Estil dels selectors, la llegenda i els tooltips dels mapes
CSS_MAPA <- "
.mapa-ctl, .mapa-lleg { background: rgba(255,255,255,.94); padding: 8px 10px; border-radius: 4px;
  box-shadow: 0 1px 4px rgba(0,0,0,.25); font-size: 13px; line-height: 1.3; }
.mapa-sel { display: block; margin: 0 0 6px; font-weight: 600; }
.mapa-sel:last-child { margin-bottom: 0; }
.mapa-sel select { display: block; margin-top: 2px; font-weight: 400; max-width: 340px; }
.mapa-lleg { min-width: 180px; max-width: 220px; }
.mapa-lleg-t { font-weight: 600; margin-bottom: 4px; }
.mapa-grad { height: 10px; border-radius: 2px; }
.mapa-esc { display: flex; justify-content: space-between; color: #666; font-size: 12px; }
.mapa-nota { color: #666; font-size: 12px; margin-top: 4px; }
.mapa-gris { display: inline-block; width: 10px; height: 10px; background: #d4d4d4;
  margin-right: 4px; vertical-align: -1px; }
.mapa-sec { color: #666; }
"

#' Mapa de seccions (widget leaflet)
#'
#' @param mode "resultats" o "canvis".
#' @param bbox Límits del mapa (sf::st_bbox).
#' @param atribucio Text de les fonts (s'afegeix a la de les tessel·les).
mapa_seccions <- function(mode = c("resultats", "canvis"), bbox, atribucio,
                          height = 620) {
  mode <- match.arg(mode)
  # Les tessel·les de fons les afegeix el JavaScript
  leaflet::leaflet(
    width = "100%", height = height,
    options = leaflet::leafletOptions(preferCanvas = TRUE, minZoom = 7, maxZoom = 16)
  ) |>
    leaflet::fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]) |>
    htmlwidgets::onRender(sprintf(
      "function(el, x) { this.attributionControl.addAttribution(%s); mapaSeccions(this, '%s'); }",
      jsonlite::toJSON(atribucio, auto_unbox = TRUE), mode
    ))
}
