# Estil gràfic i format de nombres per als informes ----------------------------

# Paleta (validada per a daltonisme; veure guia dataviz)
PAL <- list(
  serie1 = "#257de0", # blau: sèrie principal / 2026
  serie2 = "#f47230", # taronja: segona sèrie
  base = "#9c9c9c", # gris (referència, any 2023)
  div_neg = "#ec4647", # pol vermell (menys que la província)
  div_mid = "#efefef", # punt neutre
  div_pos = "#1b64be", # pol blau (més que la província)
  text = "#191919",
  text2 = "#666666",
  grid = "#e6e6e6"
)

theme_informe <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = PAL$text),
      axis.text = ggplot2::element_text(colour = PAL$text2),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(
        colour = PAL$grid, linewidth = 0.3
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = ggplot2::element_text(colour = PAL$text2, hjust = 0),
      legend.position = "top",
      legend.justification = "left",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0)
    )
}

#' Escala divergent per a diferències (pp) respecte de la província
scale_fill_dif <- function(limit = 2, name = "pp") {
  ggplot2::scale_fill_gradient2(
    low = PAL$div_neg, mid = PAL$div_mid, high = PAL$div_pos, midpoint = 0,
    limits = c(-limit, limit), oob = scales::squish, name = name
  )
}

FONT_MIR <- paste0(
  "Font: Ministeri de l'Interior (resultats per mesa 2023; ",
  "avanç de participació 2026)"
)
FONT_ELECCIONS <- paste0(FONT_MIR, ". Elaboració pròpia.")
FONT_SOCIODEM <- paste0(
  FONT_MIR, "; INE, Atles de Distribució de Renda de les Llars. ",
  "Elaboració pròpia."
)

#' Desa un gràfic ggplot com a PNG a outputs/figures/
#'
#' Afegeix títol, subtítol i font només a la versió desada (a l'informe,
#' aquesta informació ja la dona el peu de figura). Retorna el gràfic original
#' sense modificar, de manera que es pot continuar usant.
desa_png <- function(p, fitxer, titol = NULL, subtitol = NULL,
                     font = FONT_ELECCIONS, width = 9, height = 5.5,
                     dpi = 300, dir = here::here("outputs", "figures")) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  # Parteix el subtítol segons l'amplada de la imatge (~12 caràcters/polzada)
  if (!is.null(subtitol)) {
    subtitol <- stringr::str_wrap(subtitol, round(width * 12))
  }
  p_desat <- p +
    ggplot2::labs(
      title = titol, subtitle = subtitol,
      caption = stringr::str_wrap(font, 130)
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.25)
      ),
      plot.subtitle = ggplot2::element_text(colour = PAL$text2),
      plot.margin = ggplot2::margin(12, 12, 8, 12)
    )
  ggplot2::ggsave(file.path(dir, paste0(fitxer, ".png")), p_desat,
    width = width, height = height, dpi = dpi, bg = "white"
  )
  invisible(p)
}

# Format dels nombres: coma decimal i "12,3 %" (català i castellà); amb
# options(eleccions.decimal = "."), punt decimal i "12.3%" (anglès)
fmt_num <- function(x, d = 1) {
  x <- round(x, d) + 0 # + 0 evita el "-0,0"
  dec <- getOption("eleccions.decimal", ",")
  formatC(x, format = "f", digits = d, decimal.mark = dec, big.mark = if (dec == ",") "." else ",")
}
fmt_pct <- function(x, d = 1) {
  paste0(fmt_num(x, d), if (getOption("eleccions.decimal", ",") == ",") " %" else "%")
}
fmt_pp <- function(x, d = 1) {
  # El signe es decideix després d'arrodonir: així 0,004 surt "0,0" i no "+0,0"
  paste0(ifelse(round(x, d) > 0, "+", ""), fmt_num(x, d), " pp")
}
