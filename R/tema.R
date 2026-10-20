# =============================================================================
# tema.R
# Ét fælles ggplot2-tema og faste farver for de tre dimensioner.
#
# Farve betyder dimension: kun køn, alder og herkomst har farve, og hver
# dimension har den samme farve overalt (siderne, appen og forsiden).
# Paletten er afprøvet for farveblindhed (alle par, protanopi og deuteranopi)
# og for kontrast mod hvid baggrund.
#
# Kræver: konstanter.R, format.R
# =============================================================================

# Farver for dimensionerne (samme rækkefølge som DIMENSIONER).
FARVER <- c(
  kvinder = "#0d9298",      # køn: petroleum
  seniorer = "#a76c12",     # alder: okker
  indvandrere = "#6e3d71"   # herkomst: blomme
)

# Blæk og flader (tekst bærer aldrig dimensionsfarven).
BLAEK <- "#1e2a32"        # primær tekst
BLAEK_2 <- "#47545d"      # sekundær tekst
DAEMPET <- "#5d6a73"      # akser og noter
LINJE <- "#dfe4e6"        # hårlinjer og gitter
FLADE <- "#f4f6f6"        # rolige baggrundsflader
PAPIR <- "#ffffff"

#' Bland en farve med hvid. `andel` = 1 giver farven, 0 giver hvid.
lysere <- function(farve, andel) {
  rgb_farve <- grDevices::col2rgb(farve) / 255
  blandet <- rgb_farve * andel + (1 - andel)
  grDevices::rgb(blandet[1, ], blandet[2, ], blandet[3, ])
}

# Toner til fordelingsbjælkerne: lys for 10.-90. percentil, mellem for
# 25.-75. percentil.
FARVER_LYS <- vapply(FARVER, lysere, character(1), andel = 0.22)
FARVER_MELLEM <- vapply(FARVER, lysere, character(1), andel = 0.5)

# Skrift ----------------------------------------------------------------------------

SKRIFT_SANS <- "Schibsted Grotesk"

#' Skriften til figurer. Siderne registrerer Schibsted Grotesk (se
#' registrer_skrifter() i side.R) og sætter optionen; appen i browseren bruger
#' systemets sans-serif.
skrift_sans <- function() getOption("barometer.skrift", "sans")

# Tema --------------------------------------------------------------------------------

#' Det fælles ggplot2-tema.
tema_barometer <- function(base_size = 12, base_family = skrift_sans()) {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = BLAEK),
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.1), hjust = 0,
        margin = ggplot2::margin(b = 4)
      ),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(
        colour = BLAEK_2, size = ggplot2::rel(0.92), hjust = 0, lineheight = 1.2,
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        colour = DAEMPET, size = ggplot2::rel(0.8), hjust = 0, lineheight = 1.2,
        margin = ggplot2::margin(t = 10)
      ),
      plot.caption.position = "plot",
      axis.text = ggplot2::element_text(colour = DAEMPET, size = ggplot2::rel(0.88)),
      axis.title = ggplot2::element_text(colour = BLAEK_2, size = ggplot2::rel(0.88)),
      axis.ticks = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = LINJE, linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        face = "bold", hjust = 0, colour = BLAEK, size = ggplot2::rel(0.95),
        margin = ggplot2::margin(t = 6, b = 4)
      ),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = BLAEK_2, size = ggplot2::rel(0.88)),
      legend.key.size = ggplot2::unit(10, "pt"),
      plot.background = ggplot2::element_rect(fill = PAPIR, colour = NA),
      panel.background = ggplot2::element_rect(fill = PAPIR, colour = NA),
      plot.margin = ggplot2::margin(8, 14, 8, 8)
    )
}

#' Faste farveskalaer for dimensionerne.
scale_colour_dimension <- function(...) {
  ggplot2::scale_colour_manual(
    values = FARVER,
    labels = rlang::set_names(DIMENSIONER$navn, DIMENSIONER$dimension),
    ...
  )
}

scale_fill_dimension <- function(...) {
  ggplot2::scale_fill_manual(
    values = FARVER,
    labels = rlang::set_names(DIMENSIONER$navn, DIMENSIONER$dimension),
    ...
  )
}

#' Dimensioner som faktor i fast rækkefølge med pæne navne.
dimension_faktor <- function(dimension, navn = c("navn", "andel_navn")) {
  navn <- rlang::arg_match(navn)
  factor(dimension, levels = DIMENSIONER$dimension, labels = DIMENSIONER[[navn]])
}
