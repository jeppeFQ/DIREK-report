# =============================================================================
# barometer_html.R
# Resultatet i barometeret som farvebånd (designet "B2c"): ét bånd pr.
# dimension med tre felter
#   1. dimensionens farve, navn og jeres andel
#   2. placeringen i AAR_TIL: vurdering, tekst og en bjælke med fordelingen
#   3. forandringen AAR_FRA–AAR_TIL: medianen i procentpoint og en lille bjælke
#
# Bjælkerne er almindelig HTML (ingen figur), så de tegnes med det samme i
# browseren og følger farverne i tema.yml via klasserne .dim-*.
# Bruges af app/app.R; stylingen ligger i app/www/app.css.
# =============================================================================

# Position (0-100 %) på en akse fra `fra` til `til`, holdt inden for aksen.
akse_pct <- function(x, fra, til) {
  pmin(pmax((x - fra) / (til - fra) * 100, 0), 100)
}

css_pct <- function(x) sprintf("%.2f%%", x)

#' Bjælke for placeringen: lys = 10.-90. percentil, mørk = 25.-75., streg =
#' median, prik = jeres andel og stiplede linjer for rapportens grænser.
#' Aksen går altid fra 0 til 100 %.
bjaelke_placering <- function(rk) {
  if (is.na(rk$p50)) return(NULL)
  pos <- \(x) akse_pct(x, 0, 100)
  felt <- function(klasse, fra, til) {
    if (is.na(fra) || is.na(til)) return(NULL)
    htmltools::tags$span(
      class = klasse,
      style = paste0("left:", css_pct(pos(fra)), ";width:", css_pct(pos(til) - pos(fra)))
    )
  }
  graenser <- c(rk$graense_lav, rk$graense_hoej)
  graenser <- graenser[!is.na(graenser)]
  htmltools::tags$div(
    class = "bjaelke",
    `aria-hidden` = "true",
    felt("bjaelke-yder", rk$p10, rk$p90),
    felt("bjaelke-midt", rk$p25, rk$p75),
    purrr::map(graenser, \(g) htmltools::tags$span(class = "bjaelke-graense", style = paste0("left:", css_pct(pos(g))))),
    htmltools::tags$span(class = "bjaelke-median", style = paste0("left:", css_pct(pos(rk$p50)))),
    if (!is.na(rk$andel)) {
      htmltools::tags$span(class = "bjaelke-jer", style = paste0("left:", css_pct(pos(rk$andel))))
    }
  )
}

#' Fælles, symmetrisk akse for forandringsbjælkerne (i procentpoint), så de tre
#' dimensioner kan sammenlignes. Mindst +/- 10, ellers rundet op til 5.
forandring_skala <- function(fp) {
  m <- suppressWarnings(max(abs(c(fp$p10, fp$p90)), na.rm = TRUE))
  if (!is.finite(m)) m <- 10
  max(10, ceiling(m / 5) * 5)
}

#' Bjælke for forandringen omkring nul.
bjaelke_forandring <- function(rk, skala) {
  if (is.na(rk$p50)) return(NULL)
  pos <- \(x) akse_pct(x, -skala, skala)
  felt <- function(klasse, fra, til) {
    if (is.na(fra) || is.na(til)) return(NULL)
    htmltools::tags$span(
      class = klasse,
      style = paste0("left:", css_pct(pos(fra)), ";width:", css_pct(pos(til) - pos(fra)))
    )
  }
  htmltools::tagList(
    htmltools::tags$div(
      class = "bjaelke bjaelke-lille",
      `aria-hidden` = "true",
      htmltools::tags$span(class = "bjaelke-nul"),
      felt("bjaelke-yder", rk$p10, rk$p90),
      felt("bjaelke-midt", rk$p25, rk$p75),
      htmltools::tags$span(class = "bjaelke-median", style = paste0("left:", css_pct(pos(rk$p50))))
    ),
    htmltools::tags$div(
      class = "akse", `aria-hidden` = "true",
      htmltools::tags$span(paste0("−", skala)),
      htmltools::tags$span("0"),
      htmltools::tags$span(paste0("+", skala, " pp"))
    )
  )
}

#' Overskrift over båndene: hvilken gruppe der sammenlignes med.
gruppe_tekst_html <- function(pl) {
  pl <- pl[!is.na(pl$p50), ]
  if (nrow(pl) == 0) return(NULL)
  tekster <- unique(pl$gruppe_tekst)
  tekst <- if (length(tekster) == 1) {
    paste0("Sammenlignet med ", tekster)
  } else {
    "Sammenligningsgruppen er udvidet for nogle af dimensionerne (se nedenfor)"
  }
  n <- unique(pl$n_arbejdssteder)
  if (length(n) == 1 && !is.na(n)) tekst <- sub("med arbejdssteder", paste("med ca.", antal_dk(n), "arbejdssteder"), tekst)
  paste0(tekst, ".")
}

#' Ét bånd pr. dimension med placering og forandring.
#'
#' Klasserne .placering, .placering-tal og .placering-tekst bruges også af
#' browsertesten (tests/browser/test_barometer.py).
barometer_baand <- function(pl, fp) {
  skala <- forandring_skala(fp)
  raekker <- purrr::map(seq_len(nrow(pl)), \(i) {
    rk <- pl[i, ]
    fk <- fp[fp$dimension == rk$dimension, ]
    fk <- if (nrow(fk) == 1) fk else NULL

    farve <- htmltools::tags$div(
      class = "baand-farve",
      htmltools::tags$div(class = "placering-dimension", rk$navn),
      htmltools::tags$div(class = "placering-tal", if (is.na(rk$andel)) "–" else pct_dk(rk$andel))
    )
    placering <- htmltools::tags$div(
      class = "baand-placering",
      htmltools::tags$div(
        class = "placering-tekst",
        htmltools::tags$strong(if (is.na(rk$andel) || is.na(rk$p50)) rk$andel_navn else rk$overskrift),
        htmltools::tags$span(
          if (is.na(rk$p50)) {
            "Ingen referencetal."
          } else if (is.na(rk$andel)) {
            paste0("Median i referencegruppen: ", pct_dk(rk$p50), ".")
          } else {
            paste0(stort_begyndelsesbogstav(rk$percentiltekst), ". Median ", pct_dk(rk$p50), ".")
          }
        )
      ),
      bjaelke_placering(rk)
    )
    forandring <- htmltools::tags$div(
      class = "baand-forandring",
      htmltools::tags$div(class = "baand-mobiltitel", paste0("Forandring ", AAR_FRA, "–", AAR_TIL)),
      if (is.null(fk) || is.na(fk$p50)) {
        htmltools::tags$p(class = "ingen-tal", "Ingen offentliggjorte tal for forandringen.")
      } else {
        htmltools::tagList(
          htmltools::tags$div(
            class = "forandring-tal",
            htmltools::tags$strong(tal_fortegn_dk(fk$p50, 1)),
            htmltools::tags$span(class = "enhed", "procentpoint"),
            htmltools::tags$span(
              class = "forandring-detalje",
              paste0("Median. Den midterste halvdel: ", tal_fortegn_dk(fk$p25, 1), " til ",
                     tal_fortegn_dk(fk$p75, 1), ".")
            )
          ),
          bjaelke_forandring(fk, skala)
        )
      }
    )
    htmltools::tags$div(
      class = paste("placering baand", paste0("dim-", rk$dimension)),
      farve, placering, forandring
    )
  })
  htmltools::tags$div(class = "baand-liste", raekker)
}
