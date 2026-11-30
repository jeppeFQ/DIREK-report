# =============================================================================
# rapport.R
# Rapportens figurer og tabeller på nettet.
#
#   rapportfigur("4.1", titel = "...")   interaktiv figur (ggiraph) fra rådata
#   rapporttabel("4.1", titel = "...")   tabel (gt) fra rapporten/tabeller
#
# Figurerne bygges fra tallene i rapporten/data (leveret fra analysen), og
# tabellerne fra CSV-filerne i rapporten/tabeller (udtrukket fra Word-filen).
# Farver og skrift kommer fra tema.R, som igen får farverne fra tema.yml.
#
# Kræver: konstanter.R, format.R, tema.R, figurer.R, side.R
# =============================================================================

RAPPORT_DATA <- file.path("rapporten", "data")
RAPPORT_TABELLER <- file.path("rapporten", "tabeller")

laes_rapportdata <- function(fil) {
  readr::read_csv(file.path(RAPPORT_DATA, fil), show_col_types = FALSE, progress = FALSE,
                  na = c("NA", ""))
}

nr_id <- function(nr, type) paste0(type, "-", tolower(gsub("\\.", "-", nr)))

# Fælles for de interaktive figurer --------------------------------------------------

tooltip_css <- function() {
  paste0(
    "background:", BLAEK, ";color:#fff;padding:7px 10px;border-radius:4px;",
    "font-family:'Schibsted Grotesk',system-ui,sans-serif;font-size:13px;line-height:1.4;",
    "max-width:300px;box-shadow:0 2px 6px rgba(0,0,0,.18);"
  )
}

#' Én girafe (SVG med tooltips) i en given størrelse (tommer).
girafe_figur <- function(gg, maal) {
  ggiraph::girafe(
    ggobj = gg, width_svg = maal[1], height_svg = maal[2],
    fonts = list(sans = skrift_sans()),
    options = list(
      ggiraph::opts_tooltip(css = tooltip_css(), opacity = 1, offx = 14, offy = 14,
                            use_fill = FALSE, use_stroke = FALSE),
      ggiraph::opts_hover(css = paste0("stroke:", BLAEK, ";stroke-width:1.5px;")),
      ggiraph::opts_hover_inv(css = "opacity:0.45;"),
      ggiraph::opts_selection(type = "none"),
      ggiraph::opts_toolbar(saveaspng = FALSE, hidden = c("selection", "zoom", "misc")),
      ggiraph::opts_zoom(min = 1, max = 1),
      ggiraph::opts_sizing(rescale = TRUE, width = 1)
    )
  )
}

#' En figur i to udgaver (bred og smal), så teksten kan læses på alle skærme.
#' CSS viser kun den udgave, der passer til skærmen (.fig-bred/.fig-smal).
#'
#' @param lav Funktion med argumentet `smal` (TRUE/FALSE), der returnerer et ggplot.
#' @param tal Data frame med figurens tal (vises under figuren som tabel).
#' @param alt Kort beskrivelse til skærmlæsere.
figur_html <- function(nr, titel, lav, bred = c(8, 4.5), smal = c(4.2, 5.5), tal = NULL, alt = titel) {
  htmltools::tags$figure(
    id = nr_id(nr, "figur"),
    class = "rapportfigur interaktiv-figur",
    htmltools::tags$figcaption(paste0("Figur ", nr, ": ", titel)),
    htmltools::div(class = "fig-bred", role = "img", `aria-label` = alt, girafe_figur(lav(FALSE), bred)),
    htmltools::div(class = "fig-smal", role = "img", `aria-label` = alt, girafe_figur(lav(TRUE), smal)),
    if (!is.null(tal)) tal_som_tabel(tal)
  )
}

#' Pladsholder, når tallene til en figur mangler.
figur_mangler <- function(nr, titel, besked) {
  htmltools::tags$figure(
    id = nr_id(nr, "figur"),
    class = "rapportfigur figur-mangler",
    htmltools::tags$figcaption(paste0("Figur ", nr, ": ", titel)),
    htmltools::div(class = "mangler-boks", role = "note", htmltools::strong("Figuren mangler. "), besked)
  )
}

#' Tema til rapportens figurer (tema_barometer med lidt luft).
tema_rapport <- function(smal = FALSE) {
  tema_barometer(base_size = if (smal) 11 else 13) +
    ggplot2::theme(
      plot.margin = ggplot2::margin(6, 10, 6, 4),
      panel.grid.major.y = ggplot2::element_blank()
    )
}

# Betegnelser ---------------------------------------------------------------------------

#' "F Bygge og anlæg" -> "Bygge og anlæg" (branchekoden fjernes).
branchenavn <- function(x) {
  x <- gsub('^"|"$', "", x)
  sub("^[A-Z]{1,2} ", "", x)
}

STOERRELSE_DK <- c(
  "<50 employees" = "Under 50", "50-99 employees" = "50–99", "100-249 employees" = "100–249",
  "250-499 employees" = "250–499", "500-999 employees" = "500–999", "1000+ employees" = "1.000+"
)

# Hvilken farve og hvilke ord hver figur bruger.
FIGUR_DIMENSION <- c(`3` = NA, `4` = "kvinder", `5` = "kvinder", `6` = "seniorer", `7` = "indvandrere")

figurfarve <- function(nr) {
  dim <- FIGUR_DIMENSION[[sub("\\..*", "", nr)]]
  if (is.na(dim)) BLAEK_2 else FARVER[[dim]]
}

andel_tekst <- function(x, n) pct_dk(100 * x / n, 0)

# Figurtyper ------------------------------------------------------------------------------

#' Vandrette søjler: antal arbejdspladser pr. branche (ét år eller to år).
figur_branche <- function(nr, titel, fil, gruppe) {
  d <- laes_rapportdata(fil)
  names(d)[1] <- "branche"
  d$branche <- branchenavn(d$branche)
  to_aar <- "AAR" %in% names(d)
  if (!to_aar) d$AAR <- NA_integer_
  d <- d |>
    dplyr::group_by(AAR) |>
    dplyr::mutate(i_alt = sum(n), andel = n / i_alt) |>
    dplyr::ungroup()
  orden <- d |> dplyr::group_by(branche) |> dplyr::summarise(m = max(n)) |> dplyr::arrange(m) |> dplyr::pull(branche)
  d <- d |>
    dplyr::mutate(
      branche = factor(branche, levels = orden),
      aar = factor(AAR),
      tip = paste0(
        "<b>", branche, "</b>", if (to_aar) paste0(" (", AAR, ")"), "<br>",
        antal_dk(n), " arbejdspladser<br>",
        andel_tekst(n, i_alt), " af ", gruppe, if (to_aar) paste0(" i ", AAR)
      ),
      id = paste(branche, AAR)
    )
  farve <- figurfarve(nr)
  lav <- function(smal) {
    g <- ggplot2::ggplot(d, ggplot2::aes(n, branche)) +
      ggplot2::scale_x_continuous(labels = etiket_tal(), expand = ggplot2::expansion(mult = c(0, 0.12)),
                                  position = "top") +
      ggplot2::labs(x = "Antal arbejdspladser", y = NULL) +
      tema_rapport(smal) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     axis.text.y = ggplot2::element_text(colour = BLAEK_2, hjust = 1))
    if (smal) g <- g + ggplot2::scale_y_discrete(labels = \(x) ombryd(x, 24))
    if (to_aar) {
      g + ggiraph::geom_col_interactive(
        ggplot2::aes(fill = aar, tooltip = tip, data_id = id),
        position = ggplot2::position_dodge(width = 0.78, reverse = TRUE), width = 0.75
      ) +
        ggplot2::scale_fill_manual(values = c(`2012` = lysere(farve, 0.4), `2022` = farve)) +
        ggplot2::guides(fill = ggplot2::guide_legend(reverse = FALSE))
    } else {
      g + ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tip, data_id = id), fill = farve, width = 0.72) +
        ggplot2::geom_text(ggplot2::aes(label = antal_dk(n)), hjust = -0.25, size = 3.4,
                           colour = BLAEK_2, family = skrift_sans())
    }
  }
  n_b <- dplyr::n_distinct(d$branche)
  hoejde <- max(2.6, 0.25 * n_b * (if (to_aar) 1.6 else 1) + 0.9)
  tal <- d |>
    dplyr::arrange(dplyr::desc(branche), AAR) |>
    dplyr::transmute(Branche = as.character(branche), `År` = as.character(AAR),
                     Arbejdspladser = antal_dk(n), Andel = andel_tekst(n, i_alt))
  if (!to_aar) tal$`År` <- NULL
  figur_html(nr, titel, lav, bred = c(8, hoejde), smal = c(4.4, hoejde * 1.15), tal = tal,
             alt = paste("Søjlediagram:", titel))
}

#' Lodrette søjler: arbejdspladser efter størrelse, 2012 og 2022 (figur 3.2).
figur_stoerrelse <- function(nr, titel, fil) {
  d <- laes_rapportdata(fil) |>
    dplyr::mutate(
      kat = factor(STOERRELSE_DK[BRANCHE], levels = STOERRELSE_DK),
      aar = factor(AAR)
    ) |>
    dplyr::group_by(AAR) |>
    dplyr::mutate(andel = n / sum(n)) |>
    dplyr::ungroup() |>
    dplyr::mutate(tip = paste0("<b>", kat, " ansatte (", AAR, ")</b><br>", antal_dk(n),
                               " arbejdspladser<br>", andel_tekst(andel, 1), " af de 7.225 arbejdspladser"),
                  id = paste(kat, AAR))
  lav <- function(smal) {
    ggplot2::ggplot(d, ggplot2::aes(kat, n, fill = aar)) +
      ggiraph::geom_col_interactive(ggplot2::aes(tooltip = tip, data_id = id),
                                    position = ggplot2::position_dodge(width = 0.8), width = 0.76) +
      ggplot2::scale_fill_manual(values = c(`2012` = lysere(BLAEK_2, 0.4), `2022` = BLAEK_2)) +
      ggplot2::scale_y_continuous(labels = etiket_tal(), expand = ggplot2::expansion(mult = c(0, 0.06))) +
      ggplot2::labs(x = "Antal ansatte", y = "Arbejdspladser") +
      tema_rapport(smal) +
      ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_line(colour = LINJE, linewidth = 0.35),
                     axis.text.x = if (smal) ggplot2::element_text(angle = 35, hjust = 1) else ggplot2::element_text())
  }
  tal <- d |> dplyr::arrange(kat, AAR) |>
    dplyr::transmute(`Ansatte` = as.character(kat), `År` = as.character(AAR),
                     Arbejdspladser = antal_dk(n), Andel = andel_tekst(andel, 1))
  figur_html(nr, titel, lav, bred = c(8, 3.6), smal = c(4.4, 4.2), tal = tal,
             alt = paste("Søjlediagram:", titel))
}

#' Danmarkskort med de fem regioner (forenklede grænser; Bornholm flyttet ind).
regionskort <- function() {
  if (is.null(.rapport_cache$kort)) {
    .rapport_cache$kort <- sf::st_read(file.path(RAPPORT_DATA, "regioner.geojson"), quiet = TRUE) |>
      sf::st_transform(25832)
  }
  .rapport_cache$kort
}
.rapport_cache <- new.env(parent = emptyenv())

#' Kort: antal arbejdspladser i gruppen pr. region (ét eller to år).
figur_kort <- function(nr, titel, fil, gruppe) {
  d <- laes_rapportdata(fil)
  names(d)[1] <- "region"
  if (!"AAR" %in% names(d)) d$AAR <- NA_integer_
  d <- d |> dplyr::group_by(AAR) |> dplyr::mutate(i_alt = sum(n, na.rm = TRUE), andel = n / i_alt) |> dplyr::ungroup()
  kort <- regionskort() |>
    dplyr::inner_join(d, by = "region", relationship = "one-to-many") |>
    dplyr::mutate(
      tip = paste0(
        "<b>Region ", region, "</b>", ifelse(is.na(AAR), "", paste0(" (", AAR, ")")), "<br>",
        ifelse(is.na(n),
               paste0("Tallet er skjult, fordi der er for få ", gruppe, " i regionen (diskretion)"),
               paste0(antal_dk(n), " ", gruppe, "<br>",
                      "Det er ", andel_tekst(n, i_alt), " af alle ", gruppe, " i landet",
                      ifelse(is.na(AAR), "", paste0(" i ", AAR))))
      ),
      id = paste(region, AAR),
      aar = factor(AAR)
    )
  etiketter <- kort |>
    dplyr::mutate(punkt = sf::st_point_on_surface(sf::st_geometry(kort))) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(x = purrr::map_dbl(punkt, 1), y = purrr::map_dbl(punkt, 2),
                  label = ifelse(is.na(n), "Skjult", paste0(antal_dk(n), "\n(", andel_tekst(n, i_alt), ")")))
  farve <- figurfarve(nr)
  to_aar <- dplyr::n_distinct(d$AAR) > 1
  lav <- function(smal) {
    g <- ggplot2::ggplot(kort) +
      ggiraph::geom_sf_interactive(ggplot2::aes(fill = andel, tooltip = tip, data_id = id),
                                   colour = PAPIR, linewidth = 0.4) +
      ggplot2::geom_label(data = etiketter, ggplot2::aes(x, y, label = label),
                          size = if (smal) 2.9 else 3.2, lineheight = 0.95, family = skrift_sans(),
                          colour = BLAEK, fill = grDevices::adjustcolor(PAPIR, 0.85),
                          linewidth = 0, label.padding = ggplot2::unit(2, "pt")) +
      ggplot2::scale_fill_gradient(low = lysere(farve, 0.12), high = lysere(farve, 0.85),
                                   labels = \(x) pct_dk(100 * x), name = "Andel af gruppen",
                                   limits = c(0, NA), guide = "none", na.value = FLADE) +
      ggplot2::coord_sf(datum = NA, expand = FALSE) +
      ggplot2::theme_void(base_family = skrift_sans()) +
      ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", hjust = 0.05, size = 12,
                                                        colour = BLAEK, margin = ggplot2::margin(b = 4)),
                     plot.background = ggplot2::element_rect(fill = PAPIR, colour = NA))
    if (to_aar) g <- g + ggplot2::facet_wrap(ggplot2::vars(aar), ncol = if (smal) 1 else 2)
    g
  }
  tal <- d |> dplyr::arrange(AAR, dplyr::desc(n)) |>
    dplyr::transmute(Region = region, `År` = as.character(AAR),
                     Arbejdspladser = dplyr::coalesce(antal_dk(n), "Skjult"),
                     `Andel af gruppen` = dplyr::coalesce(andel_tekst(n, i_alt), "–"))
  if (!to_aar) tal$`År` <- NULL
  figur_html(nr, titel, lav,
             bred = if (to_aar) c(8, 4.4) else c(5.2, 4.6),
             smal = if (to_aar) c(4.2, 8.2) else c(4.2, 4.2),
             tal = tal, alt = paste("Kort over de fem regioner:", titel))
}

#' Fordeling af andelen på alle 7.225 arbejdspladser, 2012 og 2022 (figur 4.1, 6.1, 7.1).
figur_fordeling <- function(nr, titel, fil, dimension, graenser, x_titel) {
  d <- laes_rapportdata(fil) |>
    dplyr::mutate(fra = 100 * lo, til = 100 * hi, midt = (fra + til) / 2, aar = factor(year))
  bredde <- min(diff(sort(unique(d$fra))))
  decim <- if (bredde < 1) 1 else 0
  ord <- c(kvinder = "kvinder", seniorer = "seniorer", indvandrere = "indvandrere og efterkommere")[[dimension]]
  vis <- d |> dplyr::filter(!is.na(n_arbejdspladser)) |>
    dplyr::mutate(
      tip = paste0("<b>", aar, ": ", tal_dk(fra, decim), "–", tal_dk(til, decim), " % ", ord, "</b><br>",
                   antal_dk(n_arbejdspladser), " arbejdspladser<br>",
                   antal_dk(n_ansatte), " ansatte i alt"),
      id = paste(aar, fra)
    )
  farve <- FARVER[[dimension]]
  lav <- function(smal) {
    ggplot2::ggplot(vis, ggplot2::aes(xmin = fra, xmax = til, ymin = 0, ymax = n_arbejdspladser)) +
      ggiraph::geom_rect_interactive(ggplot2::aes(tooltip = tip, data_id = id), fill = farve, colour = NA) +
      ggplot2::geom_vline(xintercept = graenser, colour = BLAEK, linewidth = 0.45, linetype = "22") +
      ggplot2::facet_wrap(ggplot2::vars(aar), ncol = 1) +
      ggplot2::scale_x_continuous(labels = etiket_pct(), breaks = seq(0, 100, if (smal) 20 else 10),
                                  expand = ggplot2::expansion(mult = c(0.005, 0.01))) +
      ggplot2::scale_y_continuous(labels = etiket_tal(), expand = ggplot2::expansion(mult = c(0, 0.08))) +
      ggplot2::labs(x = x_titel, y = "Arbejdspladser") +
      tema_rapport(smal) +
      ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_line(colour = LINJE, linewidth = 0.35),
                     panel.spacing.y = ggplot2::unit(14, "pt"))
  }
  figur_html(nr, titel, lav, bred = c(8, 5), smal = c(4.4, 5.6),
             alt = paste("Histogram:", titel, "Lodrette linjer markerer grænserne for rapportens grupper."))
}

#' Forandring 2012–2022 for arbejdspladserne i én gruppe (figur 4.4, 5.3, 6.4, 7.4).
#' Søjler med mindst `graense` procentpoint i den markerede retning er fremhævet.
figur_forandring_bins <- function(nr, titel, fil, dimension, graense, x_titel, vend = FALSE) {
  d <- laes_rapportdata(fil) |>
    dplyr::mutate(fra = 100 * lo, til = 100 * hi)
  if (vend) d <- d |> dplyr::mutate(f = -til, t = -fra, fra = f, til = t) |> dplyr::select(-f, -t)
  d <- d |> dplyr::arrange(fra)
  w <- stats::median(d$til[is.finite(d$til) & is.finite(d$fra)] - d$fra[is.finite(d$til) & is.finite(d$fra)])
  d <- d |>
    dplyr::mutate(
      x0 = dplyr::if_else(is.finite(fra), fra, til - w),
      x1 = dplyr::if_else(is.finite(til), til, fra + w),
      aaben_lav = !is.finite(fra), aaben_hoej = !is.finite(til),
      midt = (x0 + x1) / 2,
      fremhaev = if (graense > 0) midt >= graense else midt <= graense,
      interval = dplyr::case_when(
        aaben_lav ~ paste("Under", tal_fortegn_dk(til, 1)),
        aaben_hoej ~ paste("Over", tal_fortegn_dk(fra, 1)),
        TRUE ~ paste0(tal_fortegn_dk(fra, 1), " til ", tal_fortegn_dk(til, 1))
      ),
      tip = paste0("<b>", interval, " procentpoint</b><br>", antal_dk(n_arbejdspladser), " arbejdspladser",
                   dplyr::if_else(fremhaev, paste0("<br>Ændring på mindst ", tal_dk(abs(graense)),
                                                   " procentpoint"), "")),
      id = interval
    )
  farve <- FARVER[[dimension]]
  kant <- range(c(d$x0, d$x1))
  lav <- function(smal) {
    ggplot2::ggplot(d, ggplot2::aes(xmin = x0 + w * 0.04, xmax = x1 - w * 0.04, ymin = 0, ymax = n_arbejdspladser)) +
      ggiraph::geom_rect_interactive(ggplot2::aes(fill = fremhaev, tooltip = tip, data_id = id)) +
      ggplot2::geom_vline(xintercept = 0, colour = BLAEK_2, linewidth = 0.4) +
      ggplot2::geom_vline(xintercept = graense, colour = BLAEK, linewidth = 0.45, linetype = "22") +
      ggplot2::annotate("text", x = graense, y = Inf, vjust = 1.3,
                        hjust = if (graense > 0) -0.06 else 1.06,
                        label = paste0("Grænsen på\n", tal_fortegn_dk(graense, 0), " procentpoint"),
                        size = if (smal) 3 else 3.3, lineheight = 1, colour = BLAEK, family = skrift_sans()) +
      ggplot2::scale_fill_manual(values = c(`TRUE` = farve, `FALSE` = lysere(farve, 0.35)), guide = "none") +
      ggplot2::scale_x_continuous(
        labels = \(x) tal_fortegn_dk(x, 0), breaks = seq(-40, 40, if (smal) 10 else 5),
        expand = ggplot2::expansion(mult = c(0.01, 0.01))
      ) +
      ggplot2::scale_y_continuous(labels = etiket_tal(), expand = ggplot2::expansion(mult = c(0, 0.08))) +
      ggplot2::coord_cartesian(xlim = kant) +
      ggplot2::labs(x = x_titel, y = "Arbejdspladser") +
      tema_rapport(smal) +
      ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_line(colour = LINJE, linewidth = 0.35))
  }
  tal <- d |> dplyr::transmute(`Ændring (procentpoint)` = interval, Arbejdspladser = antal_dk(n_arbejdspladser))
  figur_html(nr, titel, lav, bred = c(8, 3.9), smal = c(4.4, 4.4), tal = tal,
             alt = paste("Histogram:", titel))
}

#' Figur 2.1 (diagram uden tal).
figur_2_1 <- function(nr, titel) {
  lav <- function(smal) figur_forandringsmekanisme(base_size = if (smal) 10 else 12)
  figur_html(nr, titel, lav, bred = c(8, 3.3), smal = c(4.4, 2.2),
             alt = paste("Diagram med tre cirkler: medarbejdere der kommer ind (65 % grønne),",
                         "den eksisterende medarbejderstab (25 % grønne) og medarbejdere der forlader",
                         "arbejdspladsen (ingen grønne)."))
}

# Hvilken figur er hvilken -----------------------------------------------------------------

FIGURER <- list(
  "2.1" = \(nr, titel) figur_2_1(nr, titel),
  "3.1" = \(nr, titel) figur_branche(nr, titel, "figur_3_1.csv", "de store arbejdspladser"),
  "3.2" = \(nr, titel) figur_stoerrelse(nr, titel, "figur_3_2.csv"),
  "3.3" = \(nr, titel) figur_kort(nr, titel, "figur_3_3.csv", "store arbejdspladser"),
  "4.1" = \(nr, titel) figur_fordeling(nr, titel, "figur_4_1.csv", "kvinder", c(20, 80), "Andel kvindelige ansatte"),
  "4.2" = \(nr, titel) figur_kort(nr, titel, "figur_4_2.csv", "mandsdominerede arbejdspladser"),
  "4.3" = \(nr, titel) figur_branche(nr, titel, "figur_4_3.csv", "de mandsdominerede arbejdspladser"),
  "4.4" = \(nr, titel) figur_forandring_bins(nr, titel, "figur_4_4.csv", "kvinder", 10,
                                             "Ændring i andelen af kvindelige ansatte (procentpoint)"),
  "4.5" = \(nr, titel) figur_kort(nr, titel, "figur_4_5.csv", "mandsdominerede arbejdspladser, der hævede kvindeandelen med mindst 10 procentpoint,"),
  "4.6" = \(nr, titel) figur_branche(nr, titel, "figur_4_6.csv", "de mandsdominerede arbejdspladser, der hævede kvindeandelen med mindst 10 procentpoint"),
  "5.1" = \(nr, titel) figur_kort(nr, titel, "figure_5_1.csv", "kvindedominerede arbejdspladser"),
  "5.2" = \(nr, titel) figur_branche(nr, titel, "figure_5_2.csv", "de kvindedominerede arbejdspladser"),
  # Filen figur_5_2.csv har ændringen i andelen af mænd; figuren viser kvindeandelen (fortegn vendt).
  "5.3" = \(nr, titel) figur_forandring_bins(nr, titel, "figur_5_2.csv", "kvinder", -10,
                                             "Ændring i andelen af kvindelige ansatte (procentpoint)", vend = TRUE),
  "5.4" = \(nr, titel) figur_kort(nr, titel, "figure_5_4.csv", "kvindedominerede arbejdspladser, der sænkede kvindeandelen med mindst 10 procentpoint,"),
  "5.5" = \(nr, titel) figur_branche(nr, titel, "figure_5_5.csv", "de kvindedominerede arbejdspladser, der sænkede kvindeandelen med mindst 10 procentpoint"),
  "6.1" = \(nr, titel) figur_fordeling(nr, titel, "figur_6_1.csv", "seniorer", 5, "Andel seniorer (55 år og derover)"),
  "6.2" = \(nr, titel) figur_kort(nr, titel, "figure_6_2.csv", "arbejdspladser med under 5 % seniorer"),
  "6.3" = \(nr, titel) figur_branche(nr, titel, "figure_6_3.csv", "arbejdspladserne med under 5 % seniorer"),
  "6.4" = \(nr, titel) figur_forandring_bins(nr, titel, "figur_6_4.csv", "seniorer", 10,
                                             "Ændring i andelen af seniorer (procentpoint)"),
  "6.5" = \(nr, titel) figur_kort(nr, titel, "figure_6_5.csv", "arbejdspladser, der hævede seniorandelen med mindst 10 procentpoint,"),
  "6.6" = \(nr, titel) figur_branche(nr, titel, "figure_6_6.csv", "arbejdspladserne, der hævede seniorandelen med mindst 10 procentpoint"),
  "7.1" = \(nr, titel) figur_fordeling(nr, titel, "figur_7_1.csv", "indvandrere", 1, "Andel indvandrere og efterkommere"),
  "7.2" = \(nr, titel) figur_kort(nr, titel, "figure_7_2.csv", "arbejdspladser med under 1 % indvandrere og efterkommere"),
  "7.3" = \(nr, titel) figur_mangler(nr, titel, paste(
    "Filen figure_7_3.csv indeholder ikke branchefordelingen, men antallet af arbejdspladser,",
    "der kom over 1 %. Læg branchefordelingen i rapporten/data/figure_7_3.csv",
    "(kolonnerne BRANCHE_KAT.y og n), så tegnes figuren automatisk.")),
  "7.4" = \(nr, titel) figur_forandring_bins(nr, titel, "figur_7_4.csv", "indvandrere", 10,
                                             "Ændring i andelen af indvandrere og efterkommere (procentpoint)"),
  "7.5" = \(nr, titel) figur_kort(nr, titel, "figure_7_5.csv", "arbejdspladser, der hævede indvandrerandelen med mindst 10 procentpoint,"),
  "7.6" = \(nr, titel) figur_branche(nr, titel, "figure_7_6.csv", "arbejdspladserne, der hævede indvandrerandelen med mindst 10 procentpoint")
)

#' En af rapportens figurer.
rapportfigur <- function(nr, titel) {
  lav <- FIGURER[[nr]]
  if (is.null(lav)) stop("Ukendt figur: ", nr, call. = FALSE)
  # Figur 7.3 tegnes, hvis de rigtige tal ligger i filen.
  if (nr == "7.3") {
    d <- laes_rapportdata("figure_7_3.csv")
    if ("BRANCHE_KAT.y" %in% names(d)) {
      return(figur_branche(nr, titel, "figure_7_3.csv", "arbejdspladserne med under 1 % indvandrere og efterkommere"))
    }
  }
  lav(nr, titel)
}
