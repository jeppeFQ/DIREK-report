# =============================================================================
# figurer.R
# Alle figurer, som siderne og appen tegner. Bruger det fælles tema (tema.R)
# og de faste dimensionsfarver.
#
# Kræver: konstanter.R, format.R, tema.R
# =============================================================================

# Fælles mål for fordelingsbjælkerne (i punkter).
BJAELKE_TYK <- 9
BJAELKE_TYND <- 9

#' Øvre grænse for x-aksen pr. dimension: plads til fordeling, værdi og grænser.
akse_max <- function(vaerdier, loft = 100, trin = 10) {
  m <- max(c(vaerdier, trin), na.rm = TRUE) * 1.12
  pmin(loft, trin * ceiling(m / trin))
}

# Placering (barometerets hovedfigur) ---------------------------------------------------

#' Tre paneler – én pr. dimension – med referencegruppens fordeling
#' (10.-90. percentil, 25.-75. percentil og medianen) og arbejdspladsens
#' placering.
#'
#' @param placering Tabel fra beregn_placering() (eller tilsvarende med
#'   kolonnerne dimension, andel, p10-p90, graense_lav, graense_hoej).
#' @param vis_graenser Vis rapportens grænser som stiplede linjer.
figur_placering <- function(placering, vis_graenser = TRUE, base_size = 13, n_brud = 6) {
  d <- placering |>
    dplyr::filter(!is.na(p50)) |>
    dplyr::mutate(
      xmax = purrr::pmap_dbl(
        list(p90, andel, graense_lav, graense_hoej, dimension),
        \(p90, a, gl, gh, dim) akse_max(c(p90, a, gl, if (dim == "kvinder") gh))
      ),
      panel = dimension_faktor(dimension, "andel_navn"),
      farve_lys = FARVER_LYS[dimension],
      farve_mellem = FARVER_MELLEM[dimension],
      farve = FARVER[dimension]
    )
  if (nrow(d) == 0) return(NULL)

  graenser <- dplyr::bind_rows(
    d |> dplyr::select(panel, dimension, xmax, graense = graense_lav),
    d |> dplyr::select(panel, dimension, xmax, graense = graense_hoej)
  ) |>
    dplyr::filter(graense < xmax)

  jer <- d |> dplyr::filter(!is.na(andel))

  p <- ggplot2::ggplot(d, ggplot2::aes(y = 0)) +
    ggplot2::geom_blank(ggplot2::aes(x = 0)) +
    ggplot2::geom_blank(ggplot2::aes(x = xmax)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p10, xend = p90, yend = 0, colour = I(farve_lys)),
      linewidth = BJAELKE_TYND, lineend = "butt"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p25, xend = p75, yend = 0, colour = I(farve_mellem)),
      linewidth = BJAELKE_TYK, lineend = "butt"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p50, xend = p50, y = -0.32, yend = 0.32),
      colour = BLAEK, linewidth = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = p50, y = -0.5, label = paste("median", pct_dk(p50))),
      colour = BLAEK_2, size = base_size * 0.27, vjust = 1, family = skrift_sans()
    )

  # Rapportens grænser som stiplede linjer oven på bjælkerne.
  if (vis_graenser && nrow(graenser) > 0) {
    p <- p + ggplot2::geom_segment(
      data = graenser,
      ggplot2::aes(x = graense, xend = graense, y = -0.42, yend = 0.42),
      colour = BLAEK_2, linewidth = 0.45, linetype = "22"
    )
  }

  if (nrow(jer) > 0) {
    p <- p +
      ggplot2::geom_point(
        data = jer, ggplot2::aes(x = andel, fill = I(farve)),
        shape = 21, size = 5.2, stroke = 1.6, colour = PAPIR
      ) +
      ggplot2::geom_text(
        data = jer,
        ggplot2::aes(x = andel, y = 0.5, label = paste("Jer:", pct_dk(andel))),
        colour = BLAEK, size = base_size * 0.29, vjust = 0, fontface = "bold",
        family = skrift_sans()
      )
  }

  p +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1, scales = "free_x") +
    ggplot2::scale_x_continuous(
      labels = etiket_pct(),
      expand = ggplot2::expansion(mult = c(0.01, 0.03)),
      breaks = \(lim) scales::breaks_pretty(n = n_brud)(c(0, lim[2]))
    ) +
    ggplot2::scale_y_continuous(limits = c(-0.95, 0.95), breaks = NULL) +
    ggplot2::labs(x = NULL, y = NULL) +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.spacing.y = ggplot2::unit(14, "pt")
    )
}

#' Alternativ tekst til placeringsfiguren (bygges af tallene).
alt_placering <- function(placering) {
  dele <- placering |>
    dplyr::filter(!is.na(p50)) |>
    purrr::pmap_chr(\(...) {
      r <- list(...)
      paste0(
        r$andel_navn, ": referencegruppens midterste 80\u00a0% ligger mellem ",
        pct_dk(r$p10), " og ", pct_dk(r$p90), ", den midterste halvdel mellem ",
        pct_dk(r$p25), " og ", pct_dk(r$p75), ", medianen er ", pct_dk(r$p50),
        if (!is.na(r$andel)) paste0(", og jeres andel er ", pct_dk(r$andel)) else "",
        "."
      )
    })
  paste(
    "Figur med tre vandrette bjælker, én for hver dimension, der viser fordelingen i referencegruppen.",
    paste(dele, collapse = " ")
  )
}

# Referencegruppens udvikling over årene ------------------------------------------------

#' Referencegruppens fordeling år for år (bånd og median) for de grupper,
#' placeringen bruger, med arbejdspladsens værdi i det valgte år.
#'
#' @param udvikling Tabel med kolonnerne dimension, aar, p10-p90 (én række pr.
#'   dimension og år).
#' @param jer Valgfri tabel med dimension, aar og andel.
figur_udvikling <- function(udvikling, jer = NULL, base_size = 12, ncol = 3) {
  d <- udvikling |>
    dplyr::mutate(panel = dimension_faktor(dimension, "navn"))
  if (nrow(d) == 0) return(NULL)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = aar)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p10, ymax = p90, fill = I(FARVER_LYS[dimension]))
    ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = p25, ymax = p75, fill = I(FARVER_MELLEM[dimension]))
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = p50, colour = I(FARVER[dimension])),
      linewidth = 0.9, lineend = "round", linejoin = "round"
    )

  if (!is.null(jer) && nrow(jer) > 0) {
    jer <- jer |>
      dplyr::filter(!is.na(andel)) |>
      dplyr::mutate(panel = dimension_faktor(dimension, "navn"))
    p <- p + ggplot2::geom_point(
      data = jer, ggplot2::aes(y = andel, fill = I(FARVER[dimension])),
      shape = 21, size = 3.6, stroke = 1.3, colour = PAPIR
    )
  }

  p +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = ncol, scales = "free_y") +
    ggplot2::scale_x_continuous(
      breaks = scales::breaks_pretty(n = 5),
      labels = \(x) as.character(x),
      expand = ggplot2::expansion(mult = 0.02)
    ) +
    ggplot2::scale_y_continuous(
      labels = etiket_pct(),
      limits = \(lim) c(0, max(10, lim[2])),
      expand = ggplot2::expansion(mult = c(0, 0.06))
    ) +
    ggplot2::labs(x = NULL, y = NULL) +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

#' Alternativ tekst til udviklingsfiguren.
alt_udvikling <- function(udvikling, indledning) {
  dele <- udvikling |>
    dplyr::filter(aar %in% range(aar)) |>
    dplyr::arrange(match(dimension, DIMENSIONER$dimension), aar) |>
    dplyr::summarise(
      tekst = paste0(
        etiket("dimension", dplyr::first(dimension)), ": medianen var ",
        pct_dk(dplyr::first(p50)), " i ", dplyr::first(aar), " og ",
        pct_dk(dplyr::last(p50)), " i ", dplyr::last(aar), "."
      ),
      .by = dimension
    )
  paste(indledning, paste(dele$tekst, collapse = " "))
}

# Forandring ------------------------------------------------------------------------

#' Placering af en forandring (procentpoint) i fordelingen af forandringer.
figur_forandring <- function(placering, base_size = 13, n_brud = 7) {
  d <- placering |>
    dplyr::filter(!is.na(p50)) |>
    dplyr::mutate(
      graense = purrr::pmap_dbl(list(p10, p90, forandring), \(a, b, f) {
        m <- max(abs(c(a, b, f, FORANDRING_GRAENSE_PP)), na.rm = TRUE) * 1.15
        5 * ceiling(m / 5)
      }),
      panel = dimension_faktor(dimension, "navn"),
      farve_lys = FARVER_LYS[dimension],
      farve_mellem = FARVER_MELLEM[dimension],
      farve = FARVER[dimension]
    )
  if (nrow(d) == 0) return(NULL)
  jer <- d |> dplyr::filter(!is.na(forandring))

  p <- ggplot2::ggplot(d, ggplot2::aes(y = 0)) +
    ggplot2::geom_blank(ggplot2::aes(x = -graense)) +
    ggplot2::geom_blank(ggplot2::aes(x = graense)) +
    ggplot2::geom_vline(xintercept = 0, colour = DAEMPET, linewidth = 0.4) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p10, xend = p90, yend = 0, colour = I(farve_lys)),
      linewidth = BJAELKE_TYND, lineend = "butt"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p25, xend = p75, yend = 0, colour = I(farve_mellem)),
      linewidth = BJAELKE_TYK, lineend = "butt"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p50, xend = p50, y = -0.32, yend = 0.32),
      colour = BLAEK, linewidth = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = p50, y = -0.5, label = paste("median", tal_fortegn_dk(p50))),
      colour = BLAEK_2, size = base_size * 0.27, vjust = 1, family = skrift_sans()
    )
  if (nrow(jer) > 0) {
    p <- p +
      ggplot2::geom_point(
        data = jer, ggplot2::aes(x = forandring, fill = I(farve)),
        shape = 21, size = 5.2, stroke = 1.6, colour = PAPIR
      ) +
      ggplot2::geom_text(
        data = jer,
        ggplot2::aes(x = forandring, y = 0.5, label = paste("Jer:", tal_fortegn_dk(forandring))),
        colour = BLAEK, size = base_size * 0.29, vjust = 0, fontface = "bold",
        family = skrift_sans()
      )
  }
  p +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1, scales = "free_x") +
    ggplot2::scale_x_continuous(
      labels = etiket_fortegn(),
      breaks = scales::breaks_pretty(n = n_brud),
      expand = ggplot2::expansion(mult = 0.03)
    ) +
    ggplot2::scale_y_continuous(limits = c(-0.95, 0.95), breaks = NULL) +
    ggplot2::labs(x = "Ændring i procentpoint", y = NULL) +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.spacing.y = ggplot2::unit(14, "pt")
    )
}

#' Alternativ tekst til forandringsfiguren.
alt_forandring <- function(placering) {
  dele <- placering |>
    dplyr::filter(!is.na(p50)) |>
    purrr::pmap_chr(\(...) {
      r <- list(...)
      paste0(
        r$navn, ": den midterste halvdel af arbejdsstederne ændrede sig mellem ",
        pp_dk(r$p25), " og ", pp_dk(r$p75), ", medianen var ", pp_dk(r$p50),
        if (!is.na(r$forandring)) paste0(", og jeres ændring var ", pp_dk(r$forandring)) else "",
        "."
      )
    })
  paste(
    "Figur med tre vandrette bjælker, der viser, hvor meget andelen ændrede sig på sammenlignelige arbejdssteder.",
    paste(dele, collapse = " ")
  )
}

# Rapportens figur 2.1 ------------------------------------------------------------------

# Farver fra rapportens egne figurer (figur 2.1 omtaler "de grønne").
RAPPORT_GROEN <- FARVER[["kvinder"]]  # "de grønne" i figur 2.1

#' Figur 2.1: Forandring i sammensætning af en arbejdsplads (gentegnet fra
#' rapportens diagram). Tre cirkler: tilgang, eksisterende stab og afgang, med
#' andelen af "grønne" i hver.
figur_forandringsmekanisme <- function(base_size = 12) {
  cirkler <- tibble::tibble(
    id = c("ind", "stab", "ud"),
    x = c(0, 3.1, 6.2),
    r = c(0.62, 1.05, 0.45),
    groen = c(0.65, 0.25, 0),
    tekst = c(
      "Medarbejdere der kommer ind på arbejdspladsen",
      "Eksisterende medarbejderstab",
      "Medarbejdere der forlader arbejdspladsen"
    )
  )
  kile <- function(x0, r, fra, til, n = 120) {
    v <- seq(fra, til, length.out = n)
    hel <- isTRUE(all.equal(til - fra, 2 * pi))
    if (hel) return(tibble::tibble(x = x0 + r * sin(v), y = r * cos(v)))
    tibble::tibble(x = c(x0, x0 + r * sin(v), x0), y = c(0, r * cos(v), 0))
  }
  flader <- purrr::pmap(cirkler, \(id, x, r, groen, tekst) {
    dele <- list()
    if (groen > 0) dele$groen <- kile(x, r, 0, 2 * pi * groen)
    if (groen < 1) dele$andre <- kile(x, r, 2 * pi * groen, 2 * pi)
    purrr::imap(dele, \(d, del) dplyr::mutate(d, id = id, del = del)) |> purrr::list_rbind()
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(gruppe = paste(id, del))

  pile <- tibble::tibble(
    x = c(cirkler$x[1] + cirkler$r[1] + 0.25, cirkler$x[2] + cirkler$r[2] + 0.25),
    xend = c(cirkler$x[2] - cirkler$r[2] - 0.25, cirkler$x[3] - cirkler$r[3] - 0.25)
  )

  ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = flader,
      ggplot2::aes(x, y, group = gruppe, fill = del),
      colour = PAPIR, linewidth = 0.8
    ) +
    ggplot2::geom_segment(
      data = pile,
      ggplot2::aes(x = x, xend = xend, y = 0, yend = 0),
      colour = BLAEK_2, linewidth = 0.6,
      arrow = ggplot2::arrow(length = ggplot2::unit(7, "pt"), type = "closed")
    ) +
    ggplot2::geom_text(
      data = cirkler,
      ggplot2::aes(x = x, y = -1.35, label = ombryd(tekst, 18)),
      vjust = 1, lineheight = 1.05, colour = BLAEK, size = base_size * 0.3,
      family = skrift_sans()
    ) +
    ggplot2::scale_fill_manual(
      values = c(groen = RAPPORT_GROEN, andre = BLAEK_2),
      guide = "none"
    ) +
    ggplot2::coord_equal(xlim = c(-1.2, 7.4), ylim = c(-2.3, 1.15), expand = FALSE) +
    ggplot2::theme_void(base_family = skrift_sans()) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = PAPIR, colour = NA))
}

# Figurer til siden "Udvikling 2012-2022" -------------------------------------------------

#' Andelen af arbejdssteder under og over rapportens grænser år for år, ét
#' panel pr. grænse.
#'
#' @param data Tabel med dimension, aar, andel_lav og andel_hoej (hele landet).
#' @param ncol 3 (rækker efter nedre og øvre grænse) eller 2 (rækker efter
#'   dimension, til smalle skærme).
figur_graenser <- function(data, base_size = 12, ncol = 3, etiket_bredde = if (ncol == 2) 16 else 26) {
  d <- dplyr::bind_rows(
    data |> dplyr::transmute(dimension, aar, andel = andel_lav, side = "lav"),
    data |> dplyr::transmute(dimension, aar, andel = andel_hoej, side = "hoej")
  ) |>
    dplyr::left_join(
      DIMENSIONER |> dplyr::select(dimension, lav_tekst, hoej_tekst),
      by = "dimension"
    ) |>
    dplyr::mutate(etiket = stort_begyndelsesbogstav(dplyr::if_else(side == "lav", lav_tekst, hoej_tekst)))

  # Panelernes rækkefølge: med tre kolonner står de nedre grænser i første
  # række; med to kolonner står hver dimension på sin egen række.
  raekkefoelge <- panelorden(DIMENSIONER$dimension, c("lav", "hoej"), dimension_foerst = ncol == 2)
  niveauer <- raekkefoelge |>
    dplyr::left_join(dplyr::distinct(d, dimension, side, etiket), by = c("dimension", "side")) |>
    dplyr::pull(etiket)
  d <- d |> dplyr::mutate(panel = factor(etiket, levels = niveauer))
  slut <- d |> dplyr::filter(aar == max(aar), !is.na(andel))

  ggplot2::ggplot(d, ggplot2::aes(aar, andel, colour = dimension)) +
    ggplot2::geom_line(linewidth = 0.9, lineend = "round", na.rm = TRUE) +
    ggplot2::geom_point(data = slut, size = 2.2) +
    ggplot2::geom_text(
      data = slut,
      ggplot2::aes(label = pct_dk(andel)),
      hjust = 0, nudge_x = 0.45, size = base_size * 0.28,
      colour = BLAEK_2, family = skrift_sans()
    ) +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = ncol, labeller = ggplot2::label_wrap_gen(etiket_bredde)) +
    scale_colour_dimension(guide = "none") +
    ggplot2::scale_x_continuous(
      breaks = aar_brud(), labels = \(x) as.character(x),
      expand = ggplot2::expansion(mult = c(0.03, if (ncol == 2) 0.32 else 0.2))
    ) +
    ggplot2::scale_y_continuous(
      labels = etiket_pct(), limits = \(l) c(0, max(10, l[2])),
      expand = ggplot2::expansion(mult = c(0, 0.08))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = "Andel af arbejdsstederne") +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.spacing.x = ggplot2::unit(if (ncol == 2) 14 else 18, "pt"),
      panel.spacing.y = ggplot2::unit(16, "pt")
    )
}

#' Alle kombinationer af dimension og side (lav/hoej) i en bestemt rækkefølge.
panelorden <- function(dimensioner, sider, dimension_foerst = FALSE) {
  if (dimension_foerst) {
    tibble::tibble(dimension = rep(dimensioner, each = length(sider)), side = rep(sider, length(dimensioner)))
  } else {
    tibble::tibble(dimension = rep(dimensioner, length(sider)), side = rep(sider, each = length(dimensioner)))
  }
}

#' Brud på årsaksen: første, midterste og sidste år.
aar_brud <- function() c(AAR_FRA, (AAR_FRA + AAR_TIL) %/% 2L, AAR_TIL)

#' Alternativ tekst til figur_graenser().
alt_graenser <- function(data) {
  fra <- min(data$aar)
  til <- max(data$aar)
  vis <- \(x) if (length(x) == 0 || is.na(x)) "ikke vist" else pct_dk(x)
  dele <- data |>
    dplyr::select(dimension, aar, andel_lav, andel_hoej) |>
    dplyr::left_join(DIMENSIONER |> dplyr::select(dimension, navn, lav_tekst, hoej_tekst), by = "dimension") |>
    dplyr::arrange(match(dimension, DIMENSIONER$dimension)) |>
    dplyr::summarise(
      tekst = paste0(
        dplyr::first(navn), ": Andelen af arbejdssteder med ", dplyr::first(lav_tekst), " var ",
        vis(andel_lav[aar == fra]), " i ", fra, " og ", vis(andel_lav[aar == til]), " i ", til,
        ", og andelen med ", dplyr::first(hoej_tekst), " var ",
        vis(andel_hoej[aar == fra]), " og ", vis(andel_hoej[aar == til]), "."
      ),
      .by = dimension
    )
  paste(
    "Figur med seks paneler, ét for hver af rapportens grænser, der viser andelen af arbejdssteder under eller over grænsen år for år.",
    paste(dele$tekst, collapse = " ")
  )
}

#' Medianen år for år i to eller flere grupper (fx offentlig og privat sektor).
#'
#' @param data Tabel med dimension, aar, gruppe (tekst) og p50.
figur_median_grupper <- function(data, base_size = 12, ncol = 3) {
  d <- data |>
    dplyr::mutate(panel = dimension_faktor(dimension, "navn"))
  grupper <- unique(d$gruppe)
  # Etiketter ved sidste år; skubbes fra hinanden, hvis de ligger for tæt.
  slut <- d |>
    dplyr::filter(aar == max(aar)) |>
    dplyr::mutate(
      etiket_y = skil_etiketter(p50, 0.13 * max(10, max(p50, na.rm = TRUE) * 1.08)),
      .by = dimension
    )
  ggplot2::ggplot(d, ggplot2::aes(aar, p50, group = gruppe, colour = dimension)) +
    ggplot2::geom_line(ggplot2::aes(linetype = gruppe), linewidth = 0.9, lineend = "round") +
    ggplot2::geom_point(data = slut, size = 2.2) +
    ggplot2::geom_text(
      data = slut,
      ggplot2::aes(y = etiket_y, label = paste0(gruppe, "\n", pct_dk(p50))),
      hjust = 0, nudge_x = 0.4, size = base_size * 0.27, lineheight = 0.95,
      colour = BLAEK_2, family = skrift_sans()
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = ncol, scales = "free_y") +
    scale_colour_dimension(guide = "none") +
    ggplot2::scale_linetype_manual(
      values = rlang::set_names(c("solid", "22", "42", "13", "1343")[seq_along(grupper)], grupper),
      guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      breaks = aar_brud(), labels = \(x) as.character(x),
      expand = ggplot2::expansion(mult = c(0.03, if (ncol == 1) 0.25 else 0.4))
    ) +
    ggplot2::scale_y_continuous(
      labels = etiket_pct(), limits = \(l) c(0, max(10, l[2])),
      expand = ggplot2::expansion(mult = c(0, 0.08))
    ) +
    ggplot2::labs(x = NULL, y = "Median") +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

#' Alternativ tekst til figur_median_grupper(): medianen i det sidste år.
alt_median_grupper <- function(data, indledning) {
  til <- max(data$aar)
  dele <- data |>
    dplyr::filter(aar == til) |>
    dplyr::arrange(match(dimension, DIMENSIONER$dimension)) |>
    dplyr::summarise(
      tekst = paste0(
        etiket("dimension", dplyr::first(dimension)), " i ", til, ": ",
        paste(tolower(gruppe), pct_dk(p50), collapse = ", "), "."
      ),
      .by = dimension
    )
  paste(indledning, paste(dele$tekst, collapse = " "))
}

#' Skub etiketpositioner fra hinanden, så der er mindst `min_afstand`
#' mellem dem (til etiketter ved enden af linjer).
skil_etiketter <- function(y, min_afstand) {
  if (length(y) < 2) return(y)
  o <- order(y)
  ys <- y[o]
  for (i in seq_along(ys)[-1]) {
    if (ys[i] - ys[i - 1] < min_afstand) ys[i] <- ys[i - 1] + min_afstand
  }
  # Flyt gruppen tilbage, så den samlet ligger omkring de oprindelige værdier.
  ys <- ys - (mean(ys) - mean(y[o]))
  ud <- y
  ud[o] <- ys
  ud
}

#' Medianen i to år pr. kategori (fx region), som to punkter forbundet af en
#' linje. Ét panel pr. dimension.
#'
#' @param data Tabel med dimension, kategori (tekst), aar og p50 (to år).
figur_to_aar <- function(data, base_size = 12, ncol = 3) {
  aarene <- sort(unique(data$aar))
  d <- data |>
    dplyr::mutate(
      panel = dimension_faktor(dimension, "navn"),
      kategori = factor(kategori, levels = rev(unique(kategori))),
      tid = factor(aar, levels = aarene)
    )
  linjer <- d |>
    dplyr::summarise(fra = min(p50), til = max(p50), .by = c(panel, dimension, kategori))
  ggplot2::ggplot(d, ggplot2::aes(p50, kategori)) +
    ggplot2::geom_segment(
      data = linjer,
      ggplot2::aes(x = fra, xend = til, y = kategori, yend = kategori),
      colour = LINJE, linewidth = 2.2, lineend = "round"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(fill = dplyr::if_else(tid == aarene[1], PAPIR, FARVER[dimension]), colour = I(FARVER[dimension])),
      shape = 21, size = 3.4, stroke = 1.3
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = ncol, scales = "free_x") +
    ggplot2::scale_x_continuous(labels = etiket_pct(), expand = ggplot2::expansion(mult = 0.12)) +
    ggplot2::labs(x = NULL, y = NULL) +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Alternativ tekst til figur_forandring_grupper(): medianen for hver gruppe.
alt_forandring_grupper <- function(data, indledning) {
  dele <- data |>
    dplyr::arrange(match(dimension, DIMENSIONER$dimension)) |>
    dplyr::summarise(
      tekst = paste0(
        etiket("dimension", dplyr::first(dimension)), ": medianen var ",
        paste0(pp_dk(p50), " for arbejdssteder ", tolower(gruppe), collapse = ", "), "."
      ),
      .by = dimension
    )
  paste(indledning, paste(dele$tekst, collapse = " "))
}

#' Fordelingen af forandringer efter udgangspunkt (rapportens grupper), én
#' række pr. udgangspunkt og ét panel pr. dimension.
#'
#' @param data Tabel med dimension, udgangspunkt (tekst), p10-p90.
figur_forandring_grupper <- function(data, base_size = 12, etiket_bredde = 40,
                                     etiketter = etiket_fortegn(), x_titel = "Ændring i procentpoint",
                                     nul_linje = TRUE) {
  # Rækkerne holdes i datarækkefølgen inden for hvert panel (nøglen indeholder
  # dimensionen, så den samme gruppetekst kan stå i flere paneler).
  d <- data |>
    dplyr::mutate(
      panel = dimension_faktor(dimension, "navn"),
      noegle = paste0(dimension, "|", gruppe),
      noegle = factor(noegle, levels = rev(unique(noegle))),
      farve_lys = FARVER_LYS[dimension],
      farve_mellem = FARVER_MELLEM[dimension]
    )
  ggplot2::ggplot(d, ggplot2::aes(y = noegle)) +
    (if (nul_linje) ggplot2::geom_vline(xintercept = 0, colour = DAEMPET, linewidth = 0.4)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p10, xend = p90, yend = noegle, colour = I(farve_lys)),
      linewidth = 7, lineend = "butt"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = p25, xend = p75, yend = noegle, colour = I(farve_mellem)),
      linewidth = 7, lineend = "butt"
    ) +
    ggplot2::geom_point(ggplot2::aes(x = p50), shape = 124, size = 6, colour = BLAEK) +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(labels = etiketter, breaks = scales::breaks_pretty(n = 7)) +
    ggplot2::scale_y_discrete(labels = \(x) ombryd(sub("^[^|]*[|]", "", x), etiket_bredde)) +
    ggplot2::labs(x = x_titel, y = NULL) +
    tema_barometer(base_size = base_size) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
