# =============================================================================
# placering.R
# Placerer en arbejdsplads i referencegruppens fordeling – én placering pr.
# dimension og aldrig en samlet score.
#
# Kræver: konstanter.R, format.R, referencegruppe.R
# =============================================================================

# Placering i forhold til percentilerne. Intervallet tæller, hvor mange af
# percentilerne (10, 25, 50, 75, 90) værdien er større end eller lig med.
INTERVALLER <- tibble::tribble(
  ~interval, ~overskrift,               ~percentiltekst,
  0L,        "Blandt de 10\u00a0% laveste",  "under 10. percentil",
  1L,        "Lavere end de fleste",    "mellem 10. og 25. percentil",
  2L,        "Lidt under midten",       "mellem 25. percentil og medianen",
  3L,        "Lidt over midten",        "mellem medianen og 75. percentil",
  4L,        "Højere end de fleste",    "mellem 75. og 90. percentil",
  5L,        "Blandt de 10\u00a0% højeste",  "over 90. percentil"
)

#' Interval (0-5) for en værdi i forhold til percentilerne. Vektoriseret.
placer_interval <- function(vaerdi, p10, p25, p50, p75, p90) {
  as.integer((vaerdi >= p10) + (vaerdi >= p25) + (vaerdi >= p50) + (vaerdi >= p75) + (vaerdi >= p90))
}

# Input ---------------------------------------------------------------------------------

#' Tjek de indtastede antal.
#'
#' @return Liste med `fejl` (der forhindrer en beregning) og `advarsler`
#'   (der vises sammen med resultatet).
valider_antal <- function(ansatte, kvinder = NA, seniorer = NA, indvandrere = NA) {
  fejl <- character(0)
  advarsler <- character(0)
  er_heltal <- function(x) is.na(x) || (is.numeric(x) && x >= 0 && abs(x - round(x)) < 1e-9)

  if (is.null(ansatte) || is.na(ansatte)) {
    return(list(fejl = "Angiv antal ansatte.", advarsler = advarsler))
  }
  if (!er_heltal(ansatte) || ansatte < 1) {
    return(list(fejl = "Antal ansatte skal være et helt tal på mindst 1.", advarsler = advarsler))
  }
  grupper <- list(kvinder = kvinder, seniorer = seniorer, indvandrere = indvandrere)
  for (d in names(grupper)) {
    x <- grupper[[d]]
    gruppenavn <- DIMENSIONER$gruppe[DIMENSIONER$dimension == d]
    if (!er_heltal(x)) {
      fejl <- c(fejl, paste0("Antal ", gruppenavn, " skal være et helt tal på 0 eller derover."))
    } else if (!is.na(x) && x > ansatte) {
      fejl <- c(fejl, paste0("Antal ", gruppenavn, " kan ikke være større end antal ansatte."))
    }
  }
  if (ansatte < MIN_ANSATTE) {
    advarsler <- c(advarsler, paste0(
      "Arbejdspladsen har under ", MIN_ANSATTE, " ansatte og ligger derfor uden for ",
      "barometerets grundlag, som kun omfatter arbejdssteder med mindst ", MIN_ANSATTE,
      " ansatte. Sammenligningen med de mindste arbejdssteder i grundlaget (50–99 ansatte) ",
      "er kun vejledende, fordi andele svinger meget på små arbejdspladser."
    ))
  }
  list(fejl = fejl, advarsler = advarsler)
}

#' Andele ud fra antal. Dimensioner uden antal får NA.
beregn_andele <- function(ansatte, kvinder = NA, seniorer = NA, indvandrere = NA) {
  antal <- c(kvinder = kvinder, seniorer = seniorer, indvandrere = indvandrere)
  tibble::tibble(
    dimension = DIMENSIONER$dimension,
    antal = as.numeric(antal[DIMENSIONER$dimension]),
    andel = 100 * antal / ansatte
  )
}

#' Den ønskede gruppe for en arbejdsplads. Under 50 ansatte sammenlignes med
#' den mindste størrelseskategori (vejledende).
oensket_gruppe <- function(branche, sektor, region, ansatte) {
  stoerrelse <- stoerrelse_kategori(max(ansatte, MIN_ANSATTE))
  list(branche = branche, stoerrelse = stoerrelse, sektor = sektor, region = region)
}

# Niveau --------------------------------------------------------------------------------

#' Placér en arbejdsplads i referencegruppens fordeling for ét år.
#'
#' @param referencetal Tabellen fra laes_referencetal().
#' @param aar Året, der sammenlignes med.
#' @param valg Den ønskede gruppe (se oensket_gruppe()).
#' @param andele Tabel fra beregn_andele().
#' @return Én række pr. dimension med tal, placering og tekster.
beregn_placering <- function(referencetal, aar, valg, andele) {
  ref <- referencetal |>
    dplyr::filter(aar == !!aar) |>
    find_referencegruppe(valg)

  andele |>
    dplyr::left_join(ref, by = "dimension") |>
    dplyr::left_join(DIMENSIONER, by = "dimension") |>
    dplyr::left_join(GRAENSE_BETEGNELSER, by = "dimension") |>
    dplyr::mutate(
      interval = placer_interval(andel, p10, p25, p50, p75, p90),
      under_graense = andel < graense_lav,
      over_graense = andel > graense_hoej
    ) |>
    dplyr::left_join(INTERVALLER, by = "interval") |>
    dplyr::mutate(
      gruppe_tekst = purrr::pmap_chr(
        list(branche, stoerrelse, sektor, region),
        \(b, z, s, r) if (is.na(b)) NA_character_ else beskriv_gruppe(b, z, s, r)
      ),
      dimension = factor(dimension, levels = DIMENSIONER$dimension)
    ) |>
    dplyr::arrange(dimension) |>
    dplyr::mutate(dimension = as.character(dimension))
}

#' Andel af arbejdssteder i ord, fx "11 % af arbejdsstederne".
andel_arbejdssteder_tekst <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x == 0 ~ "ingen af arbejdsstederne",
    x == 100 ~ "alle arbejdsstederne",
    .default = paste(pct_dk(x), "af arbejdsstederne")
  )
}

#' Forklaring i ord for én dimension (én række fra beregn_placering()).
placeringstekst <- function(rk) {
  if (is.na(rk$andel)) {
    return(paste0("Indtast antal ", rk$gruppe, " for at se placeringen."))
  }
  if (is.na(rk$p50)) {
    return("Der er ingen offentliggjorte referencetal for denne dimension.")
  }
  hoved <- paste0(
    "Jeres ", rk$ental, " er ", pct_dk(rk$andel), ". ",
    "Det ligger ", rk$percentiltekst, " blandt ", rk$gruppe_tekst, ". ",
    "Medianen er ", pct_dk(rk$p50), ", og den midterste halvdel af arbejdsstederne ",
    "ligger mellem ", pct_dk(rk$p25), " og ", pct_dk(rk$p75), "."
  )

  # Rapportens grænser: den nedre altid, den øvre for køn og når I er over den.
  vis_hoej <- rk$dimension == "kvinder" || isTRUE(rk$over_graense)
  graense <- paste0(
    "Rapporten kalder arbejdspladser med ", rk$lav_tekst, " for ", rk$lav_betegnelse,
    if (vis_hoej) paste0(" og arbejdspladser med ", rk$hoej_tekst, " for ", rk$hoej_betegnelse),
    ". "
  )
  andele <- c(rk$andel_lav, if (vis_hoej) rk$andel_hoej)
  graense <- if (anyNA(andele)) {
    paste0(graense, "Hvor mange af dem der er i referencegruppen, kan ikke vises, fordi der er for få.")
  } else if (vis_hoej) {
    paste0(
      graense, "I referencegruppen gælder det henholdsvis ",
      sub(" af arbejdsstederne$", "", andel_arbejdssteder_tekst(rk$andel_lav)), " og ",
      andel_arbejdssteder_tekst(rk$andel_hoej), "."
    )
  } else {
    paste0(graense, "Det gælder ", andel_arbejdssteder_tekst(rk$andel_lav), " i referencegruppen.")
  }
  jer <- if (isTRUE(rk$under_graense)) {
    paste0(" Jeres arbejdsplads er under grænsen (", rk$lav_tekst, ").")
  } else if (isTRUE(rk$over_graense)) {
    paste0(" Jeres arbejdsplads er over grænsen (", rk$hoej_tekst, ").")
  } else {
    ""
  }
  paste0(hoved, " ", graense, jer)
}

#' Besked, hvis referencegruppen er bredere end ønsket (eller NA).
udvidelsesbesked <- function(placering) {
  udvidede <- placering |> dplyr::filter(!is.na(udvidet), udvidet)
  if (nrow(udvidede) == 0) return(NA_character_)
  # Gruppen er den samme for alle dimensioner, når antallet er det samme;
  # ellers nævnes hver dimension.
  grupper <- unique(udvidede$gruppe_tekst)
  if (length(grupper) == 1) {
    paste0(
      "Der er for få arbejdssteder til at vise tal for præcis jeres gruppe. ",
      "Sammenligningen bruger i stedet ", grupper, " (", navngiv_udvidelse(udvidede$udvidede_variable[1]),
      " er lagt sammen)."
    )
  } else {
    dele <- paste0(udvidede$navn, ": ", udvidede$gruppe_tekst)
    paste0(
      "Der er for få arbejdssteder til at vise tal for præcis jeres gruppe. ",
      "Sammenligningen bruger i stedet bredere grupper. ", paste(dele, collapse = ". "), "."
    )
  }
}

# Forandring -----------------------------------------------------------------------------

#' Placér en arbejdsplads' forandring i fordelingen af forandringer.
#'
#' @param forandring Tabellen fra laes_forandring().
#' @param aar_fra,aar_til Perioden.
#' @param valg_start Den ønskede gruppe i startåret.
#' @param andele_start,andele_slut Tabeller fra beregn_andele().
beregn_forandringsplacering <- function(forandring, aar_fra, aar_til, valg_start,
                                        andele_start, andele_slut) {
  periode <- forandring |>
    dplyr::filter(aar_fra == !!aar_fra, aar_til == !!aar_til)

  ref <- periode |>
    dplyr::filter(udgangspunkt == !!ALLE) |>
    find_referencegruppe(valg_start)

  start <- andele_start |> dplyr::select(dimension, andel_start = andel)
  slut <- andele_slut |> dplyr::select(dimension, andel_slut = andel)

  udgang <- start |>
    dplyr::left_join(DIMENSIONER |> dplyr::select(dimension, graense_lav, graense_hoej), by = "dimension") |>
    dplyr::mutate(udgangspunkt = dplyr::case_when(
      andel_start < graense_lav ~ "lav",
      andel_start > graense_hoej ~ "hoej",
      .default = "mellem"
    )) |>
    dplyr::select(dimension, udgangspunkt)

  # Hele landet for arbejdssteder med samme udgangspunkt (rapportens grupper).
  samme_udgangspunkt <- periode |>
    hele_landet() |>
    dplyr::semi_join(udgang, by = c("dimension", "udgangspunkt")) |>
    dplyr::select(dimension, udgangspunkt,
                  udg_n = n_arbejdssteder, udg_p50 = p50,
                  udg_steget = andel_steget, udg_faldet = andel_faldet)

  start |>
    dplyr::left_join(slut, by = "dimension") |>
    dplyr::mutate(forandring = andel_slut - andel_start) |>
    dplyr::left_join(ref, by = "dimension") |>
    dplyr::left_join(udgang, by = "dimension", suffix = c("", "_jer")) |>
    dplyr::left_join(samme_udgangspunkt, by = c("dimension", "udgangspunkt_jer" = "udgangspunkt")) |>
    dplyr::left_join(DIMENSIONER, by = "dimension") |>
    dplyr::left_join(GRAENSE_BETEGNELSER, by = "dimension") |>
    dplyr::mutate(interval = placer_interval(forandring, p10, p25, p50, p75, p90)) |>
    dplyr::left_join(INTERVALLER, by = "interval") |>
    dplyr::mutate(
      gruppe_tekst = purrr::pmap_chr(
        list(branche, stoerrelse, sektor, region),
        \(b, z, s, r) if (is.na(b)) NA_character_ else beskriv_gruppe(b, z, s, r)
      ),
      dimension = factor(dimension, levels = DIMENSIONER$dimension)
    ) |>
    dplyr::arrange(dimension) |>
    dplyr::mutate(dimension = as.character(dimension))
}

#' Forklaring i ord for én dimensions forandring.
forandringstekst <- function(rk, aar_fra, aar_til) {
  if (is.na(rk$forandring)) {
    return(paste0("Indtast antal ", rk$gruppe, " i begge år for at se udviklingen."))
  }
  if (is.na(rk$p50)) {
    return("Der er ingen offentliggjorte tal for denne periode og gruppe.")
  }
  retning <- if (abs(rk$forandring) < 0.05) {
    "er uændret"
  } else if (rk$forandring > 0) {
    paste0("er steget ", pp_dk(rk$forandring, fortegn = FALSE))
  } else {
    paste0("er faldet ", pp_dk(-rk$forandring, fortegn = FALSE))
  }
  hoved <- paste0(
    "Jeres ", rk$ental, " ", retning, " fra ", aar_fra, " til ", aar_til, ". ",
    "Det ligger ", rk$percentiltekst, " blandt ", rk$gruppe_tekst, " i ", aar_fra, ". ",
    "Medianen er ", pp_dk(rk$p50), "."
  )
  ekstra <- if (!is.na(rk$udg_steget) && rk$udgangspunkt_jer == "lav") {
    paste0(
      " Blandt alle ", rk$lav_betegnelse, " (", rk$lav_tekst, ") i ", aar_fra,
      " øgede ", pct_dk(rk$udg_steget), " af dem andelen med mindst ",
      tal_dk(FORANDRING_GRAENSE_PP), " procentpoint frem til ", aar_til, "."
    )
  } else if (!is.na(rk$udg_faldet) && rk$udgangspunkt_jer == "hoej") {
    paste0(
      " Blandt alle ", rk$hoej_betegnelse, " (", rk$hoej_tekst, ") i ", aar_fra,
      " mindskede ", pct_dk(rk$udg_faldet), " af dem andelen med mindst ",
      tal_dk(FORANDRING_GRAENSE_PP), " procentpoint frem til ", aar_til, "."
    )
  } else {
    ""
  }
  paste0(hoved, ekstra)
}
