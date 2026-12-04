# =============================================================================
# aggregering.R
# Fra arbejdssteder pr. år til de aggregerede referencetal.
#
# Bruges af både R/00_syntetiske_data.R (på en almindelig data frame) og
# R/01_aggreger_dst.R (på en databasetabel i DuckDB via dbplyr). Koden er derfor
# skrevet, så den kan oversættes til SQL: kun dplyr/tidyr-verber og funktioner,
# som dbplyr kan oversætte, og ingen joins med lokale tabeller.
#
# Input (én række pr. arbejdssted og år):
#   arbejdssted_id, aar, branche, sektor, region,
#   antal_ansatte, antal_kvinder, antal_seniorer, antal_indvandrere
#
# Kræver: konstanter.R
# =============================================================================

#' Andele i lang form: én række pr. arbejdssted, år og dimension.
#'
#' Kun arbejdssteder med mindst `min_ansatte` ansatte i året indgår.
#' Andele er i procent (0-100).
andele_lang <- function(arbejdssted_aar, min_ansatte = MIN_ANSATTE) {
  arbejdssted_aar |>
    dplyr::filter(antal_ansatte >= !!min_ansatte) |>
    dplyr::mutate(stoerrelse = !!stoerrelse_udtryk(antal_ansatte)) |>
    tidyr::pivot_longer(
      cols = c(antal_kvinder, antal_seniorer, antal_indvandrere),
      names_to = "dimension",
      names_prefix = "antal_",
      values_to = "antal"
    ) |>
    dplyr::mutate(
      andel = round(100.0 * antal / antal_ansatte, 8),
      graense_lav = !!graense_udtryk("graense_lav"),
      graense_hoej = !!graense_udtryk("graense_hoej")
    ) |>
    dplyr::select(
      arbejdssted_id, aar, dimension, branche, stoerrelse, sektor, region,
      andel, graense_lav, graense_hoej
    )
}

#' Forandringer i lang form: én række pr. arbejdssted, periode og dimension.
#'
#' Et arbejdssted indgår i perioden `aar_fra`-`aar_til`, hvis det havde mindst
#' `MIN_ANSATTE` ansatte i startåret og stadig fandtes med mindst
#' `MIN_ANSATTE_SLUT` ansatte i slutåret. Grupperingen (branche, størrelse,
#' sektor, region) og udgangspunktet er fra startåret.
forandringer_lang <- function(arbejdssted_aar, horisonter = HORISONTER) {
  start <- arbejdssted_aar |>
    dplyr::filter(antal_ansatte >= !!MIN_ANSATTE) |>
    dplyr::mutate(stoerrelse = !!stoerrelse_udtryk(antal_ansatte))

  slut <- arbejdssted_aar |>
    dplyr::filter(antal_ansatte >= !!MIN_ANSATTE_SLUT) |>
    dplyr::select(
      arbejdssted_id,
      aar_til = aar,
      slut_ansatte = antal_ansatte,
      slut_kvinder = antal_kvinder,
      slut_seniorer = antal_seniorer,
      slut_indvandrere = antal_indvandrere
    )

  par <- purrr::map(horisonter, \(h) {
    start |>
      dplyr::mutate(aar_fra = aar, aar_til = aar + !!as.integer(h)) |>
      dplyr::filter(aar_til <= !!AAR_TIL) |>
      dplyr::inner_join(slut, by = c("arbejdssted_id", "aar_til"))
  }) |>
    purrr::reduce(dplyr::union_all)

  purrr::map(DIMENSIONER$dimension, \(d) {
    start_antal <- rlang::sym(paste0("antal_", d))
    slut_antal <- rlang::sym(paste0("slut_", d))
    par |>
      dplyr::transmute(
        arbejdssted_id, aar_fra, aar_til, branche, stoerrelse, sektor, region,
        dimension = !!d,
        andel_start = round(100.0 * !!start_antal / antal_ansatte, 8),
        andel_slut = round(100.0 * !!slut_antal / slut_ansatte, 8)
      )
  }) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::mutate(
      forandring = round(andel_slut - andel_start, 8),
      graense_lav = !!graense_udtryk("graense_lav"),
      graense_hoej = !!graense_udtryk("graense_hoej"),
      udgangspunkt = dplyr::case_when(
        andel_start < graense_lav ~ "lav",
        andel_start > graense_hoej ~ "hoej",
        .default = "mellem"
      )
    )
}

#' Udtryk for startplaceringen af en percentils vindue.
#'
#' Percentilen ligger på position 1 + (n - 1) * p (som `quantile(type = 7)`).
#' Vinduet er de `vindue` rangpladser, der ligger tættest omkring positionen,
#' skubbet ind, så det ligger helt inden for 1..n.
percentil_start_udtryk <- function(p, vindue) {
  halv <- (vindue - 1L) %/% 2L
  p <- as.integer(p)
  # Nærmeste rangplads til 1 + (n - 1) * p / 100, regnet i hele tal, så
  # resultatet er det samme i R og i SQL: floor((100 + (n - 1) * p + 50) / 100).
  rlang::expr(
    pmin(
      pmax(floor((150L + (n_celle - 1L) * !!p) / 100L) - !!halv, 1L, na.rm = TRUE),
      n_celle - !!(vindue - 1L),
      na.rm = TRUE
    )
  )
}

#' Aggreger ét niveau: hold `holdt` fast og læg de øvrige grupperinger sammen.
#'
#' @param data Lang tabel (data frame eller dbplyr-tabel).
#' @param holdt Grupperingsvariable, der holdes fast.
#' @param noegler Øvrige nøgler (fx aar og dimension).
#' @param vaerdi Navnet på den kolonne, der beskrives (andel eller forandring).
#' @param taellinger Navngiven liste af betingelser; for hver tælles antallet
#'   af arbejdssteder, der opfylder betingelsen.
#' @param vindue Antal arbejdssteder i hver percentils gennemsnit.
aggreger_niveau <- function(data, holdt, noegler, vaerdi, taellinger, vindue) {
  sammenlagt <- setdiff(GRUPPERINGER, holdt)
  konstante <- rlang::set_names(rep(list(ALLE), length(sammenlagt)), sammenlagt)
  vaerdi_sym <- rlang::sym(vaerdi)

  # Trin 1 (pr. række, uden gruppering): startplads for hver percentils vindue.
  starter <- rlang::set_names(
    purrr::map(PERCENTILER, \(p) percentil_start_udtryk(p, vindue)),
    paste0("s_p", PERCENTILER)
  )
  # Trin 2 (pr. række): værdien, hvis rækken ligger i percentilens vindue.
  i_vindue <- rlang::set_names(
    purrr::map(PERCENTILER, \(p) {
      s <- rlang::sym(paste0("s_p", p))
      rlang::expr(dplyr::if_else(rang >= !!s & rang < !!s + !!vindue, !!vaerdi_sym, NA_real_))
    }),
    paste0("v_p", PERCENTILER)
  )
  # Trin 3 (pr. række): 1, hvis rækken opfylder betingelsen, ellers 0.
  indikatorer <- rlang::set_names(
    purrr::map(taellinger, \(betingelse) rlang::expr(dplyr::if_else(!!betingelse, 1L, 0L))),
    paste0("i_", names(taellinger))
  )
  # Trin 4 (pr. celle): gennemsnit og summer.
  percentiler <- rlang::set_names(
    purrr::map(PERCENTILER, \(p) rlang::expr(mean(!!rlang::sym(paste0("v_p", p)), na.rm = TRUE))),
    paste0("p", PERCENTILER)
  )
  summer <- rlang::set_names(
    purrr::map(names(taellinger), \(n) rlang::expr(sum(!!rlang::sym(paste0("i_", n)), na.rm = TRUE))),
    names(taellinger)
  )

  celle <- c(noegler, GRUPPERINGER)
  data |>
    dplyr::mutate(!!!konstante) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(celle))) |>
    dplyr::mutate(
      n_celle = dplyr::n(),
      rang = dplyr::row_number(!!vaerdi_sym)
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(!!!starter) |>
    dplyr::mutate(!!!i_vindue, !!!indikatorer) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(celle))) |>
    dplyr::summarise(
      n_arbejdssteder = dplyr::n(),
      gennemsnit = mean(!!vaerdi_sym, na.rm = TRUE),
      !!!percentiler,
      !!!summer,
      .groups = "drop"
    ) |>
    dplyr::mutate(niveau = !!niveau_navn(holdt))
}

#' Aggreger alle niveauer og saml dem i én tabel.
aggreger_kube <- function(data, noegler, vaerdi, taellinger,
                          saet = grupperingssaet(),
                          vindue = DISKRETION$percentil_vindue) {
  purrr::map(saet, \(holdt) {
    aggreger_niveau(data, holdt, noegler, vaerdi, taellinger, vindue) |>
      dplyr::collect()
  }) |>
    purrr::list_rbind()
}

#' Andel af arbejdssteder (i procent) med regel om små celler.
#'
#' Andelen skjules (NA), hvis enten tælleren eller resten er mellem 1 og
#' `min_celle - 1` arbejdssteder.
andel_med_diskretion <- function(k, n, min_celle) {
  rest <- n - k
  skjul <- (k > 0 & k < min_celle) | (rest > 0 & rest < min_celle)
  dplyr::if_else(skjul, NA_real_, round(100 * k / n))
}

#' Diskretionering af en aggregeret tabel.
#'
#' Fjerner celler med for få arbejdssteder, omsætter tællinger til andele med
#' reglen om små celler, afrunder og returnerer både tabellen og en log.
diskretioner <- function(agg, tabel, periode_noegler, taellinger, regler = DISKRETION) {
  agg <- agg |>
    dplyr::mutate(offentliggoeres = n_arbejdssteder >= regler$min_arbejdssteder)

  offentlig <- agg |>
    dplyr::filter(offentliggoeres) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(names(taellinger)),
        \(k) andel_med_diskretion(k, n_arbejdssteder, regler$min_celle)
      )
    )

  skjulte <- offentlig |>
    dplyr::mutate(skjulte = rowSums(is.na(dplyr::pick(dplyr::all_of(names(taellinger)))))) |>
    dplyr::summarise(
      andele_skjult = sum(skjulte),
      .by = dplyr::all_of(c("niveau", periode_noegler))
    )

  log <- agg |>
    dplyr::summarise(
      celler_i_alt = dplyr::n(),
      celler_offentliggjort = sum(offentliggoeres),
      celler_fjernet = sum(!offentliggoeres),
      .by = dplyr::all_of(c("niveau", periode_noegler))
    ) |>
    dplyr::left_join(skjulte, by = c("niveau", periode_noegler)) |>
    dplyr::mutate(
      andele_skjult = dplyr::coalesce(andele_skjult, 0),
      tabel = tabel,
      .before = 1
    )

  offentlig <- offentlig |>
    dplyr::mutate(
      n_arbejdssteder = as.integer(
        regler$afrunding_antal * round(n_arbejdssteder / regler$afrunding_antal)
      ),
      dplyr::across(dplyr::all_of(c("gennemsnit", paste0("p", PERCENTILER))), \(x) round(x, 1))
    ) |>
    dplyr::rename_with(\(x) sub("^n_", "andel_", x), dplyr::all_of(names(taellinger))) |>
    dplyr::select(-offentliggoeres, -niveau)

  # Fjernede celler med deres faktiske antal. Kun til intern dokumentation i
  # Forskermaskinen; må ikke hjemtages.
  fjernede <- agg |>
    dplyr::filter(!offentliggoeres) |>
    dplyr::select(dplyr::any_of(c(periode_noegler, "udgangspunkt", GRUPPERINGER)),
                  niveau, n_arbejdssteder) |>
    dplyr::mutate(tabel = tabel, .before = 1)

  list(tabel = offentlig, log = log, fjernede = fjernede)
}

#' Beregn hele eksporten ud fra arbejdssteder pr. år.
#'
#' @param arbejdssted_aar Data frame eller dbplyr-tabel (se øverst i filen).
#' @return Liste med `referencetal`, `forandring` og `diskretionering`.
byg_eksport <- function(arbejdssted_aar, regler = DISKRETION, horisonter = HORISONTER) {
  # Niveauer -------------------------------------------------------------------
  niveau_taellinger <- list(
    n_lav = rlang::expr(andel < graense_lav),
    n_hoej = rlang::expr(andel > graense_hoej)
  )
  niveau_agg <- arbejdssted_aar |>
    andele_lang() |>
    aggreger_kube(
      noegler = c("aar", "dimension"),
      vaerdi = "andel",
      taellinger = niveau_taellinger,
      vindue = regler$percentil_vindue
    )
  niveau <- diskretioner(
    niveau_agg,
    tabel = "referencetal",
    periode_noegler = c("aar", "dimension"),
    taellinger = niveau_taellinger,
    regler = regler
  )

  # Forandringer ------------------------------------------------------------------
  forandring_taellinger <- list(
    n_steget = rlang::expr(forandring >= !!FORANDRING_GRAENSE_PP),
    n_faldet = rlang::expr(forandring <= !!(-FORANDRING_GRAENSE_PP))
  )
  forandring_data <- forandringer_lang(arbejdssted_aar, horisonter)
  noegler_f <- c("aar_fra", "aar_til", "dimension", "udgangspunkt")

  # Alle udgangspunkter samlet: alle 16 niveauer.
  agg_alle <- forandring_data |>
    dplyr::mutate(udgangspunkt = !!ALLE) |>
    aggreger_kube(noegler_f, "forandring", forandring_taellinger,
                  vindue = regler$percentil_vindue)
  # Pr. udgangspunkt: hele landet og én grupperingsvariabel ad gangen.
  enkle_saet <- purrr::keep(grupperingssaet(), \(s) length(s) <= 1L)
  agg_udgangspunkt <- forandring_data |>
    aggreger_kube(noegler_f, "forandring", forandring_taellinger,
                  saet = enkle_saet, vindue = regler$percentil_vindue)

  forandring <- diskretioner(
    dplyr::bind_rows(agg_alle, agg_udgangspunkt),
    tabel = "forandring",
    periode_noegler = c("aar_fra", "aar_til", "dimension", "udgangspunkt"),
    taellinger = forandring_taellinger,
    regler = regler
  )

  list(
    referencetal = niveau$tabel |> sorter_referencetal(),
    forandring = forandring$tabel |> sorter_forandring(),
    # Kun til intern dokumentation (skrives ikke af skriv_eksport()).
    fjernede_celler = dplyr::bind_rows(niveau$fjernede, forandring$fjernede),
    diskretionering = dplyr::bind_rows(
      niveau$log |> dplyr::mutate(periode = as.character(aar)),
      forandring$log |> dplyr::mutate(periode = paste0(aar_fra, "-", aar_til))
    ) |>
      dplyr::select(tabel, periode, dimension, udgangspunkt, niveau,
                    celler_i_alt, celler_offentliggjort, celler_fjernet, andele_skjult) |>
      dplyr::mutate(udgangspunkt = dplyr::coalesce(udgangspunkt, ALLE)) |>
      dplyr::arrange(tabel, periode, dimension, udgangspunkt, niveau)
  )
}
