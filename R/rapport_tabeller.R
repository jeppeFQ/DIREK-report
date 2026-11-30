# =============================================================================
# rapport_tabeller.R
# Rapportens tabeller som gt-tabeller med forklaringer, når man holder musen
# over (eller tabber til) et tal.
#
#   rapporttabel("4.1", titel = "...")
#
# Tallene kommer fra rapporten/tabeller/tabel-<nr>.csv (udtrukket fra
# Word-filen; bilag B fra kontrolmodellerne i rapporten/data).
# Forklaringerne vises af assets/forklaring.js (elementer med data-tip).
#
# Kræver: konstanter.R, format.R, tema.R, rapport.R
# =============================================================================

laes_tabel_csv <- function(nr) {
  fil <- file.path(RAPPORT_TABELLER, paste0("tabel-", tolower(gsub("\\.", "-", nr)), ".csv"))
  readr::read_csv(fil, col_types = readr::cols(.default = readr::col_character()),
                  na = character(), progress = FALSE)
}

#' Tekst med forklaring, der vises ved mus eller tastatur.
forklaring <- function(indhold, tip) {
  ifelse(
    is.na(tip) | tip == "", indhold,
    paste0('<span class="tip" tabindex="0" data-tip="', htmltools::htmlEscape(tip, attribute = TRUE),
           '">', indhold, "</span>")
  )
}

#' Et tal med dansk decimalkomma og rigtigt minus fra tekst som "-0.6".
tal_fra_tekst <- function(x, decimaler = 1) tal_dk(as.numeric(x), decimaler)

#' Fælles udseende for alle rapportens gt-tabeller.
gt_stil <- function(g) {
  g |>
    gt::tab_options(
      table.width = gt::pct(100),
      table.font.names = c("Schibsted Grotesk", "system-ui", "sans-serif"),
      table.font.size = gt::px(14),
      table.font.color = BLAEK,
      table.background.color = PAPIR,
      table.border.top.style = "hidden",
      table.border.bottom.style = "hidden",
      heading.border.bottom.style = "hidden",
      column_labels.border.top.style = "hidden",
      column_labels.border.bottom.color = BLAEK,
      column_labels.border.bottom.width = gt::px(1.5),
      column_labels.font.weight = "600",
      column_labels.padding = gt::px(6),
      column_labels.vlines.style = "none",
      row_group.font.weight = "600",
      row_group.background.color = FLADE,
      row_group.border.top.color = LINJE,
      row_group.border.bottom.color = LINJE,
      row_group.padding = gt::px(6),
      table_body.hlines.color = LINJE,
      table_body.border.top.color = BLAEK,
      table_body.border.bottom.color = BLAEK,
      table_body.border.bottom.width = gt::px(1.5),
      stub.border.style = "none",
      data_row.padding = gt::px(5),
      quarto.disable_processing = TRUE
    )
}

#' Tabel med nummer og titel, en ramme der kan rulle vandret og et id, som
#' tekstens links peger på.
tabel_html <- function(nr, titel, g, klasse = NULL) {
  htmltools::tags$figure(
    id = nr_id(nr, "tabel"),
    class = paste(c("rapporttabel-figur", klasse), collapse = " "),
    htmltools::tags$figcaption(paste0("Tabel ", nr, ": ", titel)),
    htmltools::div(class = "tabel-ramme", tabindex = "0", role = "region",
                   `aria-label` = paste0("Tabel ", nr, ": ", titel), g)
  )
}

# Beskrivende tabeller --------------------------------------------------------------------

tabel_2_1 <- function(nr, titel) {
  d <- laes_tabel_csv(nr) |>
    dplyr::mutate(
      definition = paste0(definition, dplyr::if_else(maaling == "", "", paste0(
        '<span class="celle-note">', maaling, "</span>")))
    ) |>
    dplyr::select(trin, navn, definition, formaal)
  g <- gt::gt(d, id = paste0("gt-", nr_id(nr, "tabel"))) |>
    gt::cols_label(trin = "Trin", navn = "Variable", definition = "Definition og operationalisering",
                   formaal = "Hvad trinnet viser") |>
    gt::fmt_passthrough(columns = definition, escape = FALSE) |>
    gt::tab_style(gt::cell_text(weight = 600, whitespace = "nowrap"), gt::cells_body(columns = trin)) |>
    gt::tab_style(gt::cell_text(weight = 500), gt::cells_body(columns = navn)) |>
    gt::cols_width(trin ~ gt::pct(10), navn ~ gt::pct(20), definition ~ gt::pct(37), formaal ~ gt::pct(33)) |>
    gt::tab_style(gt::cell_text(v_align = "top"), gt::cells_body()) |>
    gt_stil()
  tabel_html(nr, titel, g, "tabel-tekst")
}

tabel_2_2 <- function(nr, titel) {
  d <- laes_tabel_csv(nr) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), \(x) dplyr::if_else(x %in% c("", "–"), "–", x)))
  g <- gt::gt(d, id = paste0("gt-", nr_id(nr, "tabel"))) |>
    gt::cols_label(
      variabel = "Variabel", beskrivelse = "Beskrivelse", operationalisering = "Operationalisering",
      over_tid = gt::html(forklaring("Over tid", "Forandring på den samme arbejdsplads (within)")),
      mellem = gt::html(forklaring("Mellem", "Forskelle mellem arbejdspladser (between)"))
    ) |>
    gt::tab_style(gt::cell_text(weight = 600), gt::cells_body(columns = variabel)) |>
    gt::tab_style(gt::cell_text(v_align = "top"), gt::cells_body()) |>
    gt::tab_style(gt::cell_text(color = DAEMPET), gt::cells_body(columns = c(over_tid, mellem), rows = over_tid == "–")) |>
    gt::cols_width(variabel ~ gt::px(150), beskrivelse ~ gt::px(190), operationalisering ~ gt::px(240),
                   over_tid ~ gt::px(210), mellem ~ gt::px(210)) |>
    gt_stil() |>
    gt::tab_options(table.width = gt::pct(100))
  tabel_html(nr, titel, g, "tabel-tekst tabel-bred")
}

tabel_3_1 <- function(nr, titel) {
  d <- laes_tabel_csv(nr) |>
    dplyr::mutate(
      a12 = as.numeric(aar_2012), a22 = as.numeric(aar_2022),
      tip = paste0(kommune, ": ", a12, " % af de store arbejdspladser lå i kommunen i 2012 og ",
                   a22, " % i 2022."),
      kommune = forklaring(kommune, tip),
      aar_2012 = pct_dk(a12), aar_2022 = pct_dk(a22)
    ) |>
    dplyr::select(kommune, aar_2012, aar_2022)
  g <- gt::gt(d, id = paste0("gt-", nr_id(nr, "tabel"))) |>
    gt::cols_label(kommune = "Kommune", aar_2012 = "2012", aar_2022 = "2022") |>
    gt::fmt_passthrough(columns = kommune, escape = FALSE) |>
    gt::cols_align("right", c(aar_2012, aar_2022)) |>
    gt::tab_spanner("Andel af de store arbejdspladser", c(aar_2012, aar_2022)) |>
    gt_stil() |>
    identity()
  tabel_html(nr, titel, g, "tabel-smal")
}

tabel_3_2 <- function(nr, titel) {
  d <- laes_tabel_csv(nr) |>
    dplyr::mutate(panel = sub("^Panel [AB]: ", "", panel), panel = stort_begyndelsesbogstav(panel))
  hjaelp <- c(
    gns = "Gennemsnittet på tværs af arbejdspladserne",
    median = "Den midterste arbejdsplads: halvdelen ligger under, halvdelen over",
    sd = "Standardafvigelse: hvor meget arbejdspladserne typisk afviger fra gennemsnittet",
    minmax = "Den laveste og den højeste værdi blandt arbejdspladserne"
  )
  lab <- \(tekst, k) gt::html(forklaring(tekst, hjaelp[[k]]))
  g <- gt::gt(d, groupname_col = "panel", rowname_col = "variabel", id = paste0("gt-", nr_id(nr, "tabel"))) |>
    gt::tab_style(gt::cell_text(whitespace = "nowrap"), gt::cells_stub()) |>
    gt::tab_spanner("2012", dplyr::ends_with("_2012")) |>
    gt::tab_spanner("2022", dplyr::ends_with("_2022")) |>
    gt::cols_label(
      gns_2012 = lab("Gennemsnit", "gns"), median_2012 = lab("Median", "median"),
      sd_2012 = lab("SD", "sd"), minmax_2012 = lab("Min–max", "minmax"),
      gns_2022 = lab("Gennemsnit", "gns"), median_2022 = lab("Median", "median"),
      sd_2022 = lab("SD", "sd"), minmax_2022 = lab("Min–max", "minmax")
    ) |>
    gt::cols_align("right", -c(variabel)) |>
    gt::tab_style(gt::cell_borders(sides = "left", color = LINJE, weight = gt::px(1)),
                  list(gt::cells_body(columns = gns_2022), gt::cells_column_labels(columns = gns_2022))) |>
    gt::tab_style(gt::cell_text(color = DAEMPET), gt::cells_body(columns = dplyr::ends_with("_2012"),
                                                                rows = gns_2012 == "–")) |>
    gt_stil() |>
    gt::opt_css(paste0("#gt-", nr_id(nr, "tabel"), " td { white-space: nowrap; }"))
  tabel_html(nr, titel, g, "tabel-bred")
}

# Regressionstabeller ---------------------------------------------------------------------

# Den afhængige variabel i hver tabel (bestemt form).
AFHAENGIG <- c(
  "4.1" = "kvindeandelen", "4.2" = "kvindeandelen", "5.1" = "andelen af mænd",
  "6.1" = "seniorandelen", "6.2" = "seniorandelen", "7.1" = "indvandrerandelen", "7.2" = "indvandrerandelen",
  "B.1" = "kvindeandelen", "B.2" = "andelen af mænd", "B.3" = "seniorandelen", "B.4" = "indvandrerandelen"
)

# De forklarende variable i bestemt form (til forklaringerne).
FORKLARENDE <- c(
  "Størrelse" = "arbejdspladsens størrelse", "Størrelse (log)" = "arbejdspladsens størrelse",
  "Anciennitet" = "den gennemsnitlige anciennitet", "Bijob-andel" = "andelen af bijob",
  "Personaleomsætning" = "personaleomsætningen", "Indvandrerandel" = "andelen af indvandrere og efterkommere",
  "Seniorandel" = "andelen af seniorer", "Kvindeandel" = "andelen af kvinder"
)

STATISTIK_FORKLARING <- c(
  "Spredning mellem arbejdspladser (SD)" = "Hvor meget arbejdspladserne afviger fra hinanden, når der er taget højde for variablene i modellen (standardafvigelse i procentpoint).",
  "Spredning over tid (SD)" = "Hvor meget den samme arbejdsplads svinger fra år til år (standardafvigelse i procentpoint).",
  "Antal arbejdsplads-år" = "Antal observationer: én arbejdsplads i ét år.",
  "ICC" = "Den del af den resterende variation, der ligger mellem arbejdspladser (0–1). Tæt på 1 betyder, at arbejdspladserne er stabile, men forskellige.",
  "RMSE" = "Den gennemsnitlige afstand mellem modellens forudsigelse og den faktiske andel (procentpoint).",
  "Kontrol for branche" = "Ja betyder, at modellen tager højde for forskelle mellem brancher.",
  "Kontrol for region" = "Ja betyder, at modellen tager højde for forskelle mellem regioner.",
  "Kontrol for kommunetype" = "Ja betyder, at modellen tager højde for forskelle mellem kommunetyper."
)

sikkerhed <- function(stjerner) {
  dplyr::case_when(
    stjerner == "***" ~ "Statistisk sikker (p < 0,001).",
    stjerner == "**" ~ "Statistisk sikker (p < 0,01).",
    stjerner == "*" ~ "Statistisk sikker (p < 0,05).",
    TRUE ~ "Ikke statistisk sikker (p ≥ 0,05)."
  )
}

#' Forklaring af én koefficient i almindelige ord.
koefficient_tekst <- function(led, gruppe, model, est, stjerner, y, fe = FALSE) {
  basis <- sub(" – (over tid|mellem)$", "", led)
  x <- unname(FORKLARENDE[basis])
  storrelse <- tal_dk(abs(est), 1)
  op <- est > 0
  nul <- round(est, 1) == 0
  andel_var <- basis %in% c("Indvandrerandel", "Seniorandel", "Kvindeandel")
  tekst <- dplyr::case_when(
    led == "Konstant" ~ paste0("Det beregnede udgangsniveau for ", y, " (", tal_dk(est, 1), " procentpoint)."),
    led == "Tid (lineær)" ~ paste0("Den årlige tidstendens: ", y, " ændrer sig med ", tal_fortegn_dk(est, 1),
                                   " procentpoint om året."),
    led == "Tid (kvadratisk)" ~ "Om tidstendensen bliver stærkere eller svagere over perioden.",
    led == "Offentlig sektor" ~ paste0("Forskellen i ", y, " mellem offentlige og private arbejdspladser."),
    grepl("^År ", led) ~ paste0(sub("^År ", "I ", led), " var ", y, " på den samme arbejdsplads ",
                                ifelse(nul, "næsten den samme som", paste(storrelse, "procentpoint", ifelse(op, "højere", "lavere"), "end")),
                                " i 2012."),
    fe & andel_var ~ paste0("Hvis ", x, " på den samme arbejdsplads steg fra 0 til 100 %, ",
                            ifelse(nul, paste0("ville ", y, " næsten ikke ændre sig."),
                                   paste0("ville ", y, " ", ifelse(op, "stige", "falde"), " med ", storrelse, " procentpoint."))),
    fe | gruppe == "over" ~ paste0("Når ", x, " stiger med én standardafvigelse på den samme arbejdsplads, ",
                                   ifelse(nul, paste0("ændrer ", y, " sig næsten ikke."),
                                          paste0(ifelse(op, "stiger ", "falder "), y, " med ", storrelse, " procentpoint."))),
    gruppe == "mellem" ~ paste0("Arbejdspladser, hvor ", x, " er én standardafvigelse højere, har i gennemsnit ",
                                ifelse(nul, paste0("næsten samme ", y, "."),
                                       paste0(storrelse, " procentpoint ", ifelse(op, "højere", "lavere"), " ", y, "."))),
    TRUE ~ ""
  )
  paste0(model, ": ", tekst, " ", sikkerhed(stjerner))
}

#' Celle med koefficient, stjerner og standardfejl (under hinanden).
koefficient_celle <- function(est, se, stjerner, tip) {
  ifelse(
    is.na(est), "",
    paste0(
      forklaring(paste0(tal_dk(est, 1), '<sup class="stj">', stjerner, "</sup>"), tip),
      '<span class="se">(', tal_dk(se, 1), ")</span>"
    )
  )
}

GRUPPE_TITLER <- c(
  basis = "Udgangspunkt og tid",
  over = "Forandring på den samme arbejdsplads",
  mellem = "Forskelle mellem arbejdspladser",
  variabel = "Forandring på den samme arbejdsplads",
  aar = "Udviklingen år for år på den samme arbejdsplads",
  statistik = "Om modellen"
)
GRUPPE_FORKLARING <- c(
  basis = "",
  over = "Hvad sker der med andelen, når den samme arbejdsplads ændrer sig over tid?",
  mellem = "Hvordan adskiller arbejdspladser sig fra hinanden?",
  variabel = "Kun ændringer på den samme arbejdsplads tæller (alt fast ved arbejdspladsen er holdt konstant).",
  aar = "Forskellen til 2012, når alt ved arbejdspladsen, der ikke ændrer sig, er holdt fast.",
  statistik = ""
)

gruppe_html <- function(g) {
  paste0('<span class="gruppe-titel">', GRUPPE_TITLER[g], "</span>",
         ifelse(GRUPPE_FORKLARING[g] == "", "", paste0('<span class="gruppe-forklaring">', GRUPPE_FORKLARING[g], "</span>")))
}

#' Regressionstabel (hybridmodel eller kontrolmodel) som gt.
tabel_regression <- function(nr, titel) {
  fe <- grepl("^B", nr)
  y <- AFHAENGIG[[nr]]
  d <- laes_tabel_csv(nr) |>
    dplyr::mutate(
      est = suppressWarnings(as.numeric(estimat)), se = suppressWarnings(as.numeric(se)),
      gruppe = dplyr::case_when(
        type == "statistik" ~ "statistik",
        fe & type == "aar" ~ "aar",
        fe ~ "variabel",
        grepl(" – over tid$", led) ~ "over",
        grepl(" – mellem$", led) ~ "mellem",
        TRUE ~ "basis"
      ),
      navn = sub(" – (over tid|mellem)$", "", led)
    )
  koef <- d |>
    dplyr::filter(type != "statistik") |>
    dplyr::mutate(
      tip = koefficient_tekst(led, gruppe, model, est, stjerner, y, fe = fe),
      celle = koefficient_celle(est, se, stjerner, tip)
    )
  stat <- d |>
    dplyr::filter(type == "statistik") |>
    dplyr::mutate(
      tal = suppressWarnings(as.numeric(estimat)),
      celle = dplyr::case_when(
        estimat %in% c("Ja", "Nej") ~ estimat,
        is.na(tal) ~ "",
        grepl("^Antal", led) ~ antal_dk(tal),
        TRUE ~ tal_dk(tal, 1)
      )
    )
  rum <- dplyr::bind_rows(koef, stat) |>
    dplyr::mutate(raekke = factor(paste(gruppe, navn), levels = unique(paste(gruppe, navn))))
  bred <- rum |>
    dplyr::select(gruppe, navn, raekke, model, celle) |>
    tidyr::pivot_wider(names_from = model, values_from = celle, values_fill = "") |>
    dplyr::mutate(gruppe = factor(gruppe, levels = names(GRUPPE_TITLER))) |>
    dplyr::arrange(gruppe, raekke) |>
    dplyr::mutate(
      navn = dplyr::if_else(gruppe == "statistik",
                            forklaring(navn, unname(STATISTIK_FORKLARING[navn])), navn),
      gruppe = as.character(gruppe)
    ) |>
    dplyr::select(-raekke)
  modeller <- setdiff(names(bred), c("gruppe", "navn"))
  id <- paste0("gt-", nr_id(nr, "tabel"))
  noegler <- bred$gruppe
  g <- gt::gt(dplyr::select(bred, -gruppe), rowname_col = "navn", id = id, process_md = FALSE) |>
    gt::fmt_passthrough(columns = dplyr::all_of(modeller), escape = FALSE) |>
    gt::fmt_passthrough(columns = navn, escape = FALSE) |>
    gt::text_transform(locations = gt::cells_stub(), fn = identity)
  # Rækkegrupper med titel og en kort forklaring (HTML).
  for (k in unique(noegler)) {
    g <- gt::tab_row_group(g, label = gt::html(gruppe_html(k)), rows = which(noegler == k), id = k)
  }
  g <- g |>
    gt::row_group_order(groups = unique(noegler)) |>
    gt::cols_align("right", dplyr::all_of(modeller)) |>
    gt::tab_stubhead(label = if (fe) "Variabel" else "") |>
    gt_stil() |>
    gt::opt_css(paste0(
      "#", id, " td.gt_row:not(.gt_stub) { white-space: nowrap; }\n",
      "#", id, " .gt_stub { min-width: 11rem; }"
    ))
  g <- g |> gt::tab_source_note("Hold musen over et tal (eller tab til det) for at få det forklaret.")
  tabel_html(nr, titel, g, "regressionstabel-gt")
}

# Hvilken tabel er hvilken ------------------------------------------------------------------

TABELLER <- list(
  "2.1" = tabel_2_1, "2.2" = tabel_2_2, "3.1" = tabel_3_1, "3.2" = tabel_3_2,
  "4.1" = tabel_regression, "4.2" = tabel_regression, "5.1" = tabel_regression,
  "6.1" = tabel_regression, "6.2" = tabel_regression, "7.1" = tabel_regression, "7.2" = tabel_regression,
  "B.1" = tabel_regression, "B.2" = tabel_regression, "B.3" = tabel_regression, "B.4" = tabel_regression
)

#' En af rapportens tabeller.
rapporttabel <- function(nr, titel) {
  lav <- TABELLER[[nr]]
  if (is.null(lav)) stop("Ukendt tabel: ", nr, call. = FALSE)
  lav(nr, titel)
}
