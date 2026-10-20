# =============================================================================
# side.R
# Hjælpefunktioner til Quarto-siderne: banner for syntetiske tal, tal fra
# data, rapportens figurer og tabeller samt tabelvisning af figurernes tal.
#
# Kræver: konstanter.R, format.R, data.R
# =============================================================================

# Skrifter --------------------------------------------------------------------------------

#' Registrér Schibsted Grotesk fra assets/fonts/ttf, så ggplot2 kan bruge den
#' (via ragg), og sæt optionen, som tema.R læser.
registrer_skrifter <- function(mappe = file.path("assets", "fonts", "ttf")) {
  filer <- file.path(mappe, paste0("SchibstedGrotesk-", c("Regular", "SemiBold"), ".ttf"))
  if (!all(file.exists(filer)) || !requireNamespace("systemfonts", quietly = TRUE)) {
    options(barometer.skrift = "sans")
    return(invisible("sans"))
  }
  if (!SKRIFT_SANS %in% systemfonts::registry_fonts()$family) {
    systemfonts::register_font(
      name = SKRIFT_SANS,
      plain = filer[1], bold = filer[2], italic = filer[1], bolditalic = filer[2]
    )
  }
  options(barometer.skrift = SKRIFT_SANS)
  invisible(SKRIFT_SANS)
}

# Banner og datatal ----------------------------------------------------------------------

#' Banner, der vises, når metadata siger, at tallene er syntetiske.
syntetisk_banner <- function(metadata) {
  if (!isTRUE(metadata$syntetisk)) return(invisible(NULL))
  htmltools::div(
    class = "syntetisk-banner",
    role = "note",
    htmltools::strong("Foreløbige, syntetiske tal."),
    " Barometerets referencetal er opfundet til afprøvning af siden og er ikke rigtige tal.",
    " De erstattes af aggregerede tal fra Danmarks Statistik.",
    " Rapportens tekst, tabeller og figurer er ikke berørt."
  )
}

#' Et tal fra barometerets data i løbende tekst. Klassen gør det muligt at
#' kontrollere, at alle tal på siden kommer fra data eller fra rapporten.
datatal <- function(tekst) {
  as.character(htmltools::span(class = "datatal", tekst))
}

# Enkel markdown i tabelceller ------------------------------------------------------------

#' Fed, kursiv, markering (==tekst==) og afsnit i en tabelcelle til HTML.
celle_html <- function(tekst) {
  if (is.na(tekst) || tekst == "") return("")
  afsnit <- strsplit(tekst, "\n\n", fixed = TRUE)[[1]]
  html <- purrr::map_chr(afsnit, \(a) {
    a <- htmltools::htmlEscape(a)
    a <- gsub("==(.+?)==", "<mark>\\1</mark>", a, perl = TRUE)
    a <- gsub("\\*\\*(.+?)\\*\\*", "<strong>\\1</strong>", a, perl = TRUE)
    a <- gsub("(?<![\\w*])\\*(?!\\s)(.+?)(?<!\\s)\\*(?![\\w*])", "<em>\\1</em>", a, perl = TRUE)
    a
  })
  if (length(html) == 1) html else paste0("<p>", html, "</p>", collapse = "")
}

laes_rapporttabel <- function(fil) {
  readr::read_csv(
    fil,
    col_names = FALSE,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = FALSE,
    progress = FALSE
  )
}

#' Ramme, der lader brede tabeller rulle vandret (også med tastaturet).
tabel_ramme <- function(tabel, titel) {
  htmltools::div(
    class = "tabel-ramme",
    tabindex = "0",
    role = "region",
    `aria-label` = titel,
    tabel
  )
}

# Rapportens tabeller ---------------------------------------------------------------------

#' En af rapportens beskrivende tabeller fra en CSV-fil. Første række er
#' kolonneoverskrifter; første kolonne er rækkeoverskrifter.
rapporttabel <- function(fil, titel, klasse = NULL) {
  d <- laes_rapporttabel(fil)
  hoved <- unlist(d[1, ], use.names = FALSE)
  krop <- d[-1, ]
  thead <- htmltools::tags$thead(htmltools::tags$tr(
    purrr::map(hoved, \(h) htmltools::tags$th(scope = "col", htmltools::HTML(celle_html(h))))
  ))
  tbody <- htmltools::tags$tbody(purrr::map(seq_len(nrow(krop)), \(i) {
    celler <- unlist(krop[i, ], use.names = FALSE)
    htmltools::tags$tr(
      htmltools::tags$th(scope = "row", htmltools::HTML(celle_html(celler[1]))),
      purrr::map(celler[-1], \(x) htmltools::tags$td(htmltools::HTML(celle_html(x))))
    )
  }))
  tabel_ramme(
    htmltools::tags$table(
      class = paste(c("rapporttabel", klasse), collapse = " "),
      `data-quarto-disable-processing` = "true",
      htmltools::tags$caption(titel),
      thead, tbody
    ),
    titel
  )
}

# Rækker under koefficienterne i regressionstabellerne (modelstatistik).
STATISTIKRAEKKER <- c("SD (Intercept LBNR)", "SD (Observations)", "Num.Obs.", "ICC", "RMSE",
                      "Branche FE", "Region FE", "Kommunetype FE")

#' En af rapportens regressionstabeller fra en CSV-fil. Rækker uden navn er
#' standardfejl og vises under koefficienten.
regressionstabel <- function(fil, titel) {
  d <- laes_rapporttabel(fil)
  hoved <- unlist(d[1, ], use.names = FALSE)
  krop <- d[-1, ]
  navne <- gsub("==", "", krop[[1]], fixed = TRUE)
  foerste_statistik <- which(navne %in% STATISTIKRAEKKER)[1]

  raekker <- purrr::map(seq_len(nrow(krop)), \(i) {
    celler <- unlist(krop[i, ], use.names = FALSE)
    klasse <- c(
      if (celler[1] == "") "standardfejl",
      if (!is.na(foerste_statistik) && i == foerste_statistik) "foerste-statistik",
      if (!is.na(foerste_statistik) && i >= foerste_statistik) "statistik"
    )
    htmltools::tags$tr(
      class = if (length(klasse)) paste(klasse, collapse = " "),
      htmltools::tags$th(scope = "row", htmltools::HTML(celle_html(celler[1]))),
      purrr::map(celler[-1], \(x) htmltools::tags$td(htmltools::HTML(celle_html(x))))
    )
  })
  tabel_ramme(
    htmltools::tags$table(
      class = "rapporttabel regressionstabel",
      `data-quarto-disable-processing` = "true",
      htmltools::tags$caption(titel),
      htmltools::tags$thead(htmltools::tags$tr(
        purrr::map(hoved, \(h) htmltools::tags$th(scope = "col", h))
      )),
      htmltools::tags$tbody(raekker)
    ),
    titel
  )
}

# Rapportens figurer ----------------------------------------------------------------------

#' En af rapportens figurer (originalfigurerne som SVG) med billedtekst og
#' alternativ tekst. Flere filer vises under hinanden i samme figur.
rapportfigur <- function(titel, filer, alt) {
  stopifnot(length(filer) == length(alt))
  htmltools::tags$figure(
    class = "rapportfigur",
    htmltools::tags$figcaption(titel),
    purrr::map2(filer, alt, \(f, a) {
      htmltools::tags$img(src = f, alt = a, loading = "lazy", decoding = "async")
    })
  )
}

# Figurer i to udgaver -------------------------------------------------------------------------

#' En figur i to udgaver: en bred til store skærme og en smal til mobiler.
#' Browseren henter kun den udgave, der passer til skærmen (<picture>), så
#' teksten i figuren kan læses på alle skærme.
#'
#' @param lav Funktion med ét argument, `smal` (TRUE eller FALSE), der
#'   returnerer figuren som et ggplot-objekt.
#' @param titel Billedtekst.
#' @param alt Alternativ tekst (den samme for begge udgaver).
#' @param bred,smal Bredde og højde i tommer for de to udgaver.
#' @param skift Skærmbredde i pixel, under hvilken den smalle udgave bruges.
responsiv_figur <- function(lav, titel, alt, bred = c(9, 3.6), smal = c(3.8, 8),
                            skift = 600, dpi = 96, retina = 2) {
  # Figurerne gemmes i sidens figurmappe (fx udvikling_files/figure-html),
  # som Quarto lægger ud sammen med siden.
  ud <- knitr::opts_knit$get("output.dir")
  if (is.null(ud)) ud <- "."
  filer <- paste0(
    knitr::opts_current$get("fig.path"), knitr::opts_current$get("label"),
    c("-bred.png", "-smal.png")
  )
  dir.create(file.path(ud, dirname(filer[1])), recursive = TRUE, showWarnings = FALSE)
  gem <- function(figur, fil, maal) {
    ragg::agg_png(file.path(ud, fil), width = maal[1], height = maal[2], units = "in",
                  res = dpi * retina, background = PAPIR)
    on.exit(grDevices::dev.off())
    print(figur)
  }
  gem(lav(FALSE), filer[1], bred)
  gem(lav(TRUE), filer[2], smal)

  px <- \(tommer) round(tommer * dpi)
  htmltools::tags$figure(
    class = "figur responsiv-figur",
    htmltools::tags$figcaption(titel),
    htmltools::tags$picture(
      htmltools::tags$source(
        media = paste0("(max-width: ", skift - 0.02, "px)"), srcset = filer[2],
        width = px(smal[1]), height = px(smal[2])
      ),
      htmltools::tags$img(
        src = filer[1], alt = alt, width = px(bred[1]), height = px(bred[2]),
        loading = "lazy"
      )
    )
  )
}

# Tabelvisning af figurers tal ---------------------------------------------------------------

#' Tallene bag en figur som en lille HTML-tabel i en udfoldelig boks.
#'
#' @param df Data frame med færdigformaterede tekstkolonner.
#' @param titel Overskrift på boksen.
tal_som_tabel <- function(df, titel = "Vis tallene som tabel") {
  # Kolonner, hvor alle celler er tal (eller "–"), højrestilles med tabelcifre.
  er_tal <- purrr::map_lgl(df, \(x) all(grepl("^[−+0-9]", x) | x == "–"))
  er_tal[1] <- FALSE
  htmltools::tags$details(
    class = "tal-tabel",
    htmltools::tags$summary(titel),
    tabel_ramme(
      htmltools::tags$table(
        class = "datatabel",
        `data-quarto-disable-processing` = "true",
        htmltools::tags$thead(htmltools::tags$tr(
          purrr::map2(names(df), er_tal, \(n, tal) htmltools::tags$th(scope = "col", class = if (tal) "tal", n))
        )),
        htmltools::tags$tbody(purrr::map(seq_len(nrow(df)), \(i) {
          htmltools::tags$tr(purrr::map2(unlist(df[i, ], use.names = FALSE), er_tal, \(x, tal) {
            htmltools::tags$td(class = if (tal) "datatal tal" else "datatal", x)
          }))
        }))
      ),
      titel
    )
  )
}

# Rapportens kapitler ---------------------------------------------------------------------

# Kapitlerne i rækkefølge og den dimension, de handler om (bruges til farvede
# markeringer). Titlerne læses fra kapitelfilerne, så de kun står ét sted.
KAPITLER <- tibble::tribble(
  ~fil,                           ~dimension,
  "01-indledning.qmd",            NA,
  "02-metode.qmd",                NA,
  "03-store-arbejdspladser.qmd",  NA,
  "04-mandsdominerede.qmd",       "kvinder",
  "05-kvindedominerede.qmd",      "kvinder",
  "06-seniorer.qmd",              "seniorer",
  "07-indvandrere.qmd",           "indvandrere",
  "08-veje-mod-diversitet.qmd",   NA,
  "bilag-a.qmd",                  NA
)

#' Liste over rapportens kapitler med links.
#'
#' @param sti Sti fra siden til mappen rapporten/ (fx "rapporten/" fra
#'   forsiden og "" fra rapportens egne sider).
kapitelliste <- function(sti = "") {
  titler <- purrr::map_chr(
    file.path("rapporten", KAPITLER$fil),
    \(f) rmarkdown::yaml_front_matter(f)$title
  )
  htmltools::tags$ul(
    class = "kapitelliste",
    purrr::pmap(list(KAPITLER$fil, KAPITLER$dimension, titler), \(fil, dim, titel) {
      htmltools::tags$li(
        htmltools::span(
          class = paste(c("kapitel-dim", if (!is.na(dim)) paste0("dim-", dim)), collapse = " "),
          `aria-hidden` = "true"
        ),
        htmltools::a(href = paste0(sti, sub("qmd$", "html", fil)), titel)
      )
    })
  )
}

# Data og metode ------------------------------------------------------------------------

#' Et aggregeringsniveau i ord, fx "branche+sektor" -> "Branche og sektor".
niveau_tekst <- function(niveau) {
  purrr::map_chr(niveau, \(n) {
    if (n == "alle") "Hele landet" else stort_begyndelsesbogstav(navngiv_udvidelse(n))
  })
}

#' Udvidelsestrinene (konstanter.R) som nummereret liste i ord.
udvidelsestrin_liste <- function(trin = UDVIDELSESTRIN) {
  punkter <- purrr::map_chr(trin, \(holdt) {
    if (length(holdt) == 0) return("Alle arbejdssteder i hele landet")
    paste("Samme", navngiv_udvidelse(paste(holdt, collapse = "+")))
  })
  htmltools::tags$ol(class = "trinliste", purrr::map(punkter, htmltools::tags$li))
}

#' Filstørrelse i ord, fx "1,7 MB".
filstoerrelse_dk <- function(sti) {
  b <- file.size(sti)
  if (b >= 1e6) paste(tal_dk(b / 1e6, 1), "MB") else paste(tal_dk(b / 1e3, 0), "kB")
}

#' Beskrivelse af kolonnerne i en af de eksporterede filer. Kategorier og
#' regler indsættes fra konstanter.R og metadata, så teksten følger dem.
dataformat_tabel <- function(tabel, metadata) {
  d <- metadata$diskretion
  liste <- \(x) paste(x, collapse = ", ")
  pct <- paste0("p", PERCENTILER)
  grupper <- c(
    branche = paste0("Branchekode i 36-grupperingen (", liste(BRANCHER$branche), ") eller ", ALLE, "."),
    stoerrelse = paste0("Størrelse målt i ansatte (", liste(STOERRELSER$stoerrelse), ") eller ", ALLE, "."),
    sektor = paste0(liste(SEKTORER$sektor), " eller ", ALLE, "."),
    region = paste0(liste(REGIONER$region), " eller ", ALLE, ".")
  )
  antal <- paste0("Antal arbejdssteder i cellen, afrundet til nærmeste ", d$afrunding_antal, ".")
  pct_tekst <- \(hvad) paste0(
    "Percentiler (", liste(PERCENTILER), ") af ", hvad, ". Hver er gennemsnittet af de ",
    d$percentil_vindue, " arbejdssteder, der ligger tættest omkring percentilen."
  )
  skjult <- " Tom, hvis den er skjult af hensyn til diskretionen."

  beskrivelser <- switch(tabel,
    referencetal = c(
      aar = "År.",
      dimension = paste0(liste(DIMENSIONER$dimension), "."),
      grupper,
      n_arbejdssteder = antal,
      gennemsnit = "Gennemsnitlig andel i procent (0–100) på tværs af arbejdsstederne.",
      p = pct_tekst("andelen i procent"),
      andel_lav = paste0("Procent af arbejdsstederne under rapportens nedre grænse.", skjult),
      andel_hoej = paste0("Procent af arbejdsstederne over rapportens øvre grænse.", skjult)
    ),
    forandring = c(
      aar_fra = "Startår.",
      aar_til = paste0("Slutår (", liste(HORISONTER), " år efter startåret)."),
      dimension = paste0(liste(DIMENSIONER$dimension), "."),
      udgangspunkt = paste0(
        "Andelen i startåret i forhold til rapportens grænser: ",
        liste(UDGANGSPUNKTER$udgangspunkt[UDGANGSPUNKTER$udgangspunkt != ALLE]),
        " eller ", ALLE, " (alle udgangspunkter)."
      ),
      grupper,
      n_arbejdssteder = antal,
      gennemsnit = "Gennemsnitlig ændring i procentpoint.",
      p = pct_tekst("ændringen i procentpoint"),
      andel_steget = paste0("Procent af arbejdsstederne, hvor andelen steg mindst ", FORANDRING_GRAENSE_PP, " procentpoint.", skjult),
      andel_faldet = paste0("Procent af arbejdsstederne, hvor andelen faldt mindst ", FORANDRING_GRAENSE_PP, " procentpoint.", skjult)
    ),
    diskretionering = c(
      tabel = "Tabellen (referencetal eller forandring).",
      periode = "År eller periode (fx 2012-2022).",
      dimension = paste0(liste(DIMENSIONER$dimension), "."),
      udgangspunkt = "Udgangspunkt (kun forandring) eller ALLE.",
      niveau = "Aggregeringsniveau: de grupperinger, der holdes fast, fx branche+sektor, eller alle.",
      celler_i_alt = "Antal celler på niveauet.",
      celler_offentliggjort = paste0("Celler med mindst ", d$min_arbejdssteder, " arbejdssteder, som er offentliggjort."),
      celler_fjernet = "Celler med for få arbejdssteder, som er fjernet.",
      andele_skjult = "Antal andele af arbejdssteder, der er skjult i de offentliggjorte celler."
    )
  )
  # Percentilerne beskrives samlet i én række efter gennemsnittet.
  vist <- setdiff(names(SKEMA[[tabel]]), pct)
  if ("gennemsnit" %in% vist) vist <- append(vist, "p", after = which(vist == "gennemsnit"))
  navne <- ifelse(vist == "p", paste0(pct[1], "–", pct[length(pct)]), vist)
  tibble::tibble(Kolonne = navne, Indhold = unname(beskrivelser[vist]))
}

#' Simpel HTML-tabel med overskrift og rækkeoverskrifter i første kolonne.
#'
#' @param kode Vis første kolonne som kode (fx kolonnenavne).
#' @param datatal Cellerne er tal fra barometerets data (klassen datatal).
simpel_tabel <- function(df, titel, kode = FALSE, datatal = FALSE, klasse = "datatabel") {
  er_tal <- purrr::map_lgl(df, \(x) all(grepl("^[−+0-9]", x) | x == "–"))
  er_tal[1] <- FALSE
  celleklasse <- \(tal) {
    k <- c(if (datatal) "datatal", if (tal) "tal")
    if (length(k)) paste(k, collapse = " ")
  }
  tabel_ramme(
    htmltools::tags$table(
      class = klasse,
      `data-quarto-disable-processing` = "true",
      htmltools::tags$caption(titel),
      htmltools::tags$thead(htmltools::tags$tr(
        purrr::map2(names(df), er_tal, \(n, tal) htmltools::tags$th(scope = "col", class = if (tal) "tal", n))
      )),
      htmltools::tags$tbody(purrr::map(seq_len(nrow(df)), \(i) {
        celler <- unlist(df[i, ], use.names = FALSE)
        htmltools::tags$tr(
          htmltools::tags$th(scope = "row", if (kode) htmltools::tags$code(celler[1]) else celler[1]),
          purrr::map2(celler[-1], er_tal[-1], \(x, tal) htmltools::tags$td(class = celleklasse(tal), x))
        )
      }))
    ),
    titel
  )
}

# Citation --------------------------------------------------------------------------------

#' Henvisning til rapporten (tekst og BibTeX) ud fra _variables.yml, så
#' titel, forfattere og år kun står ét sted.
citation_boks <- function(variabelfil = "_variables.yml") {
  v <- yaml::read_yaml(variabelfil)$rapport
  bibtex <- paste0(
    "@techreport{qvist_larsen_", v$aar, ",\n",
    "  author      = {Qvist, Jeppe Fjeldgaard and Larsen, Christian Albrekt},\n",
    "  title       = {", v$titel, "},\n",
    "  institution = {", v$udgiver, "},\n",
    "  year        = {", v$aar, "}\n",
    "}"
  )
  esc <- htmltools::htmlEscape
  htmltools::div(
    class = "citation-boks",
    htmltools::p(htmltools::HTML(paste0(
      esc(v$forfattere_apa), " (", esc(v$aar), "). <em>", esc(v$titel), "</em>. ", esc(v$udgiver), "."
    ))),
    htmltools::tags$pre(htmltools::tags$code(bibtex))
  )
}
