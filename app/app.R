# =============================================================================
# app.R – Diversitetsbarometeret
#
# Appen kobler kun brugerfladen til de fælles funktioner i R/ (de samme, som
# siderne bruger). Al beregning, tekst og alle figurer ligger i R/.
#
# Ved bygning af sitet kopierer R/byg_app.R de fælles R-filer og tallene fra
# data/ ind i en kopi af appen (_byg/app) og eksporterer den med shinylive
# (webR), så den kører i browseren uden server.
#
# Kør lokalt (almindelig R, uden webR) fra projektets rodmappe:
#   Rscript -e 'shiny::runApp("_byg/app")'   (efter en quarto render)
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)

# De fælles funktioner ligger i mappen faelles/ i den byggede app (kopieret fra
# R/ af R/byg_app.R). Mappen hedder ikke R/, fordi Shiny selv indlæser filer i
# en R/-mappe i alfabetisk rækkefølge, og filerne skal indlæses i en bestemt
# rækkefølge (FAELLES_FILER i R/indlaes.R).
source("faelles/indlaes.R", local = TRUE, encoding = "UTF-8")
indlaes_faelles("faelles")

`%||%` <- function(a, b) if (is.null(a)) b else a

referencetal <- laes_referencetal("data")
forandring <- laes_forandring("data")
metadata <- laes_metadata("data")

# Valgmuligheder ------------------------------------------------------------------

valg_liste <- function(tabel, kolonne, alle_tekst) {
  c(rlang::set_names(ALLE, alle_tekst), rlang::set_names(tabel[[kolonne]], tabel$navn))
}

branche_valg <- valg_liste(
  BRANCHER |> mutate(navn = paste(branche, navn)),
  "branche", "Alle brancher"
)
# Sektorvalget vises kun, når referencetallene kan skelne mellem sektorerne.
sektorer_i_data <- tilgaengelige_sektorer(referencetal)
sektor_valg <- valg_liste(SEKTORER[SEKTORER$sektor %in% sektorer_i_data, ], "sektor", "Begge sektorer")
region_valg <- valg_liste(REGIONER, "region", "Hele landet")

antal_input <- function(id, etiket, dimension = NULL) {
  label <- if (is.null(dimension)) {
    etiket
  } else {
    tags$span(class = paste0("felt-prik dim-", dimension), etiket)
  }
  tags$div(class = "felt", numericInput(id, label, value = NA, min = 0, step = 1))
}
felt <- function(...) tags$div(class = "felt", ...)
trin_etiket <- function(nr, navn) {
  tags$div(class = "trin-etiket", tags$span(paste("Trin", nr)), navn)
}

# Brugerflade (designet "B2c") -------------------------------------------------------
# Øverst et mørkt bånd med de to trin. Derunder ét farvebånd pr. dimension med
# placeringen i AAR_TIL og forandringen AAR_FRA–AAR_TIL side om side.

ui <- page_fluid(
  title = "Diversitetsbarometeret",
  lang = "da",
  class = "barometer",
  tags$head(
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),
  tags$section(
    class = "trin-baand",
    tags$div(
      class = "indre",
      tags$div(
        class = "trin-raekke",
        trin_etiket(1, "Arbejdsplads"),
        felt(selectizeInput("branche", "Branche", choices = branche_valg, selected = ALLE, width = "100%")),
        if (length(sektorer_i_data) > 0L) {
          felt(selectInput("sektor", "Sektor", choices = sektor_valg, selected = ALLE, width = "100%"))
        },
        felt(selectInput("region", "Region", choices = region_valg, selected = ALLE, width = "100%"))
      ),
      tags$div(
        class = "trin-raekke trin-2",
        trin_etiket(2, "Medarbejdere"),
        antal_input("ansatte", "Antal ansatte"),
        antal_input("kvinder", "Kvinder", "kvinder"),
        antal_input("seniorer", "55 år og derover", "seniorer"),
        antal_input("indvandrere", "Indvandrere og efterkommere", "indvandrere")
      ),
      tags$div(
        class = "trin-note",
        uiOutput("stoerrelse_tekst", inline = TRUE),
        tags$span("Tallene bliver i jeres browser. De sendes ikke nogen steder hen.")
      )
    )
  ),
  if (isTRUE(metadata$syntetisk)) {
    tags$div(
      class = "indre",
      tags$div(
        class = "syntetisk-banner", role = "note",
        tags$strong("Foreløbige, syntetiske tal."),
        " Referencetallene er opfundet til afprøvning og er ikke rigtige tal."
      )
    )
  },
  tags$section(
    class = "resultat",
    tags$div(
      class = "indre resultat-hoved",
      tags$h2("Jeres placering"),
      tags$p(class = "gruppe-tekst", textOutput("gruppe_tekst", inline = TRUE))
    ),
    tags$div(class = "indre", uiOutput("beskeder"), uiOutput("forandring_beskeder")),
    tags$div(
      class = "kolonne-titler", `aria-hidden` = "true",
      tags$span(),
      tags$span(paste("Placering", AAR_TIL)),
      tags$span(paste0("Forandring ", AAR_FRA, "\u2013", AAR_TIL))
    ),
    uiOutput("baand"),
    tags$div(
      class = "indre efter-baand",
      tags$p(
        class = "forklaring-linje",
        tags$span(class = "tegn tegn-yder"), "De midterste 80\u00a0% ",
        tags$span(class = "tegn tegn-midt"), "Den midterste halvdel ",
        tags$span(class = "tegn tegn-median"), "Median ",
        tags$span(class = "tegn tegn-jer"), "Jeres arbejdsplads ",
        tags$span(class = "tegn tegn-graense"), "Rapportens grænse for en meget skæv fordeling"
      ),
      tags$p(
        class = "forklaring-linje",
        paste0(
          "Forandringen er ændringen i andelen fra ", AAR_FRA, " til ", AAR_TIL,
          " på arbejdssteder, der lignede jeres i ", AAR_FRA, "."
        )
      ),
      uiOutput("forklaringer"),
      uiOutput("referencetabel")
    )
  ),
  # Tallene bag visningen som JSON til de automatiske tests (vises ikke).
  tags$div(class = "visually-hidden", `aria-hidden` = "true", textOutput("testdata"))
)

# Server ----------------------------------------------------------------------------

server <- function(input, output, session) {
  antal <- reactive({
    list(
      ansatte = input$ansatte, kvinder = input$kvinder,
      seniorer = input$seniorer, indvandrere = input$indvandrere
    )
  }) |> debounce(400)

  kontrol <- reactive({
    a <- antal()
    if (is.na(a$ansatte)) return(list(fejl = character(0), advarsler = character(0), tom = TRUE))
    c(valider_antal(a$ansatte, a$kvinder, a$seniorer, a$indvandrere), tom = FALSE)
  })

  valg <- reactive({
    a <- antal()
    ansatte <- if (is.na(a$ansatte) || length(kontrol()$fejl) > 0) NA else a$ansatte
    stoerrelse <- if (is.na(ansatte)) ALLE else stoerrelse_kategori(max(ansatte, MIN_ANSATTE))
    list(branche = input$branche, stoerrelse = stoerrelse, sektor = input$sektor %||% ALLE, region = input$region)
  })

  andele <- reactive({
    a <- antal()
    if (is.na(a$ansatte) || length(kontrol()$fejl) > 0) {
      return(beregn_andele(1, NA, NA, NA) |> mutate(andel = NA_real_))
    }
    beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
  })

  placering <- reactive({
    beregn_placering(referencetal, AAR_TIL, valg(), andele())
  })

  output$stoerrelse_tekst <- renderUI({
    a <- antal()
    if (is.na(a$ansatte) || length(kontrol()$fejl) > 0) return(NULL)
    tags$p(class = "lille", "Størrelsesgruppe: ", etiket("stoerrelse", valg()$stoerrelse))
  })

  output$beskeder <- renderUI({
    k <- kontrol()
    beskeder <- list()
    if (isTRUE(k$tom)) {
      beskeder <- c(beskeder, list(tags$p(
        class = "besked besked-info",
        paste0("Vælg branche, ", if (length(sektorer_i_data) > 0L) "sektor og region" else "og region", ", og indtast antal ansatte og antal i hver gruppe. "),
        "Indtil da vises fordelingen for de valgte arbejdssteder."
      )))
    }
    for (f in k$fejl) beskeder <- c(beskeder, list(tags$p(class = "besked besked-fejl", role = "alert", f)))
    for (a in k$advarsler) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", a)))
    udv <- udvidelsesbesked(placering())
    if (!is.na(udv)) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", udv)))
    tagList(beskeder)
  })

  output$gruppe_tekst <- renderText({
    gruppe_tekst_html(placering()) %||% ""
  })

  output$baand <- renderUI({
    barometer_baand(placering(), forandringsplacering())
  })

  output$forklaringer <- renderUI({
    pl <- placering()
    fp <- forandringsplacering() |> filter(!is.na(p50))
    if (all(is.na(pl$andel)) && nrow(fp) == 0) return(NULL)
    tags$details(
      class = "tal-tabel forklaringer",
      tags$summary("Læs resultatet som tekst"),
      if (!all(is.na(pl$andel))) {
        tagList(
          tags$h3(paste("Placering i", AAR_TIL)),
          purrr::map(seq_len(nrow(pl)), \(i) tags$p(placeringstekst(pl[i, ])))
        )
      },
      if (nrow(fp) > 0) {
        tagList(
          tags$h3(paste0("Forandring ", AAR_FRA, "\u2013", AAR_TIL)),
          purrr::map(seq_len(nrow(fp)), \(i) {
            rk <- fp[i, ]
            tags$p(paste0(
              etiket("dimension", rk$dimension), ": blandt ", rk$gruppe_tekst, " ændrede andelen sig med ",
              pp_dk(rk$p50), " fra ", AAR_FRA, " til ", AAR_TIL, " for den midterste arbejdsplads (medianen). ",
              "Den midterste halvdel ændrede sig mellem ", pp_dk(rk$p25), " og ", pp_dk(rk$p75), "."
            ))
          })
        )
      }
    )
  })

  output$referencetabel <- renderUI({
    pl <- placering() |> filter(!is.na(p50))
    if (nrow(pl) == 0) return(NULL)
    tabel <- pl |>
      transmute(
        Dimension = navn,
        `Antal arbejdssteder` = if_else(is.na(n_arbejdssteder), NA_character_, paste("ca.", antal_dk(n_arbejdssteder))),
        `10. pct.` = pct_dk(p10, 1), `25. pct.` = pct_dk(p25, 1), Median = pct_dk(p50, 1),
        `75. pct.` = pct_dk(p75, 1), `90. pct.` = pct_dk(p90, 1),
        Jer = if_else(is.na(andel), "–", pct_dk(andel, 1))
      )
    if (all(is.na(tabel$`Antal arbejdssteder`))) tabel$`Antal arbejdssteder` <- NULL
    tags$details(
      class = "tal-tabel",
      tags$summary("Vis referencetallene som tabel"),
      tags$div(
        class = "tabel-ramme",
        tags$table(
          class = "datatabel",
          tags$thead(tags$tr(purrr::map(names(tabel), \(n) tags$th(scope = "col", n)))),
          tags$tbody(purrr::map(seq_len(nrow(tabel)), \(i) {
            tags$tr(purrr::map(unlist(tabel[i, ], use.names = FALSE), tags$td))
          }))
        )
      )
    )
  })

  # Forandring 2014-2024 ------------------------------------------------------------
  # Fordelingen af ændringerne blandt arbejdssteder, der lignede jeres i
  # startåret (samme branche, sektor og region; størrelse fra antal ansatte nu).

  forandringsplacering <- reactive({
    ingen <- beregn_andele(1, NA, NA, NA) |> mutate(andel = NA_real_)
    beregn_forandringsplacering(
      forandring, aar_fra = AAR_FRA, aar_til = AAR_TIL,
      valg_start = valg(), andele_start = ingen, andele_slut = ingen
    )
  })

  output$forandring_beskeder <- renderUI({
    fp <- forandringsplacering()
    beskeder <- list()
    if (all(is.na(fp$p50))) {
      beskeder <- c(beskeder, list(tags$p(
        class = "besked besked-info",
        "Der er ingen offentliggjorte tal for forandringen for denne gruppe."
      )))
    } else {
      udv <- udvidelsesbesked(fp)
      if (!is.na(udv)) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", udv)))
    }
    tagList(beskeder)
  })

  # Til automatiske tests (tests/browser): tallene bag visningen som JSON.
  output$testdata <- renderText({
    pl <- placering()
    fp <- tryCatch(forandringsplacering(), error = function(e) NULL)
    jsonlite::toJSON(
      list(
        placering = pl |>
          select(dimension, andel, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
                 branche, stoerrelse, sektor, region, udvidet),
        forandring = if (!is.null(fp)) {
          fp |>
            select(dimension, n_arbejdssteder, p10, p25, p50, p75, p90,
                   branche, stoerrelse, sektor, region, udvidet)
        }
      ),
      digits = NA, na = "null"
    )
  })
  outputOptions(output, "testdata", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
