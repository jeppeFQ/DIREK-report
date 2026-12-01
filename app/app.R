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

antal_input <- function(id, etiket) {
  numericInput(id, etiket, value = NA, min = 0, step = 1)
}

# Brugerflade ----------------------------------------------------------------------

ui <- page_sidebar(
  title = NULL,
  window_title = "Diversitetsbarometeret",
  lang = "da",
  fillable = FALSE,
  tags$head(
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),
  sidebar = sidebar(
    width = 320,
    open = "always",
    tags$h2(class = "panel-titel", "Jeres arbejdsplads"),
    tags$p(class = "lille aar-note", paste0("Sammenligner med arbejdssteder i ", AAR_TIL, ".")),
    selectizeInput("branche", "Branche", choices = branche_valg, selected = ALLE),
    if (length(sektorer_i_data) > 0L) selectInput("sektor", "Sektor", choices = sektor_valg, selected = ALLE),
    selectInput("region", "Region", choices = region_valg, selected = ALLE),
    tags$div(
      class = "antal-felter",
      antal_input("ansatte", "Antal ansatte"),
      antal_input("kvinder", "Antal kvinder"),
      antal_input("seniorer", "Antal ansatte på 55 år eller derover"),
      antal_input("indvandrere", "Antal ansatte med indvandrerbaggrund")
    ),
    uiOutput("stoerrelse_tekst"),
    tags$p(
      class = "lille",
      "Tallene bliver i jeres browser. De sendes ikke nogen steder hen."
    )
  ),
  if (isTRUE(metadata$syntetisk)) {
    tags$div(
      class = "syntetisk-banner", role = "note",
      tags$strong("Foreløbige, syntetiske tal."),
      " Referencetallene er opfundet til afprøvning og er ikke rigtige tal."
    )
  },
  navset_underline(
    id = "faner",
    nav_panel(
      "Placering",
      uiOutput("beskeder"),
      uiOutput("placeringer"),
      tags$div(class = "figur-ramme", plotOutput("figur_placering", height = "430px")),
      tags$p(
        class = "figur-forklaring",
        "Lys bjælke: de midterste 80\u00a0% af arbejdsstederne i referencegruppen (10.–90. percentil). ",
        "Mørk bjælke: den midterste halvdel (25.–75. percentil). Lodret streg: medianen. ",
        "Prik: jeres arbejdsplads. Stiplet linje: rapportens grænse for en meget skæv fordeling."
      ),
      uiOutput("forklaringer"),
      uiOutput("referencetabel")
    ),
    nav_panel(
      paste0("Forandring ", AAR_FRA, "–", AAR_TIL),
      tags$p(
        class = "fane-intro",
        paste0(
          "Sådan ændrede andelen sig fra ", AAR_FRA, " til ", AAR_TIL, " på arbejdssteder, ",
          "der lignede jeres i ", AAR_FRA, ". Den lyse bjælke viser de midterste 80\u00a0%, ",
          "den mørke den midterste halvdel, og stregen er medianen."
        )
      ),
      uiOutput("forandring_beskeder"),
      tags$div(class = "figur-ramme", plotOutput("figur_forandring", height = "430px")),
      uiOutput("forandring_forklaringer")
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
        "Indtil da viser figuren fordelingen for de valgte arbejdssteder."
      )))
    }
    for (f in k$fejl) beskeder <- c(beskeder, list(tags$p(class = "besked besked-fejl", role = "alert", f)))
    for (a in k$advarsler) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", a)))
    udv <- udvidelsesbesked(placering())
    if (!is.na(udv)) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", udv)))
    tagList(beskeder)
  })

  output$placeringer <- renderUI({
    pl <- placering()
    raekker <- purrr::map(seq_len(nrow(pl)), \(i) {
      rk <- pl[i, ]
      tags$div(
        class = paste("placering", paste0("dim-", rk$dimension)),
        tags$div(class = "placering-dimension", rk$navn),
        tags$div(
          class = "placering-tal",
          if (is.na(rk$andel)) "–" else pct_dk(rk$andel)
        ),
        tags$div(
          class = "placering-tekst",
          tags$strong(if (is.na(rk$andel) || is.na(rk$p50)) rk$andel_navn else rk$overskrift),
          tags$span(
            if (is.na(rk$p50)) {
              "Ingen referencetal."
            } else if (is.na(rk$andel)) {
              paste0("Median i referencegruppen: ", pct_dk(rk$p50), ".")
            } else {
              paste0(stort_begyndelsesbogstav(rk$percentiltekst), ". Median ", pct_dk(rk$p50), ".")
            }
          )
        )
      )
    })
    tags$div(class = "placeringer", raekker)
  })

  # Færre tal på akserne, når figuren er smal (mobil).
  antal_brud <- function(id, bred, smal) {
    bredde <- session$clientData[[paste0("output_", id, "_width")]]
    if (isTRUE(bredde < 520)) smal else bred
  }

  output$figur_placering <- renderPlot(
    {
      figur_placering(placering(), n_brud = antal_brud("figur_placering", 6, 4))
    },
    alt = reactive(alt_placering(placering())),
    res = 96
  )

  output$forklaringer <- renderUI({
    pl <- placering()
    if (all(is.na(pl$andel))) return(NULL)
    tags$div(
      class = "forklaringer",
      tags$h3("Forklaring"),
      purrr::map(seq_len(nrow(pl)), \(i) tags$p(placeringstekst(pl[i, ])))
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

  output$figur_forandring <- renderPlot(
    {
      fp <- forandringsplacering()
      req(any(!is.na(fp$p50)))
      figur_forandring(fp, n_brud = antal_brud("figur_forandring", 7, 4))
    },
    alt = reactive({
      fp <- forandringsplacering()
      if (all(is.na(fp$p50))) "" else alt_forandring(fp)
    }),
    res = 96
  )

  output$forandring_forklaringer <- renderUI({
    fp <- forandringsplacering() |> filter(!is.na(p50))
    if (nrow(fp) == 0) return(NULL)
    tags$div(
      class = "forklaringer",
      purrr::map(seq_len(nrow(fp)), \(i) {
        rk <- fp[i, ]
        tags$p(paste0(
          etiket("dimension", rk$dimension), ": blandt ", rk$gruppe_tekst, " ændrede andelen sig med ",
          pp_dk(rk$p50), " fra ", AAR_FRA, " til ", AAR_TIL, " for den midterste arbejdsplads (medianen). ",
          "Den midterste halvdel ændrede sig mellem ", pp_dk(rk$p25), " og ", pp_dk(rk$p75), "."
        ))
      })
    )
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
