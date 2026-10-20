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
sektor_valg <- valg_liste(SEKTORER, "sektor", "Begge sektorer")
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
    selectInput("aar", "År", choices = rev(AAR), selected = AAR_TIL),
    selectizeInput("branche", "Branche", choices = branche_valg, selected = ALLE),
    selectInput("sektor", "Sektor", choices = sektor_valg, selected = ALLE),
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
      "Gruppens udvikling",
      tags$p(
        class = "fane-intro",
        paste0(
          "Sådan har fordelingen i referencegruppen udviklet sig fra ", AAR_FRA, " til ", AAR_TIL,
          ". Båndene viser de midterste 80\u00a0% og den midterste halvdel; linjen er medianen."
        )
      ),
      tags$div(class = "figur-ramme", plotOutput("figur_udvikling", height = "340px")),
      uiOutput("udvikling_tekst")
    ),
    nav_panel(
      "Jeres udvikling",
      tags$p(
        class = "fane-intro",
        "Sammenlign jeres udvikling med udviklingen på arbejdssteder, der lignede jer i startåret. ",
        "Angiv tallene for et tidligere år."
      ),
      tags$div(
        class = "tidligere-felter",
        uiOutput("aar_fra_valg"),
        antal_input("ansatte_fra", "Antal ansatte dengang"),
        antal_input("kvinder_fra", "Antal kvinder dengang"),
        antal_input("seniorer_fra", "Antal på 55 år eller derover dengang"),
        antal_input("indvandrere_fra", "Antal med indvandrerbaggrund dengang")
      ),
      uiOutput("forandring_beskeder"),
      uiOutput("forandringer"),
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
    list(branche = input$branche, stoerrelse = stoerrelse, sektor = input$sektor, region = input$region)
  })

  andele <- reactive({
    a <- antal()
    if (is.na(a$ansatte) || length(kontrol()$fejl) > 0) {
      return(beregn_andele(1, NA, NA, NA) |> mutate(andel = NA_real_))
    }
    beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
  })

  placering <- reactive({
    beregn_placering(referencetal, as.integer(input$aar), valg(), andele())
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
        "Vælg branche, sektor og region, og indtast antal ansatte og antal i hver gruppe. ",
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
        `Antal arbejdssteder` = paste("ca.", antal_dk(n_arbejdssteder)),
        `10. pct.` = pct_dk(p10, 1), `25. pct.` = pct_dk(p25, 1), Median = pct_dk(p50, 1),
        `75. pct.` = pct_dk(p75, 1), `90. pct.` = pct_dk(p90, 1),
        Jer = if_else(is.na(andel), "–", pct_dk(andel, 1))
      )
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

  # Gruppens udvikling -------------------------------------------------------------

  udvikling <- reactive({
    brugt <- placering() |>
      filter(!is.na(p50)) |>
      select(dimension, all_of(GRUPPERINGER))
    referencetal |> inner_join(brugt, by = c("dimension", GRUPPERINGER))
  })

  output$figur_udvikling <- renderPlot(
    {
      jer <- andele() |> mutate(aar = as.integer(input$aar))
      figur_udvikling(udvikling(), jer = jer)
    },
    alt = reactive(alt_udvikling(
      udvikling(),
      "Figur med tre paneler, der viser referencegruppens fordeling år for år."
    )),
    res = 96
  )

  output$udvikling_tekst <- renderUI({
    u <- udvikling()
    if (nrow(u) == 0) return(NULL)
    tekster <- u |>
      arrange(match(dimension, DIMENSIONER$dimension), aar) |>
      summarise(
        tekst = paste0(
          etiket("dimension", first(dimension)), ": medianen gik fra ",
          pct_dk(first(p50)), " i ", first(aar), " til ", pct_dk(last(p50)), " i ", last(aar), "."
        ),
        .by = dimension
      )
    tags$div(class = "forklaringer", purrr::map(tekster$tekst, tags$p))
  })

  # Jeres udvikling ------------------------------------------------------------------

  output$aar_fra_valg <- renderUI({
    aar_til <- as.integer(input$aar)
    muligheder <- aar_til - HORISONTER
    muligheder <- muligheder[muligheder >= AAR_FRA]
    if (length(muligheder) == 0) {
      return(tags$p(class = "besked besked-info", "Vælg et senere år for at sammenligne med et tidligere år."))
    }
    selectInput("aar_fra", "Tidligere år", choices = muligheder, selected = muligheder[1])
  })

  antal_fra <- reactive({
    list(
      ansatte = input$ansatte_fra, kvinder = input$kvinder_fra,
      seniorer = input$seniorer_fra, indvandrere = input$indvandrere_fra
    )
  }) |> debounce(400)

  forandringsplacering <- reactive({
    a <- antal()
    f <- antal_fra()
    req(input$aar_fra)
    if (is.na(a$ansatte) || is.na(f$ansatte)) return(NULL)
    if (length(kontrol()$fejl) > 0) return(NULL)
    if (length(valider_antal(f$ansatte, f$kvinder, f$seniorer, f$indvandrere)$fejl) > 0) return(NULL)
    valg_start <- valg()
    valg_start$stoerrelse <- stoerrelse_kategori(max(f$ansatte, MIN_ANSATTE))
    beregn_forandringsplacering(
      forandring,
      aar_fra = as.integer(input$aar_fra), aar_til = as.integer(input$aar),
      valg_start = valg_start,
      andele_start = beregn_andele(f$ansatte, f$kvinder, f$seniorer, f$indvandrere),
      andele_slut = beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
    )
  })

  output$forandring_beskeder <- renderUI({
    f <- antal_fra()
    beskeder <- list()
    if (is.na(antal()$ansatte)) {
      beskeder <- c(beskeder, list(tags$p(class = "besked besked-info", "Indtast først jeres nuværende tal under Placering.")))
    } else if (is.na(f$ansatte)) {
      beskeder <- c(beskeder, list(tags$p(class = "besked besked-info", "Indtast jeres tal for det tidligere år.")))
    } else {
      k <- valider_antal(f$ansatte, f$kvinder, f$seniorer, f$indvandrere)
      for (x in k$fejl) beskeder <- c(beskeder, list(tags$p(class = "besked besked-fejl", role = "alert", x)))
      for (x in k$advarsler) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", x)))
    }
    fp <- forandringsplacering()
    if (!is.null(fp)) {
      udv <- udvidelsesbesked(fp)
      if (!is.na(udv)) beskeder <- c(beskeder, list(tags$p(class = "besked besked-advarsel", udv)))
    }
    tagList(beskeder)
  })

  output$forandringer <- renderUI({
    fp <- forandringsplacering()
    if (is.null(fp)) return(NULL)
    tags$div(class = "placeringer", purrr::map(seq_len(nrow(fp)), \(i) {
      rk <- fp[i, ]
      tags$div(
        class = paste("placering", paste0("dim-", rk$dimension)),
        tags$div(class = "placering-dimension", rk$navn),
        tags$div(class = "placering-tal", if (is.na(rk$forandring)) "–" else tal_fortegn_dk(rk$forandring)),
        tags$div(
          class = "placering-tekst",
          tags$strong(if (is.na(rk$forandring) || is.na(rk$p50)) "Procentpoint" else rk$overskrift),
          tags$span(if (is.na(rk$p50)) "Ingen referencetal." else paste0("Ændring i procentpoint. Median ", tal_fortegn_dk(rk$p50), "."))
        )
      )
    }))
  })

  output$figur_forandring <- renderPlot(
    {
      fp <- forandringsplacering()
      req(fp)
      figur_forandring(fp, n_brud = antal_brud("figur_forandring", 7, 4))
    },
    alt = reactive({
      fp <- forandringsplacering()
      if (is.null(fp)) "" else alt_forandring(fp)
    }),
    res = 96
  )

  output$forandring_forklaringer <- renderUI({
    fp <- forandringsplacering()
    if (is.null(fp)) return(NULL)
    tags$div(
      class = "forklaringer",
      purrr::map(seq_len(nrow(fp)), \(i) tags$p(forandringstekst(fp[i, ], input$aar_fra, input$aar)))
    )
  })

  # Til automatiske tests (tests/browser): tallene bag visningen som JSON.
  output$testdata <- renderText({
    pl <- placering()
    # forandringsplacering() stopper med req(), når fanen ikke er åbnet.
    fp <- tryCatch(forandringsplacering(), error = function(e) NULL)
    jsonlite::toJSON(
      list(
        placering = pl |>
          select(dimension, andel, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
                 branche, stoerrelse, sektor, region, udvidet),
        forandring = if (!is.null(fp)) {
          fp |>
            select(dimension, forandring, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
                   branche, stoerrelse, sektor, region, udvidet, udgangspunkt_jer,
                   udg_steget, udg_faldet)
        }
      ),
      digits = NA, na = "null"
    )
  })
  outputOptions(output, "testdata", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
