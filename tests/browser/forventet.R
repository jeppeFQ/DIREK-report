# =============================================================================
# forventet.R
# De tal, barometeret skal vise i testtilfældene i tests/browser/tilfaelde.json,
# beregnet direkte med funktionerne i R/ og tallene i data/.
#
# Bruges af tests/browser/test_barometer.py:
#   Rscript tests/browser/forventet.R > forventet.json
# =============================================================================

suppressPackageStartupMessages(library(dplyr))
source("R/indlaes.R", encoding = "UTF-8")
indlaes_faelles("R")

referencetal <- laes_referencetal("data")
forandring <- laes_forandring("data")
tilfaelde <- jsonlite::read_json("tests/browser/tilfaelde.json", simplifyVector = FALSE)

# Barometeret viser kun sektorvalget, når referencetallene kan skelne mellem
# sektorerne (se tilgaengelige_sektorer() i R/data.R). Ellers bruger appen
# begge sektorer, og det samme gør de forventede tal her.
sektorer_i_data <- tilgaengelige_sektorer(referencetal)
brugt_sektor <- function(s) if (s %in% sektorer_i_data) s else ALLE

nul_til_na <- function(x) if (is.null(x)) NA else x

forventet <- purrr::map(tilfaelde, \(t) {
  a <- purrr::map(t$antal, nul_til_na)
  valg <- list(
    branche = t$branche, sektor = brugt_sektor(t$sektor), region = t$region,
    stoerrelse = stoerrelse_kategori(max(a$ansatte, MIN_ANSATTE))
  )
  pl <- beregn_placering(
    referencetal, AAR_TIL, valg,
    beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
  )
  ud <- list(
    navn = t$navn,
    placering = pl |>
      select(dimension, andel, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
             branche, stoerrelse, sektor, region, udvidet),
    vist = list(tal = pct_dk(pl$andel), median = pct_dk(pl$p50))
  )
  # Fanen "Forandring 2014-2024": fordelingen af ændringerne for gruppen.
  ingen <- beregn_andele(1, NA, NA, NA) |> mutate(andel = NA_real_)
  fp <- beregn_forandringsplacering(forandring, AAR_FRA, AAR_TIL, valg, ingen, ingen)
  ud$forandring <- fp |>
    select(dimension, n_arbejdssteder, p10, p25, p50, p75, p90,
           branche, stoerrelse, sektor, region, udvidet)
  ud
})

cat(jsonlite::toJSON(forventet, digits = NA, na = "null", auto_unbox = TRUE))
