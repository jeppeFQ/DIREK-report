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

nul_til_na <- function(x) if (is.null(x)) NA else x

forventet <- purrr::map(tilfaelde, \(t) {
  a <- purrr::map(t$antal, nul_til_na)
  valg <- list(
    branche = t$branche, sektor = t$sektor, region = t$region,
    stoerrelse = stoerrelse_kategori(max(a$ansatte, MIN_ANSATTE))
  )
  pl <- beregn_placering(
    referencetal, as.integer(t$aar), valg,
    beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
  )
  ud <- list(
    navn = t$navn,
    placering = pl |>
      select(dimension, andel, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
             branche, stoerrelse, sektor, region, udvidet),
    vist = list(tal = pct_dk(pl$andel), median = pct_dk(pl$p50))
  )
  if (!is.null(t$antal_fra)) {
    f <- purrr::map(t$antal_fra, nul_til_na)
    valg_start <- valg
    valg_start$stoerrelse <- stoerrelse_kategori(max(f$ansatte, MIN_ANSATTE))
    fp <- beregn_forandringsplacering(
      forandring, as.integer(t$aar_fra), as.integer(t$aar), valg_start,
      andele_start = beregn_andele(f$ansatte, f$kvinder, f$seniorer, f$indvandrere),
      andele_slut = beregn_andele(a$ansatte, a$kvinder, a$seniorer, a$indvandrere)
    )
    ud$forandring <- fp |>
      select(dimension, forandring, n_arbejdssteder, p10, p25, p50, p75, p90, interval,
             branche, stoerrelse, sektor, region, udvidet, udgangspunkt_jer,
             udg_steget, udg_faldet)
  }
  ud
})

cat(jsonlite::toJSON(forventet, digits = NA, na = "null", auto_unbox = TRUE))
