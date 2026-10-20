# Fælles opsætning for testene. testthat kører filer, der begynder med
# "helper", før selve testene.

projekt_rod <- normalizePath(file.path(testthat::test_path(), "..", ".."))

kilde <- function(fil) source(file.path(projekt_rod, "R", fil), encoding = "UTF-8")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
})

source(file.path(projekt_rod, "R", "indlaes.R"), encoding = "UTF-8")
indlaes_faelles(file.path(projekt_rod, "R"))
kilde("eksport.R")
kilde("aggregering.R")

#' Et lille syntetisk panel af arbejdssteder (sandheden i testene).
lav_testpanel <- function(n_steder = 400L, seed = 1L) {
  withr::with_seed(seed, {
    steder <- tibble(
      arbejdssted_id = seq_len(n_steder),
      branche = sample(BRANCHER$branche[BRANCHER$branche != "X"], n_steder, replace = TRUE),
      region = sample(REGIONER$region, n_steder, replace = TRUE),
      sektor = sample(SEKTORER$sektor, n_steder, replace = TRUE),
      log_str = rnorm(n_steder, log(70), 0.6),
      p_kv = runif(n_steder, 0.02, 0.95),
      p_sen = runif(n_steder, 0.01, 0.45),
      p_indv = runif(n_steder, 0, 0.3)
    )
    tidyr::expand_grid(arbejdssted_id = steder$arbejdssted_id, aar = AAR) |>
      left_join(steder, by = "arbejdssted_id") |>
      mutate(
        antal_ansatte = pmax(1L, as.integer(round(exp(log_str + rnorm(n(), 0, 0.15))))),
        antal_kvinder = rbinom(n(), antal_ansatte, p_kv),
        antal_seniorer = rbinom(n(), antal_ansatte, pmin(p_sen + 0.01 * (aar - AAR_FRA), 0.9)),
        antal_indvandrere = rbinom(n(), antal_ansatte, pmin(p_indv + 0.008 * (aar - AAR_FRA), 0.9))
      ) |>
      select(arbejdssted_id, aar, branche, sektor, region,
             antal_ansatte, antal_kvinder, antal_seniorer, antal_indvandrere)
  })
}

#' Mikrodata (personer, job og arbejdssteder) i registerlignende form, der
#' summerer præcis til `panel`. Indeholder bevidst bijob, dubletter, DB07-koder
#' uden foranstillet nul og sektorkoder som tal.
lav_mikrodata <- function(panel, seed = 2L) {
  withr::with_seed(seed, {
    personer <- panel |>
      mutate(n = antal_ansatte) |>
      tidyr::uncount(n, .id = "nr") |>
      group_by(arbejdssted_id, aar) |>
      mutate(
        raek_sen = sample(n()),
        raek_indv = sample(n())
      ) |>
      ungroup() |>
      mutate(
        PNR = paste(arbejdssted_id, aar, nr, sep = "_"),
        KOEN = if_else(nr <= antal_kvinder, 2L, 1L),
        ALDER = if_else(raek_sen <= antal_seniorer, sample(55:67, n(), TRUE), sample(18:54, n(), TRUE)),
        IE_TYPE = if_else(raek_indv <= antal_indvandrere, sample(2:3, n(), TRUE), 1L)
      )

    job_primaer <- personer |> transmute(PNR, LBNR = arbejdssted_id, AAR = aar, JOBTYPE = "primaer")
    # Samme person to gange på samme arbejdssted (skal kun tælle én gang).
    dubletter <- job_primaer |> slice_sample(prop = 0.01)
    # Bijob på et andet arbejdssted (skal ikke tælle, når kun primære job medtages).
    bijob <- job_primaer |>
      slice_sample(prop = 0.03) |>
      mutate(LBNR = (LBNR %% max(panel$arbejdssted_id)) + 1L, JOBTYPE = "bijob")

    noegle <- BRANCHER |> filter(!is.na(db07_fra))
    sted <- panel |>
      distinct(arbejdssted_id, aar, branche, sektor, region) |>
      left_join(noegle |> select(branche, db07_fra), by = "branche") |>
      mutate(
        # 6-cifret DB07-kode gemt som tal: "011100" bliver til 11100.
        DB07 = as.integer(db07_fra * 10000L + 100L),
        SEKTOR = if_else(sektor == "offentlig", sample(c(1L, 2L), n(), TRUE), 3L),
        KOMMUNE = map_chr(region, \(r) as.character(sample(KOMMUNE_REGION$kommune[KOMMUNE_REGION$region == r], 1)))
      ) |>
      transmute(LBNR = arbejdssted_id, AAR = aar, DB07, SEKTOR, KOMMUNE)

    list(
      job = bind_rows(job_primaer, dubletter, bijob),
      person = personer |> distinct(PNR, AAR = aar, KOEN, ALDER, IE_TYPE),
      arbejdssted = sted
    )
  })
}
