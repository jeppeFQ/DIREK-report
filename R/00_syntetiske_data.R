# =============================================================================
# 00_syntetiske_data.R
# Laver SYNTETISKE referencetal i præcis samme format som 01_aggreger_dst.R.
#
# Scriptet opfinder et panel af arbejdssteder 2012-2022 (antal ansatte, kvinder,
# seniorer og indvandrere/efterkommere) og kører det gennem den samme
# aggregering og diskretionering som de rigtige tal (R/aggregering.R). Tallene
# er kun til at udvikle og afprøve siden. De ligner ikke de rigtige tal, og
# metadata.json får feltet "syntetisk": true, så siden viser et banner.
#
# Kør fra projektets rodmappe:   Rscript R/00_syntetiske_data.R
#
# Når de rigtige filer fra Danmarks Statistik lægges i data/, skal dette script
# ikke køres igen (det ville overskrive dem).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
})

for (fil in c("konstanter.R", "data.R", "eksport.R", "aggregering.R")) {
  source(file.path("R", fil), encoding = "UTF-8")
}

set.seed(2012)

# Opfundne parametre (ingen af dem er rigtige tal) ------------------------------
# vaegt: hvor mange arbejdssteder branchen får; kv/sen/indv: niveau for andelen
# af kvinder, seniorer og indvandrere på logit-skala; p_off: sandsynlighed for
# offentlig sektor.

branche_param <- tibble::tribble(
  ~branche, ~vaegt, ~kv,  ~sen, ~indv, ~p_off,
  "A",      0.40,  -1.3,  -1.0, -0.6,  0.02,
  "B",      0.10,  -1.8,  -1.0, -2.0,  0.05,
  "CA",     2.60,  -0.7,  -1.4, -1.0,  0.00,
  "CB",     0.25,   0.0,  -1.0, -1.6,  0.00,
  "CC",     1.00,  -1.0,  -1.0, -2.0,  0.00,
  "CD",     0.03,  -1.5,  -1.2, -2.5,  0.00,
  "CE",     0.50,  -0.6,  -1.2, -1.8,  0.00,
  "CF",     0.40,   0.1,  -1.6, -1.5,  0.00,
  "CG",     1.60,  -1.6,  -1.1, -1.3,  0.00,
  "CH",     1.70,  -1.8,  -1.1, -1.5,  0.00,
  "CI",     0.80,  -0.9,  -1.4, -1.7,  0.00,
  "CJ",     0.50,  -1.0,  -1.3, -1.8,  0.00,
  "CK",     2.50,  -1.6,  -1.2, -1.9,  0.00,
  "CL",     0.35,  -1.7,  -1.2, -1.9,  0.00,
  "CM",     1.00,  -1.1,  -1.1, -1.8,  0.00,
  "D",      0.40,  -1.0,  -1.2, -2.6,  0.30,
  "E",      0.50,  -1.6,  -0.9, -2.0,  0.50,
  "F",      3.80,  -2.3,  -1.4, -1.6,  0.02,
  "G",      12.5,  -0.1,  -1.9, -2.0,  0.00,
  "H",      4.40,  -1.5,  -1.1, -1.3,  0.08,
  "I",      2.30,   0.3,  -2.6, -0.8,  0.02,
  "JA",     1.30,   0.0,  -1.7, -2.6,  0.15,
  "JB",     0.25,  -0.7,  -1.5, -2.2,  0.00,
  "JC",     1.40,  -1.1,  -2.1, -2.0,  0.02,
  "K",      2.60,   0.0,  -1.4, -2.8,  0.00,
  "L",      0.90,  -0.4,  -0.9, -2.0,  0.10,
  "MA",     2.80,  -0.2,  -1.5, -2.3,  0.05,
  "MB",     0.70,   0.0,  -1.4, -1.5,  0.40,
  "MC",     0.90,   0.0,  -1.6, -1.6,  0.02,
  "N",      3.30,  -0.6,  -1.6, -0.7,  0.03,
  "O",      6.30,   0.4,  -0.8, -2.9,  0.97,
  "P",      19.9,   0.7,  -1.0, -2.9,  0.90,
  "QA",     2.00,   1.6,  -1.1, -2.1,  0.85,
  "QB",     14.9,   2.0,  -1.1, -2.2,  0.93,
  "R",      2.40,   0.1,  -1.3, -2.3,  0.45,
  "S",      1.80,   0.5,  -1.1, -1.8,  0.15,
  "X",      0.05,  -0.3,  -1.4, -1.8,  0.10
)

region_param <- tibble::tribble(
  ~region,       ~vaegt, ~sen,  ~indv,
  "hovedstaden",  0.31,  -0.25,  0.55,
  "sjaelland",    0.14,   0.15, -0.05,
  "syddanmark",   0.22,   0.00,  0.00,
  "midtjylland",  0.22,   0.00, -0.10,
  "nordjylland",  0.11,   0.15, -0.45
)

stopifnot(
  setequal(branche_param$branche, BRANCHER$branche),
  setequal(region_param$region, REGIONER$region)
)

# Arbejdssteder ---------------------------------------------------------------------

n_steder <- 12000L

steder <- tibble(
  arbejdssted_id = seq_len(n_steder),
  branche = sample(branche_param$branche, n_steder, replace = TRUE, prob = branche_param$vaegt),
  region = sample(region_param$region, n_steder, replace = TRUE, prob = region_param$vaegt),
  livsforloeb = sample(c("hele", "ny", "lukker"), n_steder, replace = TRUE, prob = c(0.82, 0.10, 0.08)),
  start = if_else(livsforloeb == "ny", sample(2013:2022, n_steder, replace = TRUE), AAR_FRA),
  slut = if_else(livsforloeb == "lukker", sample(2012:2021, n_steder, replace = TRUE), AAR_TIL),
  log_str = rnorm(n_steder, log(95), 0.85),
  vaekst = rnorm(n_steder, 0, 0.025),
  re_kv = rnorm(n_steder, 0, 0.9),
  re_sen = rnorm(n_steder, 0, 0.5),
  re_indv = rnorm(n_steder, 0, 0.9),
  tr_kv = rnorm(n_steder, 0, 0.02),
  tr_sen = rnorm(n_steder, 0, 0.03),
  tr_indv = rnorm(n_steder, 0, 0.04),
  # Nogle arbejdssteder får et skift i én dimension (giver "gode eksempler").
  skift_dim = sample(c(NA, DIMENSIONER$dimension), n_steder, replace = TRUE,
                     prob = c(0.94, 0.02, 0.02, 0.02)),
  skift_aar = sample(2014:2020, n_steder, replace = TRUE),
  skift_str = sample(c(-1.2, 1.2), n_steder, replace = TRUE)
) |>
  left_join(branche_param |> select(branche, kv, sen, indv, p_off), by = "branche") |>
  left_join(region_param |> select(region, sen_reg = sen, indv_reg = indv), by = "region") |>
  mutate(
    sektor = if_else(runif(n_steder) < p_off, "offentlig", "privat"),
    log_str = pmax(log_str, log(20))
  )

# Panel ------------------------------------------------------------------------------

rampe <- function(aar, skift_aar) pmin(pmax((aar - skift_aar + 1) / 2, 0), 1)

panel <- tidyr::expand_grid(arbejdssted_id = steder$arbejdssted_id, aar = AAR) |>
  left_join(steder, by = "arbejdssted_id") |>
  filter(aar >= start, aar <= slut) |>
  group_by(arbejdssted_id) |>
  mutate(tilfaeldig_gang = cumsum(rnorm(n(), 0, 0.06))) |>
  ungroup() |>
  mutate(
    t = aar - AAR_FRA,
    antal_ansatte = pmax(1L, as.integer(round(exp(log_str + vaekst * t + tilfaeldig_gang)))),
    log_rel = log(antal_ansatte / 100),
    eta_kv = kv + re_kv + (0.004 + tr_kv) * t + rnorm(n(), 0, 0.06) +
      if_else(skift_dim %in% "kvinder", skift_str * rampe(aar, skift_aar), 0),
    eta_sen = sen + sen_reg + re_sen + (0.04 + tr_sen) * t - 0.15 * log_rel + rnorm(n(), 0, 0.06) +
      if_else(skift_dim %in% "seniorer", abs(skift_str) * rampe(aar, skift_aar), 0),
    eta_indv = indv - 0.7 + indv_reg + re_indv + (0.055 + tr_indv) * t + 0.12 * log_rel + rnorm(n(), 0, 0.06) +
      if_else(skift_dim %in% "indvandrere", abs(skift_str) * rampe(aar, skift_aar), 0),
    antal_kvinder = rbinom(n(), antal_ansatte, plogis(eta_kv)),
    antal_seniorer = rbinom(n(), antal_ansatte, plogis(eta_sen)),
    antal_indvandrere = rbinom(n(), antal_ansatte, plogis(eta_indv))
  ) |>
  select(
    arbejdssted_id, aar, branche, sektor, region,
    antal_ansatte, antal_kvinder, antal_seniorer, antal_indvandrere
  )

# Aggregering og eksport (samme kode som for de rigtige tal) --------------------------

eksport <- byg_eksport(panel)

metadata <- skriv_eksport(
  eksport,
  mappe = "data",
  syntetisk = TRUE,
  kilde = "Syntetiske tal dannet af R/00_syntetiske_data.R. Tallene er ikke rigtige.",
  ekstra = list(
    beskrivelse = paste(
      "Foreløbige, syntetiske tal til udvikling og afprøvning af siden.",
      "De erstattes af aggregerede tal fra Danmarks Statistik (R/01_aggreger_dst.R)."
    )
  )
)

message(
  "Skrev syntetiske tal til data/: ",
  metadata$raekker$referencetal, " rækker i referencetal.csv og ",
  metadata$raekker$forandring, " rækker i forandring.csv."
)
