# Dataformat og validering (R/data.R) og filerne i data/.

datamappe <- file.path(projekt_rod, "data")

test_that("filerne i data/ har det fælles format og består valideringen", {
  ref <- laes_referencetal(datamappe)
  f <- laes_forandring(datamappe)
  m <- laes_metadata(datamappe)
  expect_equal(names(ref), names(SKEMA$referencetal))
  expect_equal(names(f), names(SKEMA$forandring))
  expect_type(m$syntetisk, "logical")
  expect_true(all(is.na(ref$n_arbejdssteder) | ref$n_arbejdssteder >= m$diskretion$min_arbejdssteder))
  # Hele landet findes for alle år og dimensioner (bruges af forsiden og siderne).
  expect_equal(nrow(hele_landet(ref)), dplyr::n_distinct(ref$aar) * nrow(DIMENSIONER))
  # Barometeret viser kun det seneste år.
  expect_true(all(ref$aar == AAR_TIL))
  expect_true(all(f$aar_fra == AAR_FRA & f$aar_til == AAR_TIL))
})

test_that("RDS-filer (appen) giver det samme som CSV-filerne", {
  mappe <- withr::local_tempdir()
  ref <- laes_referencetal(datamappe)
  saveRDS(ref, file.path(mappe, "referencetal.rds"))
  expect_identical(laes_referencetal(mappe), ref)
})

test_that("valideringen fanger fejl", {
  ref <- laes_referencetal(datamappe) |> head(50)
  expect_error(valider_referencetal(ref |> select(-p90)), class = "barometer_valideringsfejl")
  expect_error(valider_referencetal(ref |> mutate(region = "fyn")), "ukendte værdier")
  expect_error(valider_referencetal(bind_rows(ref, ref[1, ])), "dublerede")
  expect_error(valider_referencetal(ref |> mutate(p10 = p90)), "stigende")
  expect_error(valider_referencetal(ref |> mutate(aar = 2011L)), "perioden")
  expect_error(valider_metadata(list(syntetisk = NA)), "mangler")
})

test_that("banneret vises kun for syntetiske tal", {
  skip_if_not_installed("htmltools")
  source(file.path(projekt_rod, "R", "side.R"), encoding = "UTF-8")
  expect_match(as.character(syntetisk_banner(list(syntetisk = TRUE))), "syntetiske tal")
  expect_null(syntetisk_banner(list(syntetisk = FALSE)))
})

test_that("sektorer, der blot er en kopi af totalen, regnes ikke som tilgængelige", {
  ref <- laes_referencetal(datamappe)
  alle <- ref |> filter(sektor == ALLE)
  kopi <- dplyr::bind_rows(alle, alle |> mutate(sektor = "privat"))
  expect_identical(tilgaengelige_sektorer(kopi), character(0))
  egen <- dplyr::bind_rows(alle, alle |> mutate(sektor = "privat", gennemsnit = gennemsnit + 1))
  expect_identical(tilgaengelige_sektorer(egen), "privat")
})
