# Referencegrupper og udvidelse (R/referencegruppe.R).

#' En lille tabel med offentliggjorte celler for én dimension.
celle <- function(branche = ALLE, stoerrelse = ALLE, sektor = ALLE, region = ALLE, p50 = 50) {
  tibble(aar = 2022L, dimension = "kvinder", branche = branche, stoerrelse = stoerrelse,
         sektor = sektor, region = region, n_arbejdssteder = 100L, p50 = p50)
}

valg <- list(branche = "G", stoerrelse = "100-249", sektor = "privat", region = "nordjylland")

test_that("den ønskede gruppe bruges, når den findes", {
  tabel <- bind_rows(celle("G", "100-249", "privat", "nordjylland", p50 = 1), celle(p50 = 9))
  fundet <- find_referencegruppe(tabel, valg)
  expect_equal(fundet$p50, 1)
  expect_false(fundet$udvidet)
  expect_equal(fundet$udvidede_variable, "")
})

test_that("gruppen udvides i den faste rækkefølge", {
  # Kun branche + sektor og hele landet findes: trin 4 vælges.
  tabel <- bind_rows(celle("G", sektor = "privat", p50 = 4), celle("G", p50 = 5), celle(p50 = 9))
  fundet <- find_referencegruppe(tabel, valg)
  expect_equal(fundet$p50, 4)
  expect_true(fundet$udvidet)
  expect_equal(fundet$udvidede_variable, "stoerrelse+region")
  expect_equal(navngiv_udvidelse(fundet$udvidede_variable), "størrelse og region")

  # Branche + størrelse + sektor går forud for branche + sektor + region.
  tabel2 <- bind_rows(
    celle("G", "100-249", "privat", ALLE, p50 = 2),
    celle("G", ALLE, "privat", "nordjylland", p50 = 3)
  )
  expect_equal(find_referencegruppe(tabel2, valg)$p50, 2)

  # Uden branche: størrelse + sektor + region før sektor alene.
  tabel3 <- bind_rows(celle(ALLE, "100-249", "privat", "nordjylland", p50 = 6), celle(sektor = "privat", p50 = 8))
  expect_equal(find_referencegruppe(tabel3, valg)$p50, 6)

  # Til sidst hele landet.
  expect_equal(find_referencegruppe(celle(p50 = 9), valg)$p50, 9)
})

test_that("valgt 'alle' tæller ikke som udvidelse", {
  valg_alle <- list(branche = ALLE, stoerrelse = "100-249", sektor = ALLE, region = ALLE)
  tabel <- bind_rows(celle(stoerrelse = "100-249", p50 = 7), celle(p50 = 9))
  fundet <- find_referencegruppe(tabel, valg_alle)
  expect_equal(fundet$p50, 7)
  expect_false(fundet$udvidet)
  # Dublerede trin fjernes, når brugeren har valgt alle.
  noegler <- udvidelsesnoegler(valg_alle)
  expect_equal(anyDuplicated(noegler[GRUPPERINGER]), 0L)
})

test_that("udvidelsestrinene begynder med den fulde gruppe og slutter med hele landet", {
  expect_equal(UDVIDELSESTRIN[[1]], GRUPPERINGER)
  expect_length(UDVIDELSESTRIN[[length(UDVIDELSESTRIN)]], 0)
  expect_true(all(purrr::map_lgl(UDVIDELSESTRIN, \(t) all(t %in% GRUPPERINGER))))
})

test_that("beskrivelse af en gruppe i ord", {
  expect_equal(
    beskriv_gruppe("G", "50-99", "privat", "nordjylland"),
    "arbejdssteder i branchen Handel, i privat sektor, med 50–99 ansatte, i Region Nordjylland"
  )
  expect_match(beskriv_gruppe(ALLE, ALLE, ALLE, ALLE), "i alle brancher.*i hele landet")
})
