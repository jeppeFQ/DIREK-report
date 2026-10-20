# Aggregering og diskretionering (R/aggregering.R).

#' Reference: percentil som gennemsnit af `vindue` værdier omkring placeringen
#' 1 + (n - 1) * p / 100, regnet direkte i R.
percentil_reference <- function(x, p, vindue = 5L) {
  x <- sort(x)
  n <- length(x)
  pos <- floor((150 + (n - 1) * p) / 100)
  start <- min(max(pos - (vindue - 1L) %/% 2L, 1L), n - (vindue - 1L))
  mean(x[start:(start + vindue - 1L)])
}

test_that("percentilerne er gennemsnit af fem arbejdssteder omkring placeringen", {
  panel <- lav_testpanel(n_steder = 300L, seed = 11L)
  lang <- andele_lang(panel)
  agg <- aggreger_niveau(
    lang, holdt = character(0), noegler = c("aar", "dimension"), vaerdi = "andel",
    taellinger = list(n_lav = rlang::expr(andel < graense_lav)), vindue = 5L
  )
  reference <- lang |>
    summarise(
      n = n(),
      p10 = percentil_reference(andel, 10), p25 = percentil_reference(andel, 25),
      p50 = percentil_reference(andel, 50), p75 = percentil_reference(andel, 75),
      p90 = percentil_reference(andel, 90),
      n_lav = sum(andel < graense_lav),
      .by = c(aar, dimension)
    )
  sammen <- inner_join(agg, reference, by = c("aar", "dimension"), suffix = c("", "_ref"))
  expect_equal(nrow(sammen), length(AAR) * nrow(DIMENSIONER))
  expect_equal(sammen$n_arbejdssteder, sammen$n)
  for (p in paste0("p", PERCENTILER)) {
    expect_equal(sammen[[p]], sammen[[paste0(p, "_ref")]], tolerance = 1e-9, info = p)
  }
  expect_equal(sammen$n_lav, sammen$n_lav_ref)
})

test_that("vinduet skubbes ind i enderne, så der altid er fem værdier", {
  # 20 værdier 1..20: 10. percentil ligger på plads 3 -> vindue 1..5 -> 3.
  expect_equal(percentil_reference(1:20, 10), 3)
  # 90. percentil på plads 18 -> vindue 16..20 -> 18.
  expect_equal(percentil_reference(1:20, 90), 18)
  df <- tibble(aar = 2012L, dimension = "kvinder", branche = "G", stoerrelse = "50-99",
               sektor = "privat", region = "hovedstaden", andel = as.numeric(1:20))
  agg <- aggreger_niveau(df, character(0), c("aar", "dimension"), "andel",
                         list(n_x = rlang::expr(andel < 0)), vindue = 5L)
  expect_equal(agg$p10, 3)
  expect_equal(agg$p50, percentil_reference(1:20, 50))
  expect_equal(agg$p90, 18)
})

test_that("andele af arbejdssteder skjules ved 1 eller 2 i tæller eller rest", {
  expect_equal(andel_med_diskretion(c(0, 1, 2, 3, 18, 19, 20), 20, 3),
               c(0, NA, NA, 15, NA, NA, 100))
})

test_that("byg_eksport fjerner små celler, afrunder antal og logger diskretionen", {
  panel <- lav_testpanel(n_steder = 400L, seed = 3L)
  eksport <- byg_eksport(panel)
  ref <- eksport$referencetal
  expect_true(all(ref$n_arbejdssteder >= DISKRETION$min_arbejdssteder))
  expect_true(all(ref$n_arbejdssteder %% DISKRETION$afrunding_antal == 0))
  expect_true(all(eksport$forandring$n_arbejdssteder >= DISKRETION$min_arbejdssteder))
  # Hele landet findes for alle år og dimensioner.
  hele <- ref |> hele_landet()
  expect_equal(nrow(hele), length(AAR) * nrow(DIMENSIONER))
  # Fjernede celler optræder ikke i den offentlige tabel, men i loggen.
  log <- eksport$diskretionering
  expect_true(all(log$celler_i_alt == log$celler_offentliggjort + log$celler_fjernet))
  expect_true(sum(log$celler_fjernet) > 0)
  fjernet <- eksport$fjernede_celler |> filter(tabel == "referencetal")
  expect_true(all(fjernet$n_arbejdssteder < DISKRETION$min_arbejdssteder))
  # Eksporten består valideringen.
  mappe <- withr::local_tempdir()
  expect_no_error(skriv_eksport(eksport, mappe, syntetisk = TRUE, kilde = "test"))
  expect_false(file.exists(file.path(mappe, "fjernede_celler.csv")))
  expect_equal(sort(list.files(mappe)), sort(unname(FILNAVNE)))
})

test_that("forandringer følger arbejdsstedet fra startåret til slutåret", {
  panel <- tibble(
    arbejdssted_id = 1L, aar = c(2012L, 2017L, 2022L), branche = "G", sektor = "privat",
    region = "hovedstaden", antal_ansatte = c(100L, 80L, 10L),
    antal_kvinder = c(10L, 20L, 5L), antal_seniorer = c(5L, 8L, 1L), antal_indvandrere = c(0L, 4L, 1L)
  )
  f <- forandringer_lang(panel, horisonter = c(5L, 10L))
  kv <- f |> filter(dimension == "kvinder") |> arrange(aar_fra, aar_til)
  # 2017 -> 2022 indgår (80 ansatte i 2017, 10 i 2022), og 2012 -> 2017 og 2012 -> 2022.
  expect_equal(nrow(kv), 3)
  expect_equal(kv$forandring[kv$aar_fra == 2012 & kv$aar_til == 2022], 50 - 10)
  expect_equal(kv$udgangspunkt[kv$aar_fra == 2012 & kv$aar_til == 2022], "lav")
  expect_equal(kv$stoerrelse[kv$aar_fra == 2012 & kv$aar_til == 2017], "100-249")
})
