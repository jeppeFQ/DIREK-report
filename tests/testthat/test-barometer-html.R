datamappe <- file.path(projekt_rod, "data")

test_that("båndene har de klasser, browsertesten bruger, og bjælkerne står rigtigt", {
  ref <- laes_referencetal(datamappe)
  f <- laes_forandring(datamappe)
  valg <- list(branche = ALLE, stoerrelse = ALLE, sektor = ALLE, region = ALLE)
  pl <- beregn_placering(ref, AAR_TIL, valg, beregn_andele(100, 40, 20, 10))
  ingen <- beregn_andele(1, NA, NA, NA) |> dplyr::mutate(andel = NA_real_)
  fp <- beregn_forandringsplacering(f, AAR_FRA, AAR_TIL, valg, ingen, ingen)

  html <- as.character(barometer_baand(pl, fp))
  expect_equal(lengths(regmatches(html, gregexpr('class="placering baand', html))), 3L)
  expect_equal(lengths(regmatches(html, gregexpr('class="placering-tal"', html))), 3L)
  # Prikken for kvinder står ved 40 % på aksen fra 0 til 100 %.
  expect_match(html, 'class="bjaelke-jer" style="left:40.00%"', fixed = TRUE)
  # Medianerne står i teksten, som browsertesten læser.
  for (m in pct_dk(pl$p50)) expect_match(html, m, fixed = TRUE)
})

test_that("forandringsaksen er symmetrisk og mindst 10 procentpoint", {
  expect_equal(forandring_skala(data.frame(p10 = -3, p90 = 4)), 10)
  expect_equal(forandring_skala(data.frame(p10 = -12.2, p90 = 19)), 20)
  expect_equal(akse_pct(c(-30, 0, 30), -20, 20), c(0, 50, 100))
})
