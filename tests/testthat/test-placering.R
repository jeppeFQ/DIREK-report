# Placering af en arbejdsplads (R/placering.R).

test_that("intervallet følger percentilerne, og grænserne tæller opad", {
  p <- c(10, 20, 30, 40, 50)
  vaerdier <- c(5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55)
  forventet <- c(0L, 1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 5L)
  expect_equal(placer_interval(vaerdier, p[1], p[2], p[3], p[4], p[5]), forventet)
  expect_equal(nrow(INTERVALLER), 6)
})

test_that("indtastningen kontrolleres", {
  expect_equal(valider_antal(NA)$fejl, "Angiv antal ansatte.")
  expect_length(valider_antal(0)$fejl, 1)
  expect_length(valider_antal(10.5)$fejl, 1)
  expect_length(valider_antal(100, kvinder = 101)$fejl, 1)
  expect_length(valider_antal(100, seniorer = -1)$fejl, 1)
  ok <- valider_antal(100, 40, 20, 10)
  expect_length(ok$fejl, 0)
  expect_length(ok$advarsler, 0)
  lille <- valider_antal(30, 10, 5, 2)
  expect_length(lille$fejl, 0)
  expect_match(lille$advarsler, "under 50 ansatte")
})

test_that("andele og ønsket gruppe", {
  a <- beregn_andele(200, kvinder = 50, seniorer = NA, indvandrere = 2)
  expect_equal(a$andel, c(25, NA, 1))
  expect_equal(oensket_gruppe("G", "privat", "nordjylland", 120)$stoerrelse, "100-249")
  # Under 50 ansatte sammenlignes med den mindste størrelseskategori.
  expect_equal(oensket_gruppe("G", "privat", "nordjylland", 12)$stoerrelse, STOERRELSER$stoerrelse[1])
})

test_that("placeringen bruger referencetallene for den fundne gruppe", {
  panel <- lav_testpanel(n_steder = 500L, seed = 5L)
  ref <- byg_eksport(panel)$referencetal
  valg <- oensket_gruppe(ALLE, "privat", ALLE, 150)
  pl <- beregn_placering(ref, AAR_TIL, valg, beregn_andele(150, 60, 30, 15))
  expect_equal(pl$dimension, DIMENSIONER$dimension)
  forventet <- ref |>
    filter(aar == AAR_TIL, branche == ALLE, stoerrelse == "100-249", sektor == "privat", region == ALLE)
  if (nrow(forventet) == 3) {
    sammen <- inner_join(pl, forventet, by = "dimension", suffix = c("", "_ref"))
    expect_equal(sammen$p50, sammen$p50_ref)
    expect_false(any(sammen$udvidet))
  }
  expect_equal(pl$andel, c(40, 20, 10))
  expect_equal(pl$interval, placer_interval(pl$andel, pl$p10, pl$p25, pl$p50, pl$p75, pl$p90))
  tekst <- placeringstekst(pl[1, ])
  expect_match(tekst, "Jeres kvindeandel er 40")
  expect_match(tekst, "mandsdominerede")
})

test_that("forandringen placeres blandt arbejdssteder med samme udgangspunkt", {
  panel <- lav_testpanel(n_steder = 500L, seed = 6L)
  f <- byg_eksport(panel)$forandring
  valg <- list(branche = ALLE, stoerrelse = "50-99", sektor = ALLE, region = ALLE)
  fp <- beregn_forandringsplacering(
    f, AAR_FRA, AAR_TIL, valg,
    andele_start = beregn_andele(80, 8, 4, 0),
    andele_slut = beregn_andele(90, 27, 9, 9)
  )
  # Kvinder 10 % -> 30 %, seniorer 5 % -> 10 %, indvandrere 0 % -> 10 %.
  expect_equal(fp$forandring, c(20, 5, 10))
  expect_equal(fp$udgangspunkt_jer, c("lav", "mellem", "lav"))
  expect_match(forandringstekst(fp[1, ], AAR_FRA, AAR_TIL), "er steget 20,0")
})
