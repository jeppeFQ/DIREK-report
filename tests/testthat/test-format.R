# Danske talformater.

nb <- " "

test_that("tal_dk bruger decimalkomma, tusindtalspunktum og minustegn", {
  expect_equal(tal_dk(1234.5, 1), "1.234,5")
  expect_equal(tal_dk(1234567), "1.234.567")
  expect_equal(tal_dk(-3), "−3")
  expect_equal(tal_dk(0.04, 1), "0,0")
  # Små negative tal, der afrundes til nul, får ikke minus.
  expect_equal(tal_dk(-0.04, 1), "0,0")
  expect_equal(tal_dk(NA_real_), NA_character_)
})

test_that("pct_dk og pp_dk har hårdt mellemrum og fortegn", {
  expect_equal(pct_dk(23.4), paste0("23", nb, "%"))
  expect_equal(pct_dk(23.46, 1), paste0("23,5", nb, "%"))
  expect_equal(pp_dk(3.21), paste0("+3,2", nb, "procentpoint"))
  expect_equal(pp_dk(-1), paste0("−1,0", nb, "procentpoint"))
  expect_equal(pp_dk(0.01), paste0("0,0", nb, "procentpoint"))
  expect_equal(pp_dk(2, fortegn = FALSE), paste0("2,0", nb, "procentpoint"))
  expect_equal(pct_dk(c(1, NA)), c(paste0("1", nb, "%"), NA))
})

test_that("antal, dato og opremsning", {
  expect_equal(antal_dk(7225), "7.225")
  expect_equal(dato_dk("2026-10-07"), "7. oktober 2026")
  expect_equal(opremsning(c("a", "b", "c")), "a, b og c")
  expect_equal(opremsning("a"), "a")
  expect_equal(stort_begyndelsesbogstav("under 20 %"), "Under 20 %")
})
