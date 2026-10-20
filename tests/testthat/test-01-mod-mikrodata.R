# R/01_aggreger_dst.R afprøvet mod syntetiske mikrodata i DuckDB.
#
# Testen laver registerlignende Parquet-filer (job, personer og arbejdssteder)
# ud fra et kendt panel, kører 01-scriptet på dem gennem DuckDB og dbplyr og
# sammenligner resultatet med den samme aggregering lavet direkte i R på
# panelet. Dermed afprøves både oversættelsen til SQL og opbygningen af
# arbejdssteder pr. år (dubletter, bijob, DB07-koder og sektorkoder).

skip_if_not_installed("duckdb")
skip_if_not_installed("dbplyr")

skriv_parquet <- function(df, fil) {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "df", df)
  DBI::dbExecute(con, sprintf("COPY df TO '%s' (FORMAT PARQUET)", fil))
}

test_that("01_aggreger_dst.R giver de samme tal som aggregeringen i R", {
  panel <- lav_testpanel(n_steder = 400L, seed = 1L)
  mikro <- lav_mikrodata(panel, seed = 2L)

  mappe <- withr::local_tempdir()
  for (navn in names(mikro)) {
    dir.create(file.path(mappe, navn))
    skriv_parquet(mikro[[navn]], file.path(mappe, navn, "del-1.parquet"))
  }

  # Scriptet indlæses fra projektets rodmappe (det bruger stier som "R/...").
  miljoe <- new.env()
  withr::with_dir(projekt_rod, sys.source(file.path("R", "01_aggreger_dst.R"), envir = miljoe, keep.source = FALSE))

  konfig <- miljoe$KONFIG
  konfig$ud_mappe <- file.path(mappe, "ud")
  konfig$intern_mappe <- file.path(mappe, "intern")
  konfig$duckdb <- list(fil = ":memory:", threads = 2L, memory_limit = "2GB", temp_directory = NULL)
  konfig$filer <- list(
    job = file.path(mappe, "job", "*.parquet"),
    person = file.path(mappe, "person", "*.parquet"),
    arbejdssted = file.path(mappe, "arbejdssted", "*.parquet")
  )
  konfig$variable$job[["jobtype"]] <- "JOBTYPE"
  konfig$variable$arbejdssted[c("branche", "sektor", "kommune")] <- c("DB07", "SEKTOR", "KOMMUNE")
  konfig$koder$jobtyper <- "primaer"
  konfig$koder$offentlig_sektor <- c(1L, 2L)
  konfig$branche_kodning <- "db07"

  # Konfigurationen med TODO'er afvises.
  expect_error(miljoe$tjek_konfiguration(miljoe$KONFIG), "Udfyld")

  # Kontroludskriften fra scriptet vises ikke i testen.
  withr::with_dir(projekt_rod, utils::capture.output(suppressMessages(miljoe$koer_01(konfig))))

  # Kun de aggregerede filer ligger i mappen til hjemtagelse.
  expect_setequal(list.files(konfig$ud_mappe), unname(FILNAVNE))
  expect_true(file.exists(file.path(konfig$intern_mappe, "fjernede_celler_MAA_IKKE_HJEMTAGES.csv")))
  meta <- laes_metadata(konfig$ud_mappe)
  expect_false(meta$syntetisk)

  fra_01 <- list(ref = laes_referencetal(konfig$ud_mappe), f = laes_forandring(konfig$ud_mappe))
  i_r <- byg_eksport(panel)
  forventet <- list(ref = i_r$referencetal, f = i_r$forandring)

  sammenlign <- function(a, b, noegler, tal) {
    expect_equal(nrow(a), nrow(b))
    sammen <- inner_join(a, b, by = noegler, suffix = c("_01", "_r"))
    expect_equal(nrow(sammen), nrow(b))
    expect_equal(sammen$n_arbejdssteder_01, sammen$n_arbejdssteder_r)
    for (kol in tal) {
      x <- sammen[[paste0(kol, "_01")]]
      y <- sammen[[paste0(kol, "_r")]]
      expect_equal(is.na(x), is.na(y), info = kol)
      # Afrunding kan i sjældne tilfælde falde forskelligt ud i SQL og R.
      afvigelse <- abs(x - y)
      expect_true(all(afvigelse <= 1 + 1e-9, na.rm = TRUE), info = kol)
      expect_gte(mean(afvigelse < 1e-9, na.rm = TRUE), 0.995)
    }
  }
  sammenlign(fra_01$ref, forventet$ref, NOEGLER$referencetal,
             c("gennemsnit", paste0("p", PERCENTILER), "andel_lav", "andel_hoej"))
  sammenlign(fra_01$f, forventet$f, NOEGLER$forandring,
             c("gennemsnit", paste0("p", PERCENTILER), "andel_steget", "andel_faldet"))
})
