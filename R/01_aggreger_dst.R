# =============================================================================
# 01_aggreger_dst.R
# Køres i Danmarks Statistiks Forskermaskine. Danner de aggregerede
# referencetal til Diversitetsbarometeret ud fra registrene og skriver KUN
# aggregerede, diskretionerede tabeller i det fælles format (se R/data.R).
#
# Scriptet er en SKABELON: registerstier, variabelnavne og koder står som
# TODO i konfigurationen herunder og skal tilpasses projektets data, før det
# kan køres. Selve beregningen (R/aggregering.R) er den samme, som laver de
# syntetiske tal, og den er afprøvet mod syntetiske mikrodata i DuckDB
# (tests/testthat/test-01-mod-mikrodata.R).
#
# Sådan bruges det
#   1. Kopiér mappen R/ ind i projektmappen i Forskermaskinen.
#   2. Udfyld KONFIG herunder (alle TODO'er).
#   3. Kør fra projektmappen:  Rscript R/01_aggreger_dst.R
#   4. Kontrollér udskriften og filerne i KONFIG$ud_mappe, og hjemtag dem
#      efter DST's procedure. Mappen KONFIG$intern_mappe må IKKE hjemtages.
#   5. Læg de hjemtagne filer i data/ i repoet. Banneret om syntetiske tal
#      forsvinder af sig selv, fordi metadata.json nu har "syntetisk": false.
#
# Diskretionering (DST's regler for hjemtagelse af analyseresultater)
#   * En celle (år x dimension x branche x størrelse x sektor x region)
#     offentliggøres kun med mindst DISKRETION$min_arbejdssteder arbejdssteder.
#     Mindre celler fjernes; i stedet findes de bredere celler, hvor
#     grupperingerne er lagt sammen (værdien "ALLE"). De er beregnet direkte
#     fra mikrodata og ikke ud fra de fjernede celler.
#   * Percentiler: hver percentil er gennemsnittet af de
#     DISKRETION$percentil_vindue arbejdssteder, der ligger tættest omkring
#     percentilens placering. Intet tal er dermed én arbejdsplads' værdi.
#     Minimum og maksimum beregnes ikke.
#   * Andele af arbejdssteder (under/over grænserne, steget/faldet mindst 10
#     procentpoint) skjules, hvis tælleren eller resten er 1 eller 2
#     arbejdssteder (DISKRETION$min_celle = 3).
#   * Antal arbejdssteder afrundes til nærmeste DISKRETION$afrunding_antal, så
#     fjernede celler ikke kan regnes ud fra de bredere celler.
#   * data/diskretionering.csv dokumenterer pr. tabel, periode, dimension og
#     niveau, hvor mange celler der er fjernet. Listen over de fjernede celler
#     med deres faktiske antal skrives kun til KONFIG$intern_mappe.
# =============================================================================

# ---- TILPAS HER ----------------------------------------------------------------

KONFIG <- list(
  # Hvor de færdige, aggregerede filer skrives (det er dem, der hjemtages).
  ud_mappe = "data_til_hjemtagelse",

  # Intern dokumentation, der IKKE må hjemtages.
  intern_mappe = "intern_dokumentation",

  # DuckDB. Sæt grænser for tråde og hukommelse af hensyn til de andre
  # brugere af serveren.
  duckdb = list(
    fil = ":memory:",          # TODO: evt. sti til en midlertidig .duckdb-fil
    threads = 4L,              # TODO
    memory_limit = "16GB",     # TODO
    temp_directory = NULL      # TODO: evt. mappe til midlertidige filer
  ),

  # Parquet-filer pr. register. Glob-mønstre er tilladt. Hvis filerne er
  # opdelt i mapper som aar=2012/, læses året derfra (hive-partitionering).
  filer = list(
    # TODO: Ansættelser i november: én række pr. person, arbejdssted og år
    #       (fx IDAN eller tilsvarende).
    job = "TODO/sti/til/novemberansaettelser/*.parquet",
    # TODO: Personoplysninger pr. person og år: køn, alder og herkomst (fx BEF).
    person = "TODO/sti/til/befolkning/*.parquet",
    # TODO: Arbejdssteder pr. år: branche, sektor og kommune (fx IDAS).
    arbejdssted = "TODO/sti/til/arbejdssteder/*.parquet"
  ),

  # Variabelnavne i registrene (højre side) og navnene i scriptet (venstre).
  variable = list(
    job = c(
      person_id = "PNR",            # TODO
      arbejdssted_id = "LBNR",      # TODO: arbejdsstedets nummer (rapporten bruger LBNR)
      aar = "AAR",                  # TODO
      jobtype = "TODO_JOBTYPE"      # TODO: fx stillingstype/bijob-indikator. Sæt til NA, hvis den ikke bruges.
    ),
    person = c(
      person_id = "PNR",            # TODO
      aar = "AAR",                  # TODO
      koen = "KOEN",                # TODO
      alder = "ALDER",              # TODO: alder ultimo november (eller tilsvarende)
      herkomst = "IE_TYPE"          # TODO
    ),
    arbejdssted = c(
      arbejdssted_id = "LBNR",      # TODO
      aar = "AAR",                  # TODO
      branche = "TODO_BRANCHE",     # TODO: DB07-branchekode for arbejdsstedet
      sektor = "TODO_SEKTOR",       # TODO: sektorkode for arbejdsstedet
      kommune = "TODO_KOMMUNE"      # TODO: arbejdsstedets kommune (3-cifret kode)
    )
  ),

  # Koder.
  koder = list(
    kvinde = 2L,                    # TODO: kontrollér (KOEN: 1 = mand, 2 = kvinde)
    senior_alder = 55L,             # Seniorer er 55 år og derover (rapportens afgrænsning)
    min_alder = NULL,               # TODO: kontrollér. Sæt fx 18L, hvis yngre ansatte ikke skal tælle med
                                    #       (rapporten skelner mellem 18-54 og 55+ år). NULL = alle aldre.
    indvandrer_efterkommer = c(2L, 3L), # TODO: kontrollér (IE_TYPE: 1 = dansk oprindelse, 2 = indvandrer, 3 = efterkommer)
    jobtyper = NULL,                # TODO: de jobtyper, der tæller som ansættelse; NULL = alle rækker
    offentlig_sektor = c("TODO")    # TODO: de sektorkoder, der er offentlig sektor
  ),

  # Hvordan branchevariablen oversættes til 36-grupperingen:
  #   "db07"     : DB07-kode (fx "471100"); de to første cifre (hovedgruppen)
  #                oversættes med BRANCHER i R/konstanter.R.
  #   "gruppe36" : variablen indeholder allerede bogstavkoden (A, B, CA, ...).
  branche_kodning = "db07"          # TODO
)

# ---- Herfra skal intet tilpasses -------------------------------------------------

suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
  library(dplyr)
  library(dbplyr)
  library(tidyr)
  library(purrr)
})

local({
  krav <- c(dplyr = "1.1.0", dbplyr = "2.3.0", tidyr = "1.2.0", purrr = "1.0.0", rlang = "1.1.0")
  for (pakke in names(krav)) {
    if (utils::packageVersion(pakke) < krav[[pakke]]) {
      stop(pakke, " skal mindst være version ", krav[[pakke]], call. = FALSE)
    }
  }
})

for (fil in c("konstanter.R", "data.R", "eksport.R", "aggregering.R")) {
  source(file.path("R", fil), encoding = "UTF-8")
}

#' Stop med en klar besked, hvis konfigurationen stadig har TODO'er.
tjek_konfiguration <- function(konfig) {
  vaerdier <- unlist(konfig, use.names = TRUE)
  todo <- names(vaerdier)[grepl("TODO", vaerdier, fixed = TRUE)]
  if (length(todo) > 0) {
    stop("Udfyld først disse felter i KONFIG: ", paste(todo, collapse = ", "), call. = FALSE)
  }
  invisible(konfig)
}

#' Åbn en DuckDB-forbindelse med grænser for tråde og hukommelse.
aabn_duckdb <- function(indstillinger) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = indstillinger$fil)
  DBI::dbExecute(con, paste0("SET threads = ", as.integer(indstillinger$threads)))
  DBI::dbExecute(con, paste0("SET memory_limit = '", indstillinger$memory_limit, "'"))
  if (!is.null(indstillinger$temp_directory)) {
    DBI::dbExecute(con, paste0("SET temp_directory = '", indstillinger$temp_directory, "'"))
  }
  con
}

#' En Parquet-kilde som dbplyr-tabel med scriptets variabelnavne.
parquet_tabel <- function(con, sti, variable) {
  variable <- variable[!is.na(variable)]
  sql_tekst <- paste0(
    "SELECT * FROM read_parquet('", sti, "', hive_partitioning = true, union_by_name = true)"
  )
  dplyr::tbl(con, dplyr::sql(sql_tekst)) |>
    dplyr::select(dplyr::all_of(variable))
}

#' Arbejdssteder pr. år med antal ansatte i alt og i hver gruppe.
#'
#' Hver person tælles én gang pr. arbejdssted og år. Personer uden oplysninger
#' om køn, alder eller herkomst tæller med i antal ansatte, men ikke i tælleren
#' for den pågældende gruppe (antallet skrives ud til kontrol).
byg_arbejdssted_aar <- function(con, konfig) {
  v <- konfig$variable
  k <- konfig$koder

  job <- parquet_tabel(con, konfig$filer$job, v$job) |>
    dplyr::filter(aar >= !!AAR_FRA, aar <= !!AAR_TIL)
  if (!is.null(k$jobtyper)) {
    job <- job |> dplyr::filter(jobtype %in% !!k$jobtyper)
  }
  job <- job |> dplyr::distinct(person_id, arbejdssted_id, aar)

  person <- parquet_tabel(con, konfig$filer$person, v$person) |>
    dplyr::filter(aar >= !!AAR_FRA, aar <= !!AAR_TIL) |>
    dplyr::distinct(person_id, aar, .keep_all = TRUE)

  ansatte <- job |>
    dplyr::left_join(person, by = c("person_id", "aar"))
  if (!is.null(k$min_alder)) {
    # Personer uden oplyst alder beholdes (se kontroludskriften).
    ansatte <- ansatte |> dplyr::filter(is.na(alder) | alder >= !!k$min_alder)
  }
  ansatte <- ansatte |>
    dplyr::summarise(
      antal_ansatte = dplyr::n(),
      antal_kvinder = sum(dplyr::if_else(koen == !!k$kvinde, 1L, 0L), na.rm = TRUE),
      antal_seniorer = sum(dplyr::if_else(alder >= !!k$senior_alder, 1L, 0L), na.rm = TRUE),
      antal_indvandrere = sum(dplyr::if_else(herkomst %in% !!k$indvandrer_efterkommer, 1L, 0L), na.rm = TRUE),
      mangler_koen = sum(dplyr::if_else(is.na(koen), 1L, 0L), na.rm = TRUE),
      mangler_alder = sum(dplyr::if_else(is.na(alder), 1L, 0L), na.rm = TRUE),
      mangler_herkomst = sum(dplyr::if_else(is.na(herkomst), 1L, 0L), na.rm = TRUE),
      .by = c(arbejdssted_id, aar)
    )

  # Oversættelsestabeller kopieres ind i DuckDB.
  branche_noegle <- if (konfig$branche_kodning == "db07") {
    BRANCHER |>
      dplyr::filter(!is.na(db07_fra)) |>
      dplyr::mutate(hovedgruppe = purrr::map2(db07_fra, db07_til, seq)) |>
      tidyr::unnest(hovedgruppe) |>
      dplyr::transmute(branche_kode = sprintf("%02d", hovedgruppe), branche36 = branche)
  } else if (konfig$branche_kodning == "gruppe36") {
    BRANCHER |> dplyr::transmute(branche_kode = branche, branche36 = branche)
  } else {
    stop("branche_kodning skal være 'db07' eller 'gruppe36'", call. = FALSE)
  }
  branche_tbl <- dplyr::copy_to(con, branche_noegle, "noegle_branche", overwrite = TRUE)
  region_tbl <- dplyr::copy_to(con, KOMMUNE_REGION, "noegle_region", overwrite = TRUE)

  # DB07-koden fyldes op til 6 cifre (fx 11100 -> "011100"), før hovedgruppen
  # (de to første cifre) tages ud. lpad() er DuckDB's funktion til det.
  branche_udtryk <- if (konfig$branche_kodning == "db07") {
    rlang::expr(substr(lpad(as.character(branche), 6L, "0"), 1L, 2L))
  } else {
    rlang::expr(as.character(branche))
  }

  sted <- parquet_tabel(con, konfig$filer$arbejdssted, v$arbejdssted) |>
    dplyr::filter(aar >= !!AAR_FRA, aar <= !!AAR_TIL) |>
    dplyr::distinct(arbejdssted_id, aar, .keep_all = TRUE) |>
    dplyr::mutate(
      branche_kode = !!branche_udtryk,
      kommune = as.integer(kommune),
      sektor = dplyr::if_else(as.character(sektor) %in% !!as.character(k$offentlig_sektor), "offentlig", "privat")
    ) |>
    dplyr::left_join(branche_tbl, by = "branche_kode") |>
    dplyr::left_join(region_tbl, by = "kommune") |>
    dplyr::transmute(
      arbejdssted_id, aar, sektor, region,
      branche = dplyr::coalesce(branche36, "X")
    )

  ansatte |>
    dplyr::inner_join(sted, by = c("arbejdssted_id", "aar")) |>
    dplyr::compute()
}

#' Udskriv nøgletal til kontrol (ikke til hjemtagelse).
kontroludskrift <- function(arbejdssted_aar) {
  oversigt <- arbejdssted_aar |>
    dplyr::summarise(
      arbejdssteder = dplyr::n(),
      arbejdssteder_50 = sum(dplyr::if_else(antal_ansatte >= !!MIN_ANSATTE, 1L, 0L), na.rm = TRUE),
      uden_region = sum(dplyr::if_else(is.na(region), 1L, 0L), na.rm = TRUE),
      uoplyst_branche = sum(dplyr::if_else(branche == "X", 1L, 0L), na.rm = TRUE),
      mangler_koen = sum(mangler_koen, na.rm = TRUE),
      mangler_alder = sum(mangler_alder, na.rm = TRUE),
      mangler_herkomst = sum(mangler_herkomst, na.rm = TRUE),
      .by = aar
    ) |>
    dplyr::arrange(aar) |>
    dplyr::collect()
  message("Kontrol pr. år (kun til skærmen):")
  print(oversigt, n = Inf)
  invisible(oversigt)
}

# ---- Kørsel ------------------------------------------------------------------------

koer_01 <- function(konfig = KONFIG) {
  tjek_konfiguration(konfig)
  con <- aabn_duckdb(konfig$duckdb)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  arbejdssted_aar <- byg_arbejdssted_aar(con, konfig)
  kontroludskrift(arbejdssted_aar)

  # Arbejdssteder uden region (fx ukendt kommune) indgår ikke.
  arbejdssted_aar <- arbejdssted_aar |>
    dplyr::filter(!is.na(region)) |>
    dplyr::select(
      arbejdssted_id, aar, branche, sektor, region,
      antal_ansatte, antal_kvinder, antal_seniorer, antal_indvandrere
    )

  eksport <- byg_eksport(arbejdssted_aar)

  metadata <- skriv_eksport(
    eksport,
    mappe = konfig$ud_mappe,
    syntetisk = FALSE,
    kilde = "Danmarks Statistik, egne beregninger",
    ekstra = list(
      beskrivelse = paste(
        "Aggregerede referencetal for arbejdssteder med mindst 50 ansatte,",
        "dannet i Danmarks Statistiks Forskermaskine med R/01_aggreger_dst.R."
      )
    )
  )

  dir.create(konfig$intern_mappe, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(
    eksport$fjernede_celler,
    file.path(konfig$intern_mappe, "fjernede_celler_MAA_IKKE_HJEMTAGES.csv")
  )

  message(
    "Færdig. Til hjemtagelse i ", konfig$ud_mappe, ": ",
    paste(unname(FILNAVNE), collapse = ", "), ".\n",
    "Rækker: referencetal ", metadata$raekker$referencetal,
    ", forandring ", metadata$raekker$forandring, "."
  )
  invisible(metadata)
}

if (sys.nframe() == 0L) {
  koer_01()
}
