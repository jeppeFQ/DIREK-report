# =============================================================================
# data.R
# Formatet for de eksporterede filer i data/, validering og indlæsning.
#
# Både 00_syntetiske_data.R og 01_aggreger_dst.R skriver gennem de samme
# valideringer (se eksport.R), og siderne og appen læser med funktionerne her.
# Formatet er derfor det samme, uanset om tallene er syntetiske eller rigtige.
#
# Kræver: konstanter.R
# =============================================================================

SKEMA <- list(
  referencetal = c(
    aar = "integer", dimension = "character",
    branche = "character", stoerrelse = "character",
    sektor = "character", region = "character",
    n_arbejdssteder = "integer", gennemsnit = "double",
    p10 = "double", p25 = "double", p50 = "double", p75 = "double", p90 = "double",
    andel_lav = "double", andel_hoej = "double"
  ),
  forandring = c(
    aar_fra = "integer", aar_til = "integer", dimension = "character",
    udgangspunkt = "character",
    branche = "character", stoerrelse = "character",
    sektor = "character", region = "character",
    n_arbejdssteder = "integer", gennemsnit = "double",
    p10 = "double", p25 = "double", p50 = "double", p75 = "double", p90 = "double",
    andel_steget = "double", andel_faldet = "double"
  ),
  diskretionering = c(
    tabel = "character", periode = "character", dimension = "character",
    udgangspunkt = "character", niveau = "character",
    celler_i_alt = "integer", celler_offentliggjort = "integer",
    celler_fjernet = "integer", andele_skjult = "integer"
  )
)

# Kolonner, der må mangle i filerne fra Danmark Statistik. De tilføjes som
# tomme (NA), så resten af koden kan regne med dem; tekster og tabeller
# udelader dem, når de er tomme.
VALGFRIE_KOLONNER <- c("n_arbejdssteder", "andel_lav", "andel_hoej", "andel_steget", "andel_faldet")

FILNAVNE <- c(
  referencetal = "referencetal.csv",
  forandring = "forandring.csv",
  diskretionering = "diskretionering.csv",
  metadata = "metadata.json"
)

# Nøgler, der tilsammen identificerer en række.
NOEGLER <- list(
  referencetal = c("aar", "dimension", GRUPPERINGER),
  forandring = c("aar_fra", "aar_til", "dimension", "udgangspunkt", GRUPPERINGER)
)

# Tilladte værdier ----------------------------------------------------------------

tilladte_vaerdier <- function() {
  list(
    dimension = DIMENSIONER$dimension,
    branche = c(ALLE, BRANCHER$branche),
    stoerrelse = c(ALLE, STOERRELSER$stoerrelse),
    sektor = c(ALLE, SEKTORER$sektor),
    region = c(ALLE, REGIONER$region),
    udgangspunkt = UDGANGSPUNKTER$udgangspunkt
  )
}

# Sortering -----------------------------------------------------------------------

sorter_efter_kategorier <- function(df, foerst) {
  tilladt <- tilladte_vaerdier()
  df |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(foerst)),
      dplyr::across(
        dplyr::any_of(c("dimension", "udgangspunkt", GRUPPERINGER)),
        \(x) match(x, tilladt[[dplyr::cur_column()]])
      )
    )
}

sorter_referencetal <- function(df) sorter_efter_kategorier(df, "aar")

sorter_forandring <- function(df) sorter_efter_kategorier(df, c("aar_fra", "aar_til"))

# Validering ----------------------------------------------------------------------

valideringsfejl <- function(tabel, besked) {
  rlang::abort(paste0("Ugyldig ", tabel, ": ", besked), class = "barometer_valideringsfejl")
}

valider_kolonner <- function(df, tabel) {
  skema <- SKEMA[[tabel]]
  if (!identical(names(df), names(skema))) {
    valideringsfejl(tabel, paste0(
      "kolonnerne skal være (i denne rækkefølge): ",
      paste(names(skema), collapse = ", "),
      ". Fandt: ", paste(names(df), collapse = ", ")
    ))
  }
  typer <- purrr::map_chr(df, typeof)
  forkerte <- names(skema)[typer != skema]
  if (length(forkerte) > 0) {
    valideringsfejl(tabel, paste("forkert type i:", paste(forkerte, collapse = ", ")))
  }
  invisible(df)
}

valider_kategorier <- function(df, tabel) {
  tilladt <- tilladte_vaerdier()
  for (kol in intersect(names(df), names(tilladt))) {
    ukendte <- setdiff(unique(df[[kol]]), tilladt[[kol]])
    if (length(ukendte) > 0) {
      valideringsfejl(tabel, paste0("ukendte værdier i ", kol, ": ", paste(ukendte, collapse = ", ")))
    }
  }
  invisible(df)
}

valider_unikke_noegler <- function(df, tabel) {
  dubletter <- df |>
    dplyr::count(dplyr::across(dplyr::all_of(NOEGLER[[tabel]]))) |>
    dplyr::filter(n > 1)
  if (nrow(dubletter) > 0) valideringsfejl(tabel, paste(nrow(dubletter), "dublerede nøgler"))
  invisible(df)
}

valider_percentiler <- function(df, tabel, graenser) {
  p <- df |> dplyr::select(dplyr::all_of(paste0("p", PERCENTILER))) |> as.matrix()
  if (anyNA(p)) valideringsfejl(tabel, "manglende percentiler")
  if (any(p < graenser[1] - 1e-9 | p > graenser[2] + 1e-9)) {
    valideringsfejl(tabel, paste0("percentiler uden for ", graenser[1], " til ", graenser[2]))
  }
  if (ncol(p) > 1 && any(p[, -1, drop = FALSE] - p[, -ncol(p), drop = FALSE] < -1e-9)) {
    valideringsfejl(tabel, "percentilerne er ikke stigende (p10 <= p25 <= ... <= p90)")
  }
  invisible(df)
}

valider_andele <- function(df, tabel, kolonner) {
  for (kol in kolonner) {
    x <- df[[kol]]
    if (any(!is.na(x) & (x < 0 | x > 100))) valideringsfejl(tabel, paste(kol, "uden for 0-100"))
  }
  invisible(df)
}

valider_referencetal <- function(df) {
  tabel <- "referencetal"
  valider_kolonner(df, tabel)
  valider_kategorier(df, tabel)
  valider_unikke_noegler(df, tabel)
  if (any(!df$aar %in% AAR)) valideringsfejl(tabel, "år uden for perioden")
  if (any(!is.na(df$n_arbejdssteder) & df$n_arbejdssteder <= 0)) {
    valideringsfejl(tabel, "antal arbejdssteder skal være positivt")
  }
  valider_percentiler(df, tabel, c(0, 100))
  valider_andele(df, tabel, c("gennemsnit", "andel_lav", "andel_hoej"))
  invisible(df)
}

valider_forandring <- function(df) {
  tabel <- "forandring"
  valider_kolonner(df, tabel)
  valider_kategorier(df, tabel)
  valider_unikke_noegler(df, tabel)
  if (any(df$aar_fra != AAR_FRA | df$aar_til != AAR_TIL)) valideringsfejl(tabel, "periode uden for perioden")
  if (any(!is.na(df$n_arbejdssteder) & df$n_arbejdssteder <= 0)) {
    valideringsfejl(tabel, "antal arbejdssteder skal være positivt")
  }
  valider_percentiler(df, tabel, c(-100, 100))
  valider_andele(df, tabel, c("andel_steget", "andel_faldet"))
  invisible(df)
}

valider_metadata <- function(metadata) {
  noedvendige <- c("syntetisk", "kilde", "dannet", "aar_fra", "aar_til", "min_ansatte", "diskretion")
  mangler <- setdiff(noedvendige, names(metadata))
  if (length(mangler) > 0) valideringsfejl("metadata", paste("mangler:", paste(mangler, collapse = ", ")))
  if (!is.logical(metadata$syntetisk) || length(metadata$syntetisk) != 1 || is.na(metadata$syntetisk)) {
    valideringsfejl("metadata", "feltet syntetisk skal være true eller false")
  }
  invisible(metadata)
}

# Indlæsning ------------------------------------------------------------------------

#' Læs en af tabellerne. Findes der en RDS-fil med samme navn (fx
#' referencetal.rds), bruges den; det gør appen, som R/byg_app.R giver
#' tallene som komprimerede RDS-filer, så den indlæses hurtigere i browseren.
#' CSV-filerne læses med base R, så appen ikke skal bruge flere pakker.
laes_tabel <- function(tabel, mappe) {
  csv <- file.path(mappe, FILNAVNE[[tabel]])
  rds <- sub("\\.csv$", ".rds", csv)
  if (file.exists(rds)) return(readRDS(rds))
  klasser <- c(integer = "integer", double = "numeric", character = "character")
  skema <- SKEMA[[tabel]]
  hoved <- names(utils::read.csv(csv, nrows = 1, check.names = FALSE, encoding = "UTF-8"))
  df <- utils::read.csv(
    csv,
    colClasses = unname(klasser[skema[hoved]]),
    na.strings = c("", "NA"),
    encoding = "UTF-8",
    check.names = FALSE
  )
  # Valgfrie kolonner, der mangler, tilføjes som NA (se VALGFRIE_KOLONNER).
  for (kol in setdiff(intersect(names(skema), VALGFRIE_KOLONNER), hoved)) {
    df[[kol]] <- switch(skema[[kol]], integer = NA_integer_, double = NA_real_, NA_character_)
  }
  tibble::as_tibble(df[, names(skema)])
}

#' Referencetal for niveauer (data/referencetal.csv).
laes_referencetal <- function(mappe = "data") {
  laes_tabel("referencetal", mappe) |> valider_referencetal()
}

#' Fordelinger af forandringer (data/forandring.csv).
laes_forandring <- function(mappe = "data") {
  laes_tabel("forandring", mappe) |> valider_forandring()
}

#' Dokumentation af diskretioneringen (data/diskretionering.csv).
laes_diskretionering <- function(mappe = "data") {
  laes_tabel("diskretionering", mappe)
}

#' Metadata (data/metadata.json). Feltet `syntetisk` styrer banneret.
laes_metadata <- function(mappe = "data") {
  jsonlite::read_json(file.path(mappe, FILNAVNE[["metadata"]]), simplifyVector = TRUE) |>
    valider_metadata()
}

# Sektorer, der kan bruges i barometeret --------------------------------------------
#' Sektorer, som referencetallene faktisk kan skelne mellem.
#'
#' En sektor tæller kun med, hvis tallene for den ikke er identiske med tallene
#' for "alle" (så en kopi af totalen ikke vises som tal for sektoren).
tilgaengelige_sektorer <- function(referencetal) {
  tal <- c("gennemsnit", "p10", "p25", "p50", "p75", "p90")
  noegler <- setdiff(NOEGLER$referencetal, "sektor")
  alle <- referencetal[referencetal$sektor == ALLE, c(noegler, tal)]
  sektorer <- setdiff(unique(referencetal$sektor), ALLE)
  holdt <- vapply(sektorer, \(s) {
    egne <- referencetal[referencetal$sektor == s, c(noegler, tal)]
    if (nrow(egne) == 0L) return(FALSE)
    par <- merge(egne, alle, by = noegler, suffixes = c("", "_alle"))
    if (nrow(par) == 0L) return(TRUE)
    forskel <- vapply(tal, \(k) !isTRUE(all.equal(par[[k]], par[[paste0(k, "_alle")]])), logical(1))
    any(forskel)
  }, logical(1))
  sektorer[holdt]
}
