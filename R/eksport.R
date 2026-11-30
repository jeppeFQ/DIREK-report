
# =============================================================================
# eksport.R
# Skriver de aggregerede tabeller til data/ i det fælles format.
#
# Bruges af 00_syntetiske_data.R og 01_aggreger_dst.R. Alle tabeller valideres
# (data.R), før de skrives. Feltet `syntetisk` i metadata.json styrer banneret
# på siderne og i appen; der skal ikke ændres andet, når rigtige tal lægges ind.
#
# Kræver: konstanter.R, data.R
# =============================================================================

#' Giv kolonnerne skemaets typer og rækkefølge.
tilpas_til_skema <- function(df, tabel) {
  skema <- SKEMA[[tabel]]
  mangler <- setdiff(names(skema), names(df))
  if (length(mangler) > 0) valideringsfejl(tabel, paste("mangler kolonner:", paste(mangler, collapse = ", ")))
  df |>
    dplyr::select(dplyr::all_of(names(skema))) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      \(x) switch(skema[[dplyr::cur_column()]],
        integer = as.integer(x),
        double = as.double(x),
        character = as.character(x)
      )
    ))
}

#' Skriv eksporten til en mappe.
#'
#' @param eksport Liste fra byg_eksport() med referencetal, forandring og
#'   diskretionering.
#' @param mappe Destination (normalt "data").
#' @param syntetisk TRUE for syntetiske tal (viser banneret), FALSE for
#'   rigtige tal fra Danmarks Statistik.
#' @param kilde Kort kildeangivelse, der vises på siderne.
#' @param regler De diskretioneringsregler, tallene er lavet efter.
#' @param ekstra Valgfri liste med ekstra metadatafelter.
skriv_eksport <- function(eksport, mappe = "data", syntetisk, kilde,
                          regler = DISKRETION, ekstra = list()) {
  stopifnot(is.logical(syntetisk), length(syntetisk) == 1, !is.na(syntetisk))
  dir.create(mappe, showWarnings = FALSE, recursive = TRUE)

  referencetal <- eksport$referencetal |>
    tilpas_til_skema("referencetal") |>
    sorter_referencetal() |>
    valider_referencetal()
  forandring <- eksport$forandring |>
    tilpas_til_skema("forandring") |>
    sorter_forandring() |>
    valider_forandring()
  diskretionering <- eksport$diskretionering |>
    tilpas_til_skema("diskretionering")

  if (any(referencetal$n_arbejdssteder < regler$min_arbejdssteder) ||
      any(forandring$n_arbejdssteder < regler$min_arbejdssteder)) {
    valideringsfejl("eksport", "der er celler under minimumsantallet af arbejdssteder")
  }

  skriv_csv <- function(df, tabel) {
    readr::write_csv(df, file.path(mappe, FILNAVNE[[tabel]]), na = "")
  }
  skriv_csv(referencetal, "referencetal")
  skriv_csv(forandring, "forandring")
  skriv_csv(diskretionering, "diskretionering")

  metadata <- c(
    list(
      syntetisk = syntetisk,
      kilde = kilde,
      dannet = format(Sys.Date()),
      aar_fra = AAR_FRA,
      aar_til = AAR_TIL,
      min_ansatte = MIN_ANSATTE,
      min_ansatte_slut = MIN_ANSATTE_SLUT,
      percentiler = PERCENTILER,
      horisonter = HORISONTER,
      forandring_graense_pp = FORANDRING_GRAENSE_PP,
      diskretion = regler,
      raekker = list(
        referencetal = nrow(referencetal),
        forandring = nrow(forandring),
        diskretionering = nrow(diskretionering)
      )
    ),
    ekstra
  )
  jsonlite::write_json(
    metadata,
    file.path(mappe, FILNAVNE[["metadata"]]),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  invisible(metadata)
}
