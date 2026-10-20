# =============================================================================
# referencegruppe.R
# Finder den referencegruppe, en arbejdsplads sammenlignes med.
#
# Den ønskede gruppe er arbejdssteder med samme branche, størrelse, sektor og
# region. Er den ikke offentliggjort (for få arbejdssteder), udvides den
# trinvist efter UDVIDELSESTRIN i konstanter.R, og brugeren får besked om,
# hvilken gruppe der faktisk er brugt.
#
# Kræver: konstanter.R, format.R
# =============================================================================

#' Kun rækkerne for hele landet (alle grupperinger lagt sammen).
hele_landet <- function(df) {
  dplyr::filter(df, dplyr::if_all(dplyr::all_of(GRUPPERINGER), \(x) x == ALLE))
}

#' Nøglerne for udvidelsestrinene, fra den ønskede gruppe og udad.
#'
#' @param valg Navngiven liste/vektor med branche, stoerrelse, sektor og region
#'   (koder; ALLE betyder, at brugeren selv har valgt alle).
udvidelsesnoegler <- function(valg, trin = UDVIDELSESTRIN) {
  valg <- as.list(valg)[GRUPPERINGER]
  purrr::imap(trin, \(holdt, i) {
    noegle <- purrr::map_chr(GRUPPERINGER, \(v) if (v %in% holdt) valg[[v]] else ALLE)
    tibble::as_tibble_row(rlang::set_names(as.list(noegle), GRUPPERINGER)) |>
      dplyr::mutate(trin = i)
  }) |>
    purrr::list_rbind() |>
    dplyr::distinct(dplyr::across(dplyr::all_of(GRUPPERINGER)), .keep_all = TRUE)
}

#' Find den mest specifikke offentliggjorte gruppe pr. dimension.
#'
#' @param tabel Referencetal eller forandringer, allerede filtreret til det
#'   relevante år (eller den relevante periode og det relevante udgangspunkt).
#' @param valg Den ønskede gruppe (se udvidelsesnoegler()).
#' @return Én række pr. dimension med de offentliggjorte tal, `trin`,
#'   `udvidet` (TRUE, hvis gruppen er bredere end ønsket) og
#'   `udvidede_variable` (de variable, der er lagt sammen).
find_referencegruppe <- function(tabel, valg, trin = UDVIDELSESTRIN) {
  valg <- as.list(valg)[GRUPPERINGER]
  noegler <- udvidelsesnoegler(valg, trin)

  fundne <- tabel |>
    dplyr::inner_join(noegler, by = GRUPPERINGER) |>
    dplyr::slice_min(trin, n = 1, with_ties = FALSE, by = "dimension")

  udvidede <- purrr::pmap_chr(
    fundne |> dplyr::select(dplyr::all_of(GRUPPERINGER)),
    \(...) {
      brugt <- list(...)
      lagt_sammen <- GRUPPERINGER[purrr::map_lgl(GRUPPERINGER, \(v) brugt[[v]] == ALLE && valg[[v]] != ALLE)]
      paste(lagt_sammen, collapse = "+")
    }
  )

  fundne |>
    dplyr::mutate(
      udvidede_variable = udvidede,
      udvidet = udvidede != ""
    )
}

#' Beskrivelse af en gruppe i ord, fx "arbejdssteder i branchen Handel, i
#' privat sektor, med 50–99 ansatte, i Region Nordjylland".
beskriv_gruppe <- function(branche, stoerrelse, sektor, region) {
  dele <- c(
    if (branche == ALLE) "i alle brancher" else paste0("i branchen ", etiket("branche", branche)),
    if (sektor == ALLE) "i både offentlig og privat sektor" else paste0("i ", tolower(etiket("sektor", sektor))),
    if (stoerrelse == ALLE) "af alle størrelser fra 50 ansatte" else paste0("med ", etiket("stoerrelse", stoerrelse)),
    if (region == ALLE) "i hele landet" else paste0("i ", etiket("region", region))
  )
  paste("arbejdssteder", paste(dele, collapse = ", "))
}

#' Navne på de variable, der er lagt sammen, fx "størrelse og region".
navngiv_udvidelse <- function(udvidede_variable) {
  if (is.na(udvidede_variable) || udvidede_variable == "") return("")
  navne <- c(branche = "branche", stoerrelse = "størrelse", sektor = "sektor", region = "region")
  opremsning(unname(navne[strsplit(udvidede_variable, "+", fixed = TRUE)[[1]]]))
}
