# indlaes.R
# Indlæser de fælles funktioner.

# Filer, som både siderne og appen bruger (i den rækkefølge, de skal indlæses).
FAELLES_FILER <- c(
  "konstanter.R",
  "format.R",
  "data.R",
  "tema.R",
  "referencegruppe.R",
  "placering.R",
  "figurer.R",
  "barometer_html.R"
)

# Filer, som kun siderne bruger (HTML-hjælpere til Quarto).
SIDE_FILER <- c("side.R", "rapport.R", "rapport_tabeller.R")

#' Indlæs de fælles funktioner.
#'
#' @param mappe Mappen med R-filerne (normalt "R").
#' @param sider TRUE for også at indlæse hjælpefunktionerne til siderne.
#' @param miljoe Miljøet, funktionerne lægges i.
indlaes_faelles <- function(mappe = "R", sider = FALSE, miljoe = parent.frame()) {
  filer <- c(FAELLES_FILER, if (sider) SIDE_FILER)
  for (fil in filer) {
    source(file.path(mappe, fil), local = miljoe, encoding = "UTF-8")
  }
  invisible(filer)
}
