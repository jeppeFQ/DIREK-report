# =============================================================================
# indlaes.R
# Indlæser de fælles funktioner. Bruges af siderne (opsætningsblokken i hver
# .qmd-fil), af appen (app/app.R) og af testene.
#
# FAELLES_FILER bruges også af R/byg_app.R til at kopiere netop disse filer ind
# i appen, så der kun findes én liste og ingen kopier i repoet.
# =============================================================================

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
