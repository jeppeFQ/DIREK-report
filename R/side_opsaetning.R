# =============================================================================
# side_opsaetning.R
# Køres øverst på hver side (opsætningsblokken). Indlæser pakker, de fælles
# funktioner og data, og registrerer skriften til figurerne.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(ggplot2)
})

source("R/indlaes.R", encoding = "UTF-8")
indlaes_faelles("R", sider = TRUE)
registrer_skrifter()

referencetal <- laes_referencetal("data")
forandring <- laes_forandring("data")
metadata <- laes_metadata("data")

# Sektorer, som referencetallene kan skelne mellem (tom, hvis tallene for en
# sektor blot er en kopi af totalen). Bruges i sidernes tekster.
sektorer_i_data <- tilgaengelige_sektorer(referencetal)
grupper_tekst <- if (length(sektorer_i_data) > 0L) {
  "branche, sektor, region og størrelse"
} else {
  "branche, region og størrelse"
}
sektor_note <- if (length(sektorer_i_data) == 0L) {
  paste0(" I barometerets niveauer for ", AAR_TIL, " kan der foreløbig ikke vælges sektor; ",
         "sektor indgår kun i tallene for forandringen.")
} else {
  ""
}
