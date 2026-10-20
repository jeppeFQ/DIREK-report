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
diskretionering <- laes_diskretionering("data")
metadata <- laes_metadata("data")
