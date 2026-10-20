# =============================================================================
# todo_liste.R
# Samler alle TODO-markeringer i projektet i TODO.md, sorteret efter fil.
#
# Kør fra projektets rodmappe:  Rscript R/todo_liste.R
#
# TODO-markeringer i .qmd-filerne er HTML-kommentarer (<!-- TODO: ... -->) og
# kommer ikke med på den publicerede side (strip-comments i _quarto.yml).
# =============================================================================

udelad <- "^(_site|_byg|renv|\\.quarto|\\.git|data_til_hjemtagelse|intern_dokumentation)/"
filer <- list.files(".", recursive = TRUE, all.files = TRUE,
                    pattern = "\\.(qmd|R|ya?ml|scss|css|py|json)$")
filer <- sort(c(filer[!grepl(udelad, filer) & filer != "R/todo_liste.R"], "README.md"))

rens <- function(tekst) {
  tekst <- sub("^\\s*(<!--|#'?|//|/\\*)\\s*", "", tekst)
  tekst <- sub("\\s*(-->|\\*/)\\s*$", "", tekst)
  trimws(tekst)
}

fund <- do.call(rbind, lapply(filer, function(fil) {
  linjer <- readLines(fil, encoding = "UTF-8", warn = FALSE)
  # En markering er "TODO:", "TODO web:", et TODO til sidst på linjen eller en
  # pladsholder som "TODO_BRANCHE" og "TODO/sti/..." (ikke omtale af TODO'er).
  nr <- grep("TODO(:| web| *$|_[A-Z]|/sti|\"\\))", linjer, perl = TRUE)
  nr <- nr[!grepl("TODO: ...", linjer[nr], fixed = TRUE)]   # omtale af formatet
  if (length(nr) == 0) return(NULL)
  data.frame(fil = fil, linje = nr, tekst = rens(linjer[nr]))
}))

afsnit <- unlist(lapply(split(fund, factor(fund$fil, levels = unique(fund$fil))), function(d) {
  c(paste0("## ", d$fil[1]), "", paste0("- Linje ", d$linje, ": ", d$tekst), "")
}))

writeLines(c(
  "# TODO",
  "",
  paste0(
    "Alle TODO-markeringer i projektet (", nrow(fund), " i ", length(unique(fund$fil)), " filer). ",
    "Listen laves af `Rscript R/todo_liste.R`."
  ),
  "",
  afsnit
), "TODO.md", useBytes = TRUE)

message("Skrev ", nrow(fund), " TODO-markeringer til TODO.md.")
