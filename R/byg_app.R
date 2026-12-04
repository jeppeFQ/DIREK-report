# byg_app.R
# 1. Samler appen i _byg/app: app/app.R, app/www, de fælles R-filer fra R/
#    (listen FAELLES_FILER i R/indlaes.R, lagt i _byg/app/faelles) og tallene
#    fra data/ (som komprimerede RDS-filer).
# 2. Eksporterer den med shinylive til <output>/barometer-app, så den kører i
#    browseren med webR (uden server).

local({
  rod <- normalizePath(Sys.getenv("QUARTO_PROJECT_DIR", unset = getwd()), mustWork = TRUE)
  ud <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", unset = "")
  if (!nzchar(ud)) ud <- "_site"
  if (!grepl("^(/|[A-Za-z]:)", ud)) ud <- file.path(rod, ud)
  kraev <- identical(Sys.getenv("BAROMETER_KRAEV_APP"), "1")

  stop_eller_besked <- function(tekst) {
    if (kraev) stop(tekst, call. = FALSE)
    message("Barometer-appen blev ikke eksporteret: ", tekst)
  }

  if (!dir.exists(ud)) {
    return(stop_eller_besked(paste("outputmappen findes ikke:", ud)))
  }
  if (!requireNamespace("shinylive", quietly = TRUE)) {
    return(stop_eller_besked("R-pakken shinylive er ikke installeret (renv::restore())."))
  }

  maal <- file.path(ud, "barometer-app")
  # Ved delvise bygninger (fx quarto render side.qmd eller quarto preview)
  delvis <- !identical(Sys.getenv("QUARTO_PROJECT_RENDER_ALL"), "1")
  if (delvis && file.exists(file.path(maal, "index.html"))) {
    message("Barometer-appen er ikke eksporteret igen (delvis bygning).")
    return(invisible(maal))
  }

  source(file.path(rod, "R", "indlaes.R"), local = TRUE, encoding = "UTF-8")
  indlaes_faelles(file.path(rod, "R"), miljoe = environment())

  scene <- file.path(rod, "_byg", "app")
  unlink(scene, recursive = TRUE)
  # De fælles R-filer lægges i faelles/ (ikke R/).
  for (mappe in c("faelles", "data", file.path("www", "fonts"))) {
    dir.create(file.path(scene, mappe), recursive = TRUE, showWarnings = FALSE)
  }

  kopier <- function(fra, til) {
    ok <- file.copy(fra, til, overwrite = TRUE)
    if (!all(ok)) stop("Kunne ikke kopiere: ", paste(fra[!ok], collapse = ", "), call. = FALSE)
  }
  kopier(file.path(rod, "app", "app.R"), scene)
  kopier(list.files(file.path(rod, "app", "www"), full.names = TRUE), file.path(scene, "www"))
  kopier(file.path(rod, "R", c("indlaes.R", FAELLES_FILER)), file.path(scene, "faelles"))
  # Tallene valideres og gives til appen som komprimerede RDS-filer.
  saveRDS(laes_referencetal(file.path(rod, "data")), file.path(scene, "data", "referencetal.rds"), compress = "gzip")
  saveRDS(laes_forandring(file.path(rod, "data")), file.path(scene, "data", "forandring.rds"), compress = "gzip")
  kopier(file.path(rod, "data", FILNAVNE[["metadata"]]), file.path(scene, "data"))
  kopier(
    list.files(file.path(rod, "assets", "fonts"), pattern = "^schibsted-grotesk-latin-wght-normal\\.woff2$", full.names = TRUE),
    file.path(scene, "www", "fonts")
  )

  unlink(maal, recursive = TRUE)
  message("Eksporterer barometer-appen med shinylive til ", maal)
  shinylive::export(scene, maal, quiet = TRUE)

  # Dansk sprog og titel på appens side.
  index <- file.path(maal, "index.html")
  html <- readLines(index, encoding = "UTF-8", warn = FALSE)
  html <- sub('<html lang="en">', '<html lang="da">', html, fixed = TRUE)
  html <- sub("<title>Shiny App</title>", "<title>Diversitetsbarometeret</title>", html, fixed = TRUE)
  writeLines(html, index, useBytes = TRUE)
  invisible(maal)
})
