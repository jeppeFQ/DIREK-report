# =============================================================================
# byg_tema.R
# Læser tema.yml, slår farverne op i wada-colors og skriver dem ind i de tre
# filer, der bruger dem. Køres af Quarto før hver bygning (pre-render i
# _quarto.yml) og kan køres direkte: Rscript R/byg_tema.R
#
# Farverne skrives mellem markeringerne
#     <wada-farver> ... </wada-farver>
# i assets/tema.scss, app/www/app.css og R/tema.R. Alt mellem markeringerne
# overskrives; ret derfor aldrig der, men i tema.yml.
#
# Kræver: yaml og wadacolors
#   remotes::install_github("jeppeFQ/wada-colors", subdir = "r/wadacolors")
# Hvis wadacolors mangler, beholdes de farver, der allerede står i filerne.
# =============================================================================

local({
  rod <- normalizePath(Sys.getenv("QUARTO_PROJECT_DIR", unset = getwd()), mustWork = TRUE)
  tema_fil <- file.path(rod, "tema.yml")

  if (!requireNamespace("wadacolors", quietly = TRUE)) {
    message("byg_tema.R: wadacolors er ikke installeret; farverne er ikke opdateret.")
    return(invisible(NULL))
  }
  tema <- yaml::read_yaml(tema_fil)
  w <- tema$wada

  komb <- wadacolors::wada_combination(w$kombination)
  vaelg <- function(pos, hvad) {
    if (!pos %in% seq_along(komb)) {
      stop("tema.yml: ", hvad, " = ", pos, ", men kombination ", w$kombination,
           " har kun ", length(komb), " farver.", call. = FALSE)
    }
    toupper(komb[[pos]])
  }

  dim_farver <- vapply(names(w$dimensioner), \(d) vaelg(w$dimensioner[[d]], d), character(1))
  blaek <- toupper(wadacolors::wada_color(w$blaek))

  bland <- function(farve, andel) {
    x <- grDevices::col2rgb(farve) / 255 * andel + (1 - andel)
    toupper(grDevices::rgb(x[1], x[2], x[3]))
  }
  luminans <- function(farve) {
    x <- grDevices::col2rgb(farve)[, 1] / 255
    x <- ifelse(x <= 0.04045, x / 12.92, ((x + 0.055) / 1.055)^2.4)
    sum(c(0.2126, 0.7152, 0.0722) * x)
  }
  kontrast <- function(farve) 1.05 / (luminans(farve) + 0.05)

  accent <- if (is.null(w$accent)) bland(blaek, 0.25) else vaelg(w$accent, "accent")
  neutrale <- c(
    papir = "#FFFFFF",
    flade = bland(blaek, 0.05),
    stribe = bland(blaek, 0.10),
    linje = bland(blaek, 0.15),
    kant = bland(blaek, 0.28),
    daempet = bland(blaek, 0.75),
    blaek_2 = bland(blaek, 0.85),
    blaek = blaek,
    accent = accent,
    markering = bland(accent, 0.35)
  )

  # Advarsler: tekst skal kunne læses, og figurfarver skal kunne ses.
  if (kontrast(neutrale[["daempet"]]) < 4.5) {
    warning("tema.yml: blæk er for lys; akser og noter får kontrast under 4,5:1.", call. = FALSE)
  }
  if (anyDuplicated(dim_farver)) {
    warning("tema.yml: to dimensioner har samme farve; giv hver dimension sin egen position.", call. = FALSE)
  }
  for (d in names(dim_farver)) {
    if (kontrast(dim_farver[[d]]) < 3) {
      warning("tema.yml: farven for ", d, " (", dim_farver[[d]], ") har kontrast under 3:1 ",
              "mod hvid og er svær at se i figurerne.", call. = FALSE)
    }
  }

  navn <- \(hex) {
    f <- wadacolors::wada_colors()
    hit <- f$name[toupper(f$hex) == hex]
    if (length(hit)) hit[1] else "blandet"
  }
  kilde <- sprintf("Wada-kombination %s (tema.yml)", w$kombination)

  # Indholdet til hver fil ----------------------------------------------------------
  scss <- c(
    sprintf("// Dannet af R/byg_tema.R ud fra %s. Ret ikke her.", kilde),
    sprintf("$%s: %s;", gsub("_", "-", names(neutrale)), neutrale),
    sprintf("$koen: %s;      // %s", dim_farver[["kvinder"]], navn(dim_farver[["kvinder"]])),
    sprintf("$alder: %s;     // %s", dim_farver[["seniorer"]], navn(dim_farver[["seniorer"]])),
    sprintf("$herkomst: %s;  // %s", dim_farver[["indvandrere"]], navn(dim_farver[["indvandrere"]]))
  )
  css <- c(
    sprintf("/* Dannet af R/byg_tema.R ud fra %s. Ret ikke her. */", kilde),
    ":root {",
    sprintf("  --%s: %s;", gsub("_", "-", names(neutrale)), neutrale),
    sprintf("  --bs-link-color-rgb: %s;", paste(grDevices::col2rgb(blaek)[, 1], collapse = ", ")),
    sprintf("  --bs-primary-rgb: %s;", paste(grDevices::col2rgb(blaek)[, 1], collapse = ", ")),
    "}",
    sprintf(".dim-%s { --dim: %s; }", names(dim_farver), dim_farver)
  )
  r <- c(
    sprintf("# Dannet af R/byg_tema.R ud fra %s. Ret ikke her.", kilde),
    "FARVER <- c(",
    paste0(sprintf("  %s = \"%s\"", names(dim_farver), dim_farver),
           c(rep(",", length(dim_farver) - 1), ""),
           sprintf("   # %s", vapply(dim_farver, navn, ""))),
    ")",
    sprintf("%s <- \"%s\"", toupper(names(neutrale)), neutrale),
    sprintf("TONE_LYS <- %s", tema$toner$lys),
    sprintf("TONE_MELLEM <- %s", tema$toner$mellem)
  )

  skriv_blok <- function(fil, nye) {
    sti <- file.path(rod, fil)
    linjer <- readLines(sti, encoding = "UTF-8", warn = FALSE)
    start <- grep("<wada-farver>", linjer, fixed = TRUE)
    slut <- grep("</wada-farver>", linjer, fixed = TRUE)
    if (length(start) != 1 || length(slut) != 1 || slut <= start) {
      stop(fil, ": fandt ikke præcis én <wada-farver> ... </wada-farver>-blok.", call. = FALSE)
    }
    ny <- c(linjer[seq_len(start)], nye, linjer[slut:length(linjer)])
    if (!identical(ny, linjer)) {
      writeLines(enc2utf8(ny), sti, useBytes = TRUE)
      message("byg_tema.R: opdaterede ", fil)
    }
  }
  # Logo og favicon: tre overlappende cirkler (Venn) i dimensionsfarverne.
  venn <- function(baggrund = NULL) {
    cirkler <- sprintf(
      '<circle cx="%s" cy="%s" r="27" fill="%s" style="mix-blend-mode:multiply"/>',
      c(35, 65, 50), c(33, 33, 59), dim_farver[c("kvinder", "seniorer", "indvandrere")]
    )
    c(
      sprintf("<!-- Dannet af R/byg_tema.R ud fra %s. Ret ikke her. -->", kilde),
      '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 100 92" role="img" aria-label="Diversitetsbarometeret">',
      if (!is.null(baggrund)) sprintf('<rect width="100" height="92" rx="12" fill="%s"/>', baggrund),
      '<g style="isolation:isolate">', cirkler, "</g>",
      "</svg>"
    )
  }
  skriv_fil <- function(fil, nye) {
    sti <- file.path(rod, fil)
    gammel <- if (file.exists(sti)) readLines(sti, encoding = "UTF-8", warn = FALSE) else character(0)
    if (!identical(nye, gammel)) {
      writeLines(enc2utf8(nye), sti, useBytes = TRUE)
      message("byg_tema.R: opdaterede ", fil)
    }
  }
  skriv_fil("assets/logo.svg", venn())
  skriv_fil("assets/favicon.svg", venn(baggrund = "#FFFFFF"))

  skriv_blok("assets/tema.scss", scss)
  skriv_blok("app/www/app.css", css)
  skriv_blok("R/tema.R", r)
  invisible(NULL)
})
