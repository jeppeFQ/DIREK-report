# =============================================================================
# format.R
# Danske talformater: decimalkomma, tusindtalspunktum, rigtigt minustegn og
# "procentpoint". Bruges i tekster, tabeller og figurer.
# =============================================================================

MINUSTEGN <- "−"
HAARDT_MELLEMRUM <- " "

#' Tal med dansk formatering, fx 1234.5 -> "1.234,5" og -3 -> "−3".
tal_dk <- function(x, decimaler = 0) {
  ud <- scales::number(
    x,
    accuracy = 10^-decimaler,
    big.mark = ".",
    decimal.mark = ",",
    style_negative = "minus"
  )
  # Undgå "−0" og "−0,0", når et lille negativt tal afrundes til nul.
  nul <- !is.na(x) & round(x, decimaler) == 0
  ud[nul] <- scales::number(0, accuracy = 10^-decimaler, decimal.mark = ",")
  ud[is.na(x)] <- NA_character_
  ud
}

#' Procent, fx 23.4 -> "23 %" (med hårdt mellemrum før %).
pct_dk <- function(x, decimaler = 0) {
  ud <- paste0(tal_dk(x, decimaler), HAARDT_MELLEMRUM, "%")
  ud[is.na(x)] <- NA_character_
  ud
}

#' Tal med fortegn, fx 3.21 -> "+3,2" og -1 -> "−1,0".
tal_fortegn_dk <- function(x, decimaler = 1) {
  tal <- tal_dk(x, decimaler)
  positiv <- !is.na(x) & round(x, decimaler) > 0
  tal[positiv] <- paste0("+", tal[positiv])
  tal
}

#' Procentpoint, fx 3.21 -> "+3,2 procentpoint".
pp_dk <- function(x, decimaler = 1, fortegn = TRUE) {
  tal <- if (fortegn) tal_fortegn_dk(x, decimaler) else tal_dk(x, decimaler)
  ud <- paste0(tal, HAARDT_MELLEMRUM, "procentpoint")
  ud[is.na(x)] <- NA_character_
  ud
}

#' Antal (heltal med tusindtalspunktum).
antal_dk <- function(x) tal_dk(x, 0)

#' Navn på en percentil, fx 25 -> "25. percentil".
percentil_navn <- function(p) paste0(p, ". percentil")

MAANEDER <- c("januar", "februar", "marts", "april", "maj", "juni", "juli",
              "august", "september", "oktober", "november", "december")

#' Dato på dansk, fx "7. oktober 2026" (uafhængigt af systemets sprog).
dato_dk <- function(x) {
  x <- as.Date(x)
  paste0(as.integer(format(x, "%d")), ". ", MAANEDER[as.integer(format(x, "%m"))], " ", format(x, "%Y"))
}

#' Opremsning på dansk, fx c("a", "b", "c") -> "a, b og c".
opremsning <- function(x) {
  if (length(x) <= 1) return(paste(x))
  paste(paste(x[-length(x)], collapse = ", "), "og", x[length(x)])
}

# Etiketfunktioner til ggplot2-akser ------------------------------------------------

etiket_pct <- function(decimaler = 0) function(x) pct_dk(x, decimaler)

etiket_fortegn <- function(decimaler = 0) function(x) tal_fortegn_dk(x, decimaler)

etiket_tal <- function(decimaler = 0) function(x) tal_dk(x, decimaler)

# Tekst ------------------------------------------------------------------------------

#' Første bogstav som stort bogstav.
stort_begyndelsesbogstav <- function(x) {
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

#' Ombryd tekst til linjer på højst `bredde` tegn (til figurer).
ombryd <- function(x, bredde) {
  vapply(x, \(t) paste(strwrap(t, width = bredde), collapse = "\n"), character(1), USE.NAMES = FALSE)
}
