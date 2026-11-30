# =============================================================================
# konstanter.R
# Faste kategorier, etiketter og grænser for Diversitetsbarometeret.
#
# Alt, der beskriver kategorierne, står her og kun her. Filen bruges af
# datapipelinen (00_syntetiske_data.R og 01_aggreger_dst.R), af siderne og af
# appen.
# =============================================================================

# Periode og grundlag ---------------------------------------------------------

# Barometeret viser niveauer for det seneste år og forandringen over de
# seneste ti år. Rapporten bruger 2012-2022 (det står i rapportens tekst).
AAR_FRA <- 2014L
AAR_TIL <- 2024L
AAR <- AAR_FRA:AAR_TIL  # årene i datagrundlaget; barometeret viser AAR_TIL

# Barometerets grundlag er arbejdssteder med mindst så mange ansatte i året.
MIN_ANSATTE <- 50L

# I forandringstabellen skal arbejdsstedet stadig findes i slutåret med mindst
# så mange ansatte (som i rapportens afgrænsning, kapitel 2, fodnote 1).
MIN_ANSATTE_SLUT <- 5L

# Værdi for en grupperingsvariabel, der er lagt sammen (alle kategorier).
ALLE <- "ALLE"

GRUPPERINGER <- c("branche", "stoerrelse", "sektor", "region")

# Dimensioner -------------------------------------------------------------------
# Grænserne stammer fra rapporten: under 20 % og over 80 % kvinder (kap. 4-5),
# under 5 % seniorer (kap. 6) og over 50 % seniorer (fodnote 9), under 1 %
# indvandrere/efterkommere (kap. 7) og over 50 % (kap. 2 og fodnote 10).

DIMENSIONER <- tibble::tribble(
  ~dimension,    ~navn,      ~andel_navn,                          ~ental,         ~gruppe,                           ~graense_lav, ~graense_hoej, ~lav_tekst,                     ~hoej_tekst,
  "kvinder",     "Køn",      "Andel kvinder",                      "kvindeandel",  "kvinder",                         20,           80,            "under 20\u00a0% kvinder",           "over 80\u00a0% kvinder",
  "seniorer",    "Alder",    "Andel seniorer (55 år og derover)",  "seniorandel",  "ansatte på 55 år eller derover",  5,            50,            "under 5\u00a0% seniorer",           "over 50\u00a0% seniorer",
  "indvandrere", "Herkomst", "Andel indvandrere og efterkommere",  "indvandrerandel", "ansatte med indvandrerbaggrund", 1,          50,            "under 1\u00a0% indvandrere og efterkommere", "over 50\u00a0% indvandrere og efterkommere"
)

# Rapportens betegnelser for arbejdspladser under/over grænserne.
GRAENSE_BETEGNELSER <- tibble::tribble(
  ~dimension,    ~lav_betegnelse,                         ~hoej_betegnelse,
  "kvinder",     "mandsdominerede",                       "kvindedominerede",
  "seniorer",    "arbejdspladser med lav seniorandel",    "arbejdspladser med over 50\u00a0% seniorer",
  "indvandrere", "indfødt-dominerede",                    "indvandrerdominerede"
)

# En forskydning på mindst så mange procentpoint regnes som betydelig
# (rapportens "gode eksempler", kap. 4-7).
FORANDRING_GRAENSE_PP <- 10

# Tidshorisonter i forandringstabellen (antal år mellem start og slut).
HORISONTER <- AAR_TIL - AAR_FRA

# Udgangspunkt i startåret i forhold til grænserne.
UDGANGSPUNKTER <- tibble::tribble(
  ~udgangspunkt, ~navn,
  "ALLE",        "Alle",
  "lav",         "Under den nedre grænse",
  "mellem",      "Mellem grænserne",
  "hoej",        "Over den øvre grænse"
)

# Percentiler, der offentliggøres.
PERCENTILER <- c(10L, 25L, 50L, 75L, 90L)

# Størrelse ----------------------------------------------------------------------
# Samme kategorier som rapportens figur 3.2 (fra 50 ansatte).

STOERRELSER <- tibble::tribble(
  ~stoerrelse, ~fra,  ~navn,
  "50-99",     50,    "50–99 ansatte",
  "100-249",   100,   "100–249 ansatte",
  "250-499",   250,   "250–499 ansatte",
  "500-999",   500,   "500–999 ansatte",
  "1000+",     1000,  "1.000 ansatte eller flere"
)

# Sektor -------------------------------------------------------------------------

SEKTORER <- tibble::tribble(
  ~sektor,      ~navn,
  "offentlig",  "Offentlig sektor",
  "privat",     "Privat sektor"
)

# Region -------------------------------------------------------------------------
# Kommunekoder pr. region (kommunerne efter 2007).

REGIONER <- tibble::tribble(
  ~region,        ~navn,                  ~regionskode,
  "hovedstaden",  "Region Hovedstaden",   1084L,
  "sjaelland",    "Region Sjælland",      1085L,
  "syddanmark",   "Region Syddanmark",    1083L,
  "midtjylland",  "Region Midtjylland",   1082L,
  "nordjylland",  "Region Nordjylland",   1081L
)

KOMMUNE_REGION <- tibble::tibble(
  kommune = c(
    # Region Hovedstaden
    101L, 147L, 151L, 153L, 155L, 157L, 159L, 161L, 163L, 165L, 167L, 169L,
    173L, 175L, 183L, 185L, 187L, 190L, 201L, 210L, 217L, 219L, 223L, 230L,
    240L, 250L, 260L, 270L, 400L,
    # Region Sjælland
    253L, 259L, 265L, 269L, 306L, 316L, 320L, 326L, 329L, 330L, 336L, 340L,
    350L, 360L, 370L, 376L, 390L,
    # Region Syddanmark
    410L, 420L, 430L, 440L, 450L, 461L, 479L, 480L, 482L, 492L, 510L, 530L,
    540L, 550L, 561L, 563L, 573L, 575L, 580L, 607L, 621L, 630L,
    # Region Midtjylland
    615L, 657L, 661L, 665L, 671L, 706L, 707L, 710L, 727L, 730L, 740L, 741L,
    746L, 751L, 756L, 760L, 766L, 779L, 791L,
    # Region Nordjylland
    773L, 787L, 810L, 813L, 820L, 825L, 840L, 846L, 849L, 851L, 860L
  ),
  region = rep(
    c("hovedstaden", "sjaelland", "syddanmark", "midtjylland", "nordjylland"),
    times = c(29L, 17L, 22L, 19L, 11L)
  )
)

# Branche ------------------------------------------------------------------------
# DB07, 36-grupperingen (Danmarks Statistiks standardgruppering), samme som i
# rapporten. Hovedgrupperne (2 cifre i DB07) bruges i 01_aggreger_dst.R, hvis
# registret kun har den detaljerede branchekode.

BRANCHER <- tibble::tribble(
  ~branche, ~navn,                                                    ~db07_fra, ~db07_til,
  "A",      "Landbrug, skovbrug og fiskeri",                          1L,        3L,
  "B",      "Råstofindvinding",                                       5L,        9L,
  "CA",     "Føde-, drikke- og tobaksvareindustri",                   10L,       12L,
  "CB",     "Tekstil- og læderindustri",                              13L,       15L,
  "CC",     "Træ- og papirindustri, trykkerier",                      16L,       18L,
  "CD",     "Olieraffinaderier mv.",                                  19L,       19L,
  "CE",     "Kemisk industri",                                        20L,       20L,
  "CF",     "Medicinalindustri",                                      21L,       21L,
  "CG",     "Plast-, glas- og betonindustri",                         22L,       23L,
  "CH",     "Metalindustri",                                          24L,       25L,
  "CI",     "Elektronikindustri",                                     26L,       26L,
  "CJ",     "Fremst. af elektrisk udstyr",                            27L,       27L,
  "CK",     "Maskinindustri",                                         28L,       28L,
  "CL",     "Transportmiddelindustri",                                29L,       30L,
  "CM",     "Møbel og anden industri mv.",                            31L,       33L,
  "D",      "Energiforsyning",                                        35L,       35L,
  "E",      "Vandforsyning og renovation",                            36L,       39L,
  "F",      "Bygge og anlæg",                                         41L,       43L,
  "G",      "Handel",                                                 45L,       47L,
  "H",      "Transport",                                              49L,       53L,
  "I",      "Hoteller og restauranter",                               55L,       56L,
  "JA",     "Forlag, tv og radio",                                    58L,       60L,
  "JB",     "Telekommunikation",                                      61L,       61L,
  "JC",     "It- og informationstjenester",                           62L,       63L,
  "K",      "Finansiering og forsikring",                             64L,       66L,
  "L",      "Ejendomshandel og udlejning",                            68L,       68L,
  "MA",     "Rådgivning mv.",                                         69L,       71L,
  "MB",     "Forskning og udvikling",                                 72L,       72L,
  "MC",     "Reklame og øvrig erhvervsservice",                       73L,       75L,
  "N",      "Rejsebureauer, rengøring og anden operationel service",  77L,       82L,
  "O",      "Offentlig administration, forsvar og politi",            84L,       84L,
  "P",      "Undervisning",                                           85L,       85L,
  "QA",     "Sundhedsvæsen",                                          86L,       86L,
  "QB",     "Sociale institutioner",                                  87L,       88L,
  "R",      "Kultur og fritid",                                       90L,       93L,
  "S",      "Andre serviceydelser mv.",                               94L,       99L,
  "X",      "Uoplyst aktivitet",                                      NA_integer_, NA_integer_
)

# Diskretionering (standardværdier) ------------------------------------------------
# Bruges af aggregeringen i 00 og 01. De faktisk anvendte værdier skrives i
# data/metadata.json, så siderne altid viser de regler, tallene er lavet efter.

DISKRETION <- list(
  # En celle offentliggøres kun, hvis den omfatter mindst så mange arbejdssteder.
  min_arbejdssteder = 20L,
  # Hver percentil er gennemsnittet af så mange arbejdssteder omkring
  # percentilens placering, så intet tal er én arbejdsplads' værdi.
  percentil_vindue = 5L,
  # Antal arbejdssteder afrundes til nærmeste multiplum af dette tal.
  afrunding_antal = 5L,
  # En andel af arbejdssteder (fx under en grænse) vises kun, hvis både
  # tælleren og resten udgør mindst så mange arbejdssteder (DST: mindst 3).
  min_celle = 3L
)

# Udvidelse af referencegruppen ----------------------------------------------------
# Hvis den ønskede gruppe ikke er offentliggjort (for få arbejdssteder), bruges
# det første trin i listen, der findes. Hvert trin angiver de variable, der
# holdes fast; de øvrige lægges sammen.

UDVIDELSESTRIN <- list(
  c("branche", "stoerrelse", "sektor", "region"),
  c("branche", "stoerrelse", "sektor"),
  c("branche", "sektor", "region"),
  c("branche", "sektor"),
  c("branche"),
  c("stoerrelse", "sektor", "region"),
  c("stoerrelse", "sektor"),
  c("sektor"),
  character(0)
)

# Hjælpefunktioner til kategorier ---------------------------------------------------

#' Alle kombinationer af grupperingsvariable (16 i alt), fra den fineste til
#' den groveste. Bruges til at beregne alle aggregeringsniveauer.
grupperingssaet <- function(variable = GRUPPERINGER) {
  purrr::map(rev(seq_along(c(0, variable)) - 1L), \(k) {
    if (k == 0L) return(list(character(0)))
    utils::combn(variable, k, simplify = FALSE)
  }) |>
    purrr::list_flatten()
}

#' Navn på et aggregeringsniveau, fx "branche+sektor" eller "alle".
niveau_navn <- function(variable) {
  if (length(variable) == 0L) "alle" else paste(variable, collapse = "+")
}

#' Et case_when-udtryk, der placerer et antal ansatte i en størrelseskategori.
#' Virker både på data frames og på databasetabeller (dbplyr).
stoerrelse_udtryk <- function(antal) {
  antal <- rlang::enexpr(antal)
  trin <- STOERRELSER |> dplyr::arrange(dplyr::desc(fra))
  betingelser <- purrr::map2(trin$fra, trin$stoerrelse, \(fra, kode) {
    rlang::expr(!!antal >= !!fra ~ !!kode)
  })
  rlang::expr(dplyr::case_when(!!!betingelser, .default = NA_character_))
}

#' Størrelseskategori for et antal ansatte (NA under 50 ansatte).
stoerrelse_kategori <- function(antal) {
  idx <- findInterval(antal, STOERRELSER$fra)
  ifelse(is.na(antal) | idx == 0L, NA_character_, STOERRELSER$stoerrelse[pmax(idx, 1L)])
}

#' Et case_when-udtryk, der giver en grænseværdi pr. dimension.
graense_udtryk <- function(kolonne = c("graense_lav", "graense_hoej")) {
  kolonne <- rlang::arg_match(kolonne)
  betingelser <- purrr::map2(DIMENSIONER$dimension, DIMENSIONER[[kolonne]], \(d, v) {
    rlang::expr(dimension == !!d ~ !!as.numeric(v))
  })
  rlang::expr(dplyr::case_when(!!!betingelser))
}

#' Etiket for en kode i en af kategorierne (bruges i tekster og figurer).
etiket <- function(variabel, kode) {
  tabel <- switch(variabel,
    branche = BRANCHER,
    stoerrelse = STOERRELSER,
    sektor = SEKTORER,
    region = REGIONER,
    dimension = DIMENSIONER,
    udgangspunkt = UDGANGSPUNKTER,
    rlang::abort(paste("Ukendt variabel:", variabel))
  )
  navne <- rlang::set_names(tabel$navn, tabel[[variabel]])
  ud <- unname(navne[kode])
  ud[kode == ALLE] <- "Alle"
  ud
}
