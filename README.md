# Diversitetsbarometeret

Webudgave af rapporten *Når arbejdspladser bliver mere mangfoldige* af Jeppe Fjeldgaard Qvist og Christian Albrekt Larsen og et barometer, hvor en arbejdsplads kan sammenligne sin andel af kvinder, seniorer og ansatte med indvandrerbaggrund med lignende arbejdssteder. 

> Barometeret bruger tal fra Danmarks Statistik: niveauer for 2024 og forandringen 2014–2024. Rapporten bruger 2012–2022.

## Byg siden lokalt 

   ```sh
   quarto preview   # bygger, åbner siden og bygger igen, når du gemmer
   quarto render    # bygger hele siden til _site/
   ```

```r
shiny::runApp("_byg/app")
```

## Mapper og filer

| Sti | Indhold |
|---|---|
| `index.qmd`, `barometer.qmd`, `udvikling.qmd`, `data-og-metode.qmd`, `om.qmd` | Sidens sider |
| `rapporten/` | Rapportens kapitler, rådata til figurerne (`data/`), tabellerne fra Word-filen (`tabeller/`) og referencerne (`referencer.bib`) |
| `app/` | Barometer-appen (`app.R`) |
| `R/` | Al R-kode til siderne og appen |
| `data/` | Barometerets tal. |
| `tema.yml` | **Farvetemaet ét sted** (wada-colors). Se nedenfor |
| `assets/` | Stilark (`tema.scss`), citationsstil (`apa.csl`), skrifter og ikon |
| `_variables.yml` | Titel, forfattere, år, udgiver og kontakt |


## Farvetema

Alle farver kommer fra [wada-colors](https://github.com/jeppeFQ/wada-colors) og vælges i `tema.yml`: Wada-kombinationen, hvilken farve hver dimension får, og tekstfarven. Før hver `quarto render` skriver `R/byg_tema.R` farverne ind i `assets/tema.scss` (siden), `app/www/app.css` (barometeret) og `R/tema.R` (alle figurer, også rapportens). Ret derfor aldrig farverne mellem `<wada-farver>`-markeringerne i de tre filer.

```r
remotes::install_github("jeppeFQ/wada-colors", subdir = "r/wadacolors")
wadacolors::show_wada(247)   # se en kombination, før du skifter
```

## Rapportens figurer og tabeller

- Figurerne tegnes af `R/rapport.R` ud fra tallene i `rapporten/data/` (interaktive med ggiraph; hold musen over for detaljer). Hver figur kaldes med `rapportfigur("4.1", titel = ...)` i kapitlet.
- Tabellerne laves af `R/rapport_tabeller.R` med gt ud fra `rapporten/tabeller/`. Regressionstabellerne forklarer hvert tal i almindelige ord, når man holder musen over det.
- Referencer står i `rapporten/referencer.bib` og citeres med `[@nøgle]`.

## Licens

<!-- TODO: Vælg licens (se også om.qmd). -->
Licensen er ikke fastlagt endnu.
