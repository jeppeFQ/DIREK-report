# Diversitetsbarometeret

Webudgave af rapporten *Veje mod diversitet på arbejdspladsen* af Jeppe Fjeldgaard Qvist og Christian Albrekt Larsen og et barometer, hvor en arbejdsplads kan sammenligne sin andel af kvinder, seniorer og ansatte med indvandrerbaggrund med lignende arbejdssteder. 

> Barometerets tal er indtil videre **syntetiske**.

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
| `rapporten/` | Rapportens kapitler, figurer (`figurer/`) og tabeller (`tabeller/`) |
| `app/` | Barometer-appen (`app.R`) |
| `R/` | Al R-kode til siderne og appen |
| `data/` | Barometerets tal. |
| `assets/` | Tema (`tema.scss`), skrifter og ikon |
| `_variables.yml` | Titel, forfattere, år, udgiver og kontakt |


## Licens

<!-- TODO: Vælg licens (se også om.qmd). -->
Licensen er ikke fastlagt endnu.
