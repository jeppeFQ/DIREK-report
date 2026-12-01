# TODO

Alle TODO-markeringer i projektet (47 i 8 filer). Listen laves af `Rscript R/todo_liste.R`.

## _quarto.yml

- Linje 29: TODO: Sæt adressen, når siden er publiceret (bruges til links og deling).

## _variables.yml

- Linje 6: TODO: Bekræft titlen.
- Linje 12: TODO: Udgiver/institution: ISBN eller DOI.
- Linje 16: TODO: Navn og e-mail til kontaktpersonen.
- Linje 22: TODO: Adressen, når siden er publiceret (fx https://<bruger>.github.io/DIREK/).
- Linje 24: TODO: Adressen på kildekoden på GitHub.

## data-og-metode.qmd

- Linje 38: TODO: Bekræft definitionen af ansatte: Tæller bijob med? Skal ansatte under 18 år indgå i nævneren?
- Linje 57: TODO: Bekræft rækkefølgen.
- Linje 88: TODO: Grænserne over 50 % seniorer og over 50 % indvandrere og efterkommere er fra rapportens fodnoter og kapitel 2. Bekræft, at betegnelserne i parentes passer.
- Linje 155: TODO: Link til kildekoden på GitHub, når repoet er oprettet (site.kildekode i _variables.yml).

## data/metadata.json

- Linje 26: "beskrivelse": "Aggregerede tal fra Danmarks Statistik: niveauer for 2024 og forandringen 2014-2024. TODO: Bekræft diskretionsreglerne; de er projektets standardværdier (DISKRETION i R/konstanter.R). TODO: Referencetallene for sektor 'privat' er identiske med 'ALLE', og 'offentlig' mangler; barometeret skjuler derfor sektorvalget, indtil tallene er rettet."

## index.qmd

- Linje 43: TODO: Finansiering og samarbejdspartnere (fx formidlingen i samarbejde med EQUALIS).

## om.qmd

- Linje 23: TODO: stillinger og institution, evt. med links. Institutionens navn og logo er ikke lagt ind.
- Linje 41: TODO: tilføj evt. projektnummer hos Forskningsservice og finansiering.
- Linje 45: TODO: skriv den her og i README.md.
- Linje 49: TODO: Link til kildekoden på GitHub (site.kildekode i _variables.yml).

## R/01_aggreger_dst.R

- Linje 54: fil = ":memory:",          # TODO: evt. sti til en midlertidig .duckdb-fil
- Linje 55: threads = 4L,              # TODO
- Linje 56: memory_limit = "16GB",     # TODO
- Linje 57: temp_directory = NULL      # TODO: evt. mappe til midlertidige filer
- Linje 63: TODO: Ansættelser i november: én række pr. person, arbejdssted og år
- Linje 65: job = "TODO/sti/til/novemberansaettelser/*.parquet",
- Linje 66: TODO: Personoplysninger pr. person og år: køn, alder og herkomst (fx BEF).
- Linje 67: person = "TODO/sti/til/befolkning/*.parquet",
- Linje 68: TODO: Arbejdssteder pr. år: branche, sektor og kommune (fx IDAS).
- Linje 69: arbejdssted = "TODO/sti/til/arbejdssteder/*.parquet"
- Linje 75: person_id = "PNR",            # TODO
- Linje 76: arbejdssted_id = "LBNR",      # TODO: arbejdsstedets nummer (rapporten bruger LBNR)
- Linje 77: aar = "AAR",                  # TODO
- Linje 78: jobtype = "TODO_JOBTYPE"      # TODO: fx stillingstype/bijob-indikator. Sæt til NA, hvis den ikke bruges.
- Linje 81: person_id = "PNR",            # TODO
- Linje 82: aar = "AAR",                  # TODO
- Linje 83: koen = "KOEN",                # TODO
- Linje 84: alder = "ALDER",              # TODO: alder ultimo november (eller tilsvarende)
- Linje 85: herkomst = "IE_TYPE"          # TODO
- Linje 88: arbejdssted_id = "LBNR",      # TODO
- Linje 89: aar = "AAR",                  # TODO
- Linje 90: branche = "TODO_BRANCHE",     # TODO: DB07-branchekode for arbejdsstedet
- Linje 91: sektor = "TODO_SEKTOR",       # TODO: sektorkode for arbejdsstedet
- Linje 92: kommune = "TODO_KOMMUNE"      # TODO: arbejdsstedets kommune (3-cifret kode)
- Linje 98: kvinde = 2L,                    # TODO: kontrollér (KOEN: 1 = mand, 2 = kvinde)
- Linje 100: min_alder = NULL,               # TODO: kontrollér. Sæt fx 18L, hvis yngre ansatte ikke skal tælle med
- Linje 102: indvandrer_efterkommer = c(2L, 3L), # TODO: kontrollér (IE_TYPE: 1 = dansk oprindelse, 2 = indvandrer, 3 = efterkommer)
- Linje 103: jobtyper = NULL,                # TODO: de jobtyper, der tæller som ansættelse; NULL = alle rækker
- Linje 104: offentlig_sektor = c("TODO")    # TODO: de sektorkoder, der er offentlig sektor
- Linje 111: branche_kodning = "db07"          # TODO

## README.md

- Linje 49: TODO: Vælg licens (se også om.qmd).

