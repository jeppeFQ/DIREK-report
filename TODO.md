# TODO

Alle TODO-markeringer i projektet (124 i 19 filer). Listen laves af `Rscript R/todo_liste.R`.

## _quarto.yml

- Linje 29: TODO: Sæt adressen, når siden er publiceret (bruges til links og deling).

## _variables.yml

- Linje 7: TODO: Bekræft titlen. Den tidligere titel var "Mod diversitet på arbejdspladsen".
- Linje 13: TODO: Udgiver/institution og evt. serie, ISBN eller DOI.
- Linje 17: TODO: Navn og e-mail til kontaktpersonen.
- Linje 23: TODO: Adressen, når siden er publiceret (fx https://<bruger>.github.io/DIREK/).
- Linje 25: TODO: Adressen på kildekoden på GitHub.

## barometer.qmd

- Linje 8: TODO: Undertitlen og teksterne på denne side er ny tekst skrevet af Claude. Gennemse.

## data-og-metode.qmd

- Linje 6: TODO: Teksten på denne side er ny tekst skrevet af Claude ud fra koden i R/ og rapportens kapitel 2. Regler og grænser indsættes fra R/konstanter.R og data/metadata.json, så de altid passer til tallene. Gennemse.
- Linje 57: TODO: Bekræft definitionen af ansatte, når R/01_aggreger_dst.R er tilpasset registrene: Tæller bijob med? Skal ansatte under 18 år indgå i nævneren (rapporten skelner mellem 18–54 og 55+ år, se KONFIG$koder$min_alder)?
- Linje 76: TODO: Bekræft rækkefølgen (UDVIDELSESTRIN i R/konstanter.R).
- Linje 111: TODO: Grænserne over 50 % seniorer og over 50 % indvandrere og efterkommere er fra rapportens fodnoter og kapitel 2. Bekræft, at betegnelserne i parentes passer.
- Linje 211: TODO: Link til kildekoden på GitHub, når repoet er oprettet (site.kildekode i _variables.yml).

## index.qmd

- Linje 35: TODO: Citatet og de tre uddrag nedenfor er ordrette sætninger fra kapitel 8 ("Tre forskellige veje til større diversitet"), valgt af Claude. Gennemse valget.
- Linje 69: TODO: Teksterne i de tre blokke nedenfor (Barometeret, Udvikling 2012–2022 og Rapporten) er ny tekst skrevet af Claude. Gennemse.

## om.qmd

- Linje 6: TODO: Teksten på denne side er ny tekst skrevet af Claude. Gennemse, og udfyld institution, kontakt, licens og kildekode (de fleste står i _variables.yml).
- Linje 23: TODO: Forfatternes stillinger og institution, evt. med links. Institutionens navn og logo (fx i navigationslinjen og sidefoden) er ikke lagt ind.
- Linje 41: TODO: Bekræft formuleringen om Danmarks Statistik og tilføj evt. projektnummer hos Forskningsservice og finansiering.
- Linje 45: TODO: Vælg licens for tekst, tal og kode (fx CC BY 4.0 for tekst og tal og MIT for koden), og skriv den her og i README.md.
- Linje 57: TODO: Link til kildekoden på GitHub (site.kildekode i _variables.yml).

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

## rapporten/01-indledning.qmd

- Linje 12: TODO web: Kapitelhenvisningerne i dette kapitel er gjort til links; ordlyden er uændret.
- Linje 16: TODO: Rapporten har ingen litteraturliste. Henvisningerne (Qvist, Frendrup & Larsen, 2025; J. F. Qvist, 2026; Diop-Christensen & Larsen, 2025) og senere (J. Y. Qvist & Larsen:2025:16; Andreβ, Golsch & Schmidt, 2013) mangler fulde referencer.
- Linje 30: TODO: Henvisningsformatet "(J. Y. Qvist & Larsen:2025:16)" afviger fra de øvrige henvisninger.
- Linje 34: TODO: I Word er afsnittet delt i to midt i sætningen ("datamaterialet og" / "de statistiske modeller").

## rapporten/02-metode.qmd

- Linje 12: TODO: Afsnittet slutter med en gulmarkeret intern note i kantede parenteser ("én linje mere med argumenter om generaliserbarhed? ...").
- Linje 28: TODO web: "illustreret i figur 2.1" – figuren står lige under. Figuren er tegnet om i ggplot2 efter Word-filens diagram (tekster og andele som i originalen).
- Linje 50: TODO: Hele afsnittet er gulmarkeret i Word. Sidste sætning ser ufærdig ud ("til at beskrive forskellige på tværs af arbejdspladser").
- Linje 58: TODO: Teksten nævner Model 0-6, men tabellerne i kapitel 4-7 har Model 0-7 (sektorinteraktionerne er delt på Model 6 og 7). "krydsdimensioner" er gulmarkeret i Word.
- Linje 62: TODO: Word-teksten har tre bindestreger ("interesse---de"), formentlig ment som tankestreg. De vises, som de står.
- Linje 72: TODO: Tabel 2.1 har to tomme kolonneoverskrifter; Model 0 nævner et kvadratisk tidsled, som ikke står i tabellerne i kapitel 4-7; "Tidsvarienrende" (fire steder) og "Estimere om" (Model 4); Model 2-overskriften er gulmarkeret i Word; tabellen stopper ved Model 6.
- Linje 80: TODO: De to sidste sætninger er gulmarkeret i Word og er måske tænkt som note til tabellen. "Tidskonstante variable (tid, sektor)": tid varierer over tid.
- Linje 90: TODO: Titlen på Tabel 2.2 mangler kolon efter tabelnummeret (de øvrige tabeller har "Tabel x.y:"). I cellen for "Mandlige indvandrertilgange" mangler en slutparentes ("i procent (0-100").

## rapporten/03-store-arbejdspladser.qmd

- Linje 12: TODO: Sproglig rettelse? "adskiller fra" (adskiller sig fra) og "Kapitlet beskriver forskellige" (forskelle).
- Linje 16: TODO web: "se figur 3.1" – figuren står lige under.
- Linje 28: TODO web: "illustreret i figur 3.2" – figuren står lige under.
- Linje 42: TODO web: "se tabel 3.1" og "se figur 3.3" – begge står lige under.
- Linje 64: TODO web: "Tabel 3.2 opsummerer" – tabellen står lige under.
- Linje 112: TODO: Fodnote 5 er en pladsholder ("Beskriv DB07").
- Linje 116: TODO: Fodnote 6 slutter med en gulmarkeret intern note og bruger "e.g." og "7225" (uden tusindtalspunktum).

## rapporten/04-mandsdominerede.qmd

- Linje 12: TODO: Pladsholder "REFS" (gulmarkeret) mangler referencer.
- Linje 18: TODO web: "I figur 4.1" og "(top)"/"(bund)" – de to fordelinger vises under hinanden lige under afsnittet.
- Linje 30: TODO: Pladsholder "XXXX" (gulmarkeret) for antallet af kvindedominerede arbejdspladser i 2022. "1265"/"1065" står uden tusindtalspunktum, i modsætning til "1.265" andre steder.
- Linje 36: TODO web: "se figur 4.2" – figuren står lige under.
- Linje 38: TODO: Figurteksten "4.2:" mangler ordet "Figur". Figuren har et panel B ("N = 223 der gik fra <20% til >20% kvinder"), som ikke svarer til teksten (145 gode eksempler, heraf 115 over grænsen) og ikke nævnes i figurteksten.
- Linje 50: TODO web: "se figur 4.3" – figuren står lige under. Kapitelhenvisningen er gjort til et link.
- Linje 62: TODO: Afsnittet slutter med et ekstra punktum (". .").
- Linje 68: TODO web: "se figur 4.4" – figuren står lige under.
- Linje 70: TODO: Figur 4.4 har aksetitlen "Forandring i andel mandlige ansatte", mens figurteksten handler om kvindeandelen.
- Linje 86: TODO web: "se figur 4.5" – figuren står lige under. Sproglig rettelse? "fordelingen for denne gruppe er som følger" (dobbelt "er").
- Linje 98: TODO web: "se figur 4.6" – figuren står lige under.
- Linje 100: TODO: Figurteksten "4.6:" mangler ordet "Figur".
- Linje 114: TODO web: "se tabel 4.1" – tabellen står længere nede på siden.
- Linje 122: TODO: Tabel 4.1 har rækkerne "inflow_andel_senior_immi_wi" og "inflow_andel_senior_immi_bw" med variabelnavne fra koden i stedet for etiketter. Tabellerne bruger decimalpunktum, teksten decimalkomma.
- Linje 162: TODO web: Overskriften har niveau 3 i Word, mens kapitlets øvrige afsnit har niveau 2. Den står derfor som underafsnit af det foregående afsnit i sidens indholdsfortegnelse (i Words indholdsfortegnelse står den på linje med de øvrige). Overvej niveau 2.

## rapporten/05-kvindedominerede.qmd

- Linje 16: TODO: "se kapitel 2" – definitionen på kvindedominerede arbejdspladser står i kapitel 4 (og kort i kapitel 2). "Overordnet for de kvindedominerede arbejdspladser fremstår de" kan sprogligt strammes.
- Linje 20: TODO web: "se figur 5.1" – figuren står lige under.
- Linje 22: TODO: Figur 5.1 har et panel B ("N = 168 der gik fra >80% til <80% kvinder"), som ikke svarer til teksten (86 med mindst 10 procentpoint, heraf 68 over grænsen) og ikke nævnes i figurteksten.
- Linje 34: TODO: Pladsholder "(som f.eks. …)" (gulmarkeret). Sidste sætning mangler punktum. Stavefejl: "kvinderdominerede". TODO web: "se figur 5.2" – figuren står lige under.
- Linje 46: TODO web: Overskriften har niveau 3 i Word, mens de tilsvarende afsnit i kapitel 4, 6 og 7 har niveau 2. Overvej niveau 2.
- Linje 50: TODO: Stavefejl: "kvindedomineredearbejdspladser" (mangler mellemrum). TODO web: "I Figur 5.3" – figuren står lige under.
- Linje 52: TODO: Figur 5.3 har aksetitlen "Forandring i andel mandlige ansatte", mens figurteksten handler om kvindeandelen.
- Linje 66: TODO web: "se figur 5.4" – figuren står lige under.
- Linje 68: TODO: Undertitlen på kort B i figur 5.4 siger "N = 111 af 1.065", men teksten og tallene i kortet giver 86.
- Linje 80: TODO web: "se figur 5.5" – figuren står lige under.
- Linje 108: TODO: Tabel 5.1 har rækkerne "inflow_andel_senior_immi_wi" og "inflow_andel_senior_immi_bw" med variabelnavne fra koden. Tabelnoten nævner ikke de faste effekter for branche, region og kommunetype, som de øvrige tabelnoter gør.
- Linje 123: TODO web: "Sammenfatning" har niveau 3 i Word (også i kapitel 4, 6 og 7), mens kapitlets øvrige afsnit har niveau 2. Overvej niveau 2.

## rapporten/06-seniorer.qmd

- Linje 16: TODO: "(se kapitel 2)" – kønssammensætningens stabilitet beskrives i kapitel 3 (og 4). TODO web: "se figur 6.1" – figuren står lige under.
- Linje 30: TODO web: "se figur 6.2" – figuren står lige under.
- Linje 42: TODO web: "se figur 6.3" – figuren står lige under.
- Linje 56: TODO: "se figur 5.2" i slutningen af afsnittet passer ikke – figur 5.2 handler om kvindedominerede arbejdspladser (formentlig figur 6.4). TODO web: "se figur 6.4" – figuren står efter næste afsnit.
- Linje 74: TODO web: "se figur 6.5" – figuren står lige under.
- Linje 86: TODO web: "se figur 6.6" – figuren står lige under.
- Linje 108: TODO: Tabel 6.1 og 6.2 har rækkerne "inflow_andel_kv_immi_wi" og "inflow_andel_kv_immi_bw" med variabelnavne fra koden.
- Linje 123: TODO web: Overskriften og "Sammenfatning" har niveau 3 i Word, mens kapitlets øvrige afsnit har niveau 2. Overvej niveau 2.
- Linje 140: TODO: Noten til tabel 6.2 indeholder en ufuldstændig sætning ("Fordi de har betydning for, hvordan tabellen skal læses."). Rækkerne SD, Num.Obs. og ICC er gulmarkeret i Word, og ICC står som "-" i Model 3-7.

## rapporten/07-indvandrere.qmd

- Linje 18: TODO: "se figure 7.1" (engelsk stavemåde). TODO web: figuren står lige under. Kapitelhenvisningen er gjort til et link.
- Linje 30: TODO web: "se figur 7.2" – figuren står lige under. Kapitelhenvisningen er gjort til et link.
- Linje 42: TODO web: "se figur 7.3" – figuren står lige under.
- Linje 56: TODO: Figurnummereringen springer fra 7.3 til 7.5 (der er ingen figur 7.4). TODO web: "se figur 7.5" – figuren står lige under.
- Linje 58: TODO: VIGTIGT: Søjlerne i figur 7.5 er identiske med søjlerne i figur 6.4 (seniorandelen); kun aksetitlen er forskellig. Tjek, om figuren er lavet med de rigtige data.
- Linje 76: TODO web: "se figur 7.6" – figuren står lige under.
- Linje 88: TODO web: "se figur 7.7" – figuren står lige under.
- Linje 106: TODO: I tabel 7.1 står "Seniorrandel (between)" (stavefejl), og i tabel 7.2 også. Tabellerne bruger decimalpunktum, teksten decimalkomma.
- Linje 121: TODO web: Overskriften og "Sammenfatning" har niveau 3 i Word, mens kapitlets øvrige afsnit har niveau 2. Overvej niveau 2.
- Linje 123: TODO: Stavefejl i overskriften: "indvandere".
- Linje 146: TODO: I Word er denne note formateret som overskrift 3; her vises den som almindelig tekst. Tabel 7.2 har ingen ICC (kolonnerne står som "-").
- Linje 154: TODO: "(se kapitel 9)" – rapporten har kun otte kapitler. Begreberne "den vækstdrevne idealtype" og "den kompositionelle udskiftningstype" bruges ikke andre steder.

## rapporten/08-veje-mod-diversitet.qmd

- Linje 12: TODO: Sidste sætning ser ufærdig ud: "mens en effekt *mellem* arbejdspladser handler om, hvordan arbejdspladser med forskellige niveauer (fx store arbejdspladser sammenlignet med mindre arbejdspladser)." (mangler et udsagnsord).
- Linje 24: TODO: Stavefejl: "oftests".
- Linje 34: TODO: Stavefejl: "Med arbdre ord".

## rapporten/bilag-a.qmd

- Linje 18: TODO: To pladsholdere (gulmarkerede streger) mangler tekst: eksemplet efter "(fx" og formålet med det kvadratiske tidsled efter "for at". Tabellerne i kapitel 4-7 viser kun et lineært tidsled.

## rapporten/index.qmd

- Linje 15: TODO: Teksten på denne side er ny tekst skrevet af Claude (bortset fra titel, undertitel og kapiteltitler). Gennemse.
- Linje 27: TODO: Link til rapporten som PDF, når den er udgivet.

## README.md

- Linje 94: TODO: Vælg licens (se også om.qmd).

## udvikling.qmd

- Linje 6: TODO: Overskrifter, undertitel og forklarende tekst på denne side er ny tekst skrevet af Claude. Tallene i teksten beregnes fra data/ og opdateres af sig selv. Gennemse.

