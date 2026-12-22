# Inputfiler som leveres separat

Alle plasseringer er relative til prosjektroten. Data og resultater skal ikke legges i Git.

| Fil | Plassering | Bruk |
|---|---|---|
| `Trim_data_2026_filtered.csv` | `TRIM_Files/00_Raw_data/` | Standard input til artsberegningen; kolonner: `species`, `euring`, `site`, `count`, `year` |
| `species_list.csv` | `TRIM_Files/01_Scripts/DO_NOT_MODIFY/` | Artsopplysninger som shell-koden leser |
| `All_Indices_All_Trends_171_species_with_names_Jan2025_CLEAN.xlsx` | Prosjektroten | Artsliste for habitatklargjøring og valgfritt databaseuttrekk |
| `Truncation.xlsx` | Prosjektroten | Bare ved nytt databaseuttrekk |
| `01_Popsize.csv`, `Countries.csv`, `Species.csv` | `Combine_2.0/` | Kombinering av skog- og jordbrukstidsserier |

## Historiske filer og habitatkjøringer

`LegacyFiles_PECBMS_Trim.zip` ble sendt til Miljødirektoratet av Bård Stokke
18.12.2026. Det inneholder historiske inputfiler fra 1996–2008, eid av BirdLife Norge.
Pakk arkivet ut separat fra arbeidsmappen; behold originalfilene.

For skog og jordbrukslandskap legges de relevante historiske artsfilene (kode 62)
sammen med nye artsfiler (kode 63) i `Combine_2.0/data/`, ett habitat om gangen.
De nye filene genereres av seksjon 4 i hovedskriptet i henholdsvis `data_forest/`
og `data_farmland/`. Combine leser blant annet `<EURING>_1_62_indices_TT.csv`,
`<EURING>_1_62_ocv.csv` og de tilsvarende filene med kode 63.

Fjell bruker filene som seksjon 4 legger i `Combine_2.0/data_mountain/`.
Seksjon 6 genererer `Combine_2.0/output/Trimind_mountain.csv`; historiske filer
og Combine-kjøring inngår ikke i fjellberegningen.

CSV-filene som følger kodepakken, er konfigurasjon:
`TRIM_Files/analyses.csv`, `TRIM_Files/scheme.csv` og
`Combine_2.0/combine_dictionary.csv`.
