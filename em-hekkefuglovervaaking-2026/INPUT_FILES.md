# Inputfiler som leveres separat

Alle plasseringer er relative til prosjektroten. Data og resultater skal ikke legges i Git.
Hovedskriptets oppsett oppretter arbeidsmappene. Tomme arbeidsmapper vises ikke i GitHub.

| Fil | Plassering | Bruk |
|---|---|---|
| `Trim_data_2026_filtered.csv` | `TRIM_Files/00_Raw_data/` | Klargjort input til artsberegningen; kolonner: `species`, `euring`, `site`, `count`, `year` |
| `species_list.csv` | `TRIM_Files/01_Scripts/DO_NOT_MODIFY/` | Artsopplysninger som shell-koden leser |
| `All_Indices_All_Trends_171_species_with_names_Jan2025_CLEAN.xlsx` | Prosjektroten | Artsliste for habitatklargjøring og databaseuttrekk |
| `Truncation.xlsx` | Prosjektroten | Faglig valgt artsliste for avkorting av tellinger ved databaseuttrekk |
| `01_Popsize.csv`, `Countries.csv`, `Species.csv` | `Combine_2.0/` | Populasjons- og artstabeller og landkoder for Combine |

`combine_dictionary.csv` følger kodepakken og kobler gammel ordning (kode 62)
og ny ordning (kode 63) til den kombinerte serien (kode 14).
Behold innholdet i denne filen og de tre øvrige Combine-tabellene.

## Ordinær input og separat kjøring fra 2011

Den ordinære inputfilen bygger på uttrekk fra 2007, med 2007 fjernet for de 14
artene i `species_08`. Avkorting til 10 for artene i `Truncation.xlsx` er utført
før den klargjorte inputfilen skrives.

For den separate kjøringen av korte artsserier brukes en inputfil med bare år
fra og med 2011. Legg denne på den samme standardplasseringen i en egen
arbeidskopi. Ved nytt databaseuttrekk settes `minYear <- 2011` i seksjon 1.

## Historiske filer

`LegacyFiles_PECBMS_Trim.zip` ble sendt til Miljødirektoratet av Bård Stokke
18.12.2026. Det inneholder historiske inputfiler fra 1996–2008, eid av BirdLife Norge.
Pakk arkivet ut separat fra arbeidsmappen og behold originalfilene uendret.

Skog og jordbrukslandskap bruker tre historiske filer per art, med kode 62:

```text
<EURING>_1_62_arg_output.csv
<EURING>_1_62_indices_TT.csv
<EURING>_1_62_ocv.csv
```

## Nye artsfiler

Hvert års artsberegning gir nye filer med kode 63. Seksjon 4 samler følgende
sju filer per art i riktig habitatmappe:

| Filnavn | Hentes fra |
|---|---|
| `<EURING>_1_63_arg_output.csv` | `TRIM_Files/04_ONLT/Norway_63/` |
| `<EURING>_1_63_indices_TT.csv` | `TRIM_Files/04_ONLT/Norway_63/` |
| `<EURING>_1_63_ocv.csv` | `TRIM_Files/04_ONLT/Norway_63/` |
| `<EURING>_1_63_arg_input_stratum.csv` | `TRIM_Files/04_ONLT/Norway_63/` |
| `<EURING>_1_63_summarizing_tables.txt` | `TRIM_Files/04_ONLT/Norway_63/` |
| `<EURING>_1_63_counts.csv` | `TRIM_Files/02_Inputs/`, med `BMP_` fjernet fra filnavnet ved kopiering |
| `<EURING>_1_63_fitted_values.csv` | `TRIM_Files/03_Outputs/`, med `BMP_` fjernet fra filnavnet ved kopiering |

`<EURING>` erstattes med artens kode, for eksempel `4930` for vipe.
Filnavnene over følger navnene som brukes av koden.

## Habitatkjøringer

- **Jordbrukslandskap:** Legg jordbruksartenes tre historiske filer og sju nye
  filer fra `Combine_2.0/data_farmland/` i `Combine_2.0/data/`. Kjør seksjon 5 og 7
  med `IndexName <- 'Farmland'`.
- **Skog:** Bytt til skogartenes historiske og nye filer fra `data_forest/`.
  Kjør både seksjon 5 og 7 på nytt med `IndexName <- 'Forest'`.
- **Fjell:** Bruk de nye filene i `data_mountain/`. Kjør seksjon 6, 7 og 8 med
  `IndexName <- 'Mountain'`. Fjell bruker verken historiske filer eller Combine.

Behold `Combine_2.0/output/results_folder/` mellom habitatkjøringene.
Gamle arbeidsfiler direkte under `data/` og genererte Combine-filer direkte
under `output/` ryddes før neste Combine-kjøring.

CSV-filene som følger kodepakken, er konfigurasjon:
`TRIM_Files/analyses.csv`, `TRIM_Files/scheme.csv` og
`Combine_2.0/combine_dictionary.csv`.
