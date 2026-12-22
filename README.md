# Norsk hekkefuglovervåking – 2026

Kode for klargjøring av analysegrunnlag, artsindekser og flerartsindekser med data
til og med 2026. Data og resultater leveres separat. Oppdatert 22.12.2026.

- **Prosjekteier:** Miljødirektoratet
- **Oppdragstaker:** NINA, i samarbeid med BirdLife Norge
- **Kodeleveranse:** Frist 31.12.2026.
- **Resultatleveranse:** Oversendt Miljødirektoratet av Bård Stokke 18.12.2026.
- **English:** Analysis code for Norwegian breeding bird monitoring through 2026.

## 1. Bidragsytere / Kontakt

Bård Stokke (bard.stokke@nina.no), Roald Vang (roald.vang@nina.no) og
Diego Pavón-Jordán (diego.pavon-jordan@nina.no), NINA.
BirdLife Norge samarbeider om overvåkingsprogrammet.

## 2. Formål / Bakgrunn

Arbeidsflyten beregner artsindekser med rtrim/RTRIM-shell, kombinerer eldre og
nyere tidsserier med Combine og beregner flerartsindekser for skog, fjell og
jordbrukslandskap.

Artsresultatene er levert i `All_Indices_All_Trends_2026_MDir.xlsx`:

| Artsgruppe | Antall arter | Første dataår og referanseår (indeks 100) |
|---|---:|---:|
| Standardarter | 75 | 2008 |
| Nye arter | 26 | 2011 |

Tabellen beskriver resultatleveransen. Artsberegningen bruker et bredere utvalg
fra inputfilen; skriptet har ikke et eget sluttuttak av de 101 leverte artene.
Analyseinnstillingene i `TRIM_Files/scheme.csv` er bevart.
For de nye artene er indeksene best egnet til å vise endringer over lengre tidsrom.
Utvalget er beskrevet i den separat leverte `Hekkefugl_supplering_nye_arter_2026.pdf`.

- [Systemdokumentasjon, NINA Rapport 2230](https://hdl.handle.net/11250/3047289)
- [PECBMS](https://pecbms.info/)
- [D2 på GBIF](https://doi.org/10.15468/6jmw2e)

## 3. Forutsetninger / Dependencies

- Windows og R. Combine bruker PowerShell til ZIP-eksport.
- R-pakkene `tidyverse`, `rtrim`, `readxl`, `stringr` og `zip`.
- Ved databaseuttrekk: `DBI`, `odbc`, `dbplyr`, en SQL Server ODBC-driver og tilgang
  til NINAs `TOVTaksering`. Dette trengs ikke ved kjøring fra inputfilene.
- Separat leverte filer som beskrevet i [INPUT_FILES.md](INPUT_FILES.md).

Ekstern kode omfatter RTRIM-shell, Combine 2.0 og MSI-kode fra PECBMS/CBS.
Shell-koden ble mottatt som versjon 2.3; støttefilens header angir 2.0 og er bevart.
Ingen låst miljøfil er inkludert. ChatGPT er brukt til dokumentasjon og teknisk
klargjøring av filstier og kjøreoppsett.

## 4. Struktur

| Mappe/fil | Innhold |
|---|---|
| `Workflow_calculating_indexes_and_MSI.R` | Arbeidsflyt som kjøres seksjonsvis |
| `R/downloadData_TRIM.R` | Valgfritt databaseuttrekk |
| `TRIM_Files/01_Scripts/DO_NOT_MODIFY/` | Aktiv RTRIM-shell-støttefil |
| `TRIM_Files/analyses.csv`, `TRIM_Files/scheme.csv` | Analyseinnstillinger |
| `Combine_2.0/` | Combine-funksjoner og dictionary |
| `sql/prepare-analysis-data.sql` | Klargjøring av analysegrunnlaget i SQL Server |
| `sql/ipt/` | Visningsdefinisjoner for D2-publisering via IPT/GBIF |
| `sql/delivery-2026-v1.md` | Opplysninger fra den mottatte SQL-kjøreloggen |
| `INPUT_FILES.md` | Inputfiler og plasseringer |
| `CHANGES.md` | Tilpasninger av kodepakken |

SQL-klargjøringen bygger opp `TrimSites` og `TrimResults` og oppdaterer også
hjelpetabeller for år, HFT og TOV-I. Den avhenger av eksisterende databaseskjema,
kildetabeller og visninger. Den tømmer og endrer tabeller og kjøres separat hos
NINA etter databasebackup. Den skal hoppes over ved analyse fra inputfilene.

Filene i `sql/ipt/` dokumenterer eksisterende produksjonsvisninger og bruker
`ALTER VIEW`. De er ikke installasjonsskript for en tom database eller kjøretrinn
i indeksanalysen. Ved oppdatering av begge visningene kommer Occurrence før Events.

## 5. Input / Output

Standard input er `TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv`, med kolonnene
`species`, `euring`, `site`, `count` og `year`.
Det valgfrie databaseuttrekket filtrerer og avkorter tellinger før denne filen skrives.
Shell-koden utleder nulltellinger og manglende verdier fra inputens arts-, rute- og
årskombinasjoner. SQL-grunnlaget bruker 0 for nulltelling og −1 for utelatt/manglende
data; disse kodene overføres ikke direkte gjennom filteret for positive tellinger.

Artsresultater skrives under `TRIM_Files/`. Combine-resultater og habitatvise
MSI-tabeller og figurer skrives under `Combine_2.0/output/`.
Data og genererte resultater holdes utenfor Git. D1 og D2 er separate dataprodukter
og erstatter ikke automatisk analyseinput.

## 6. Installasjon / Kjøring

Kjør hovedskriptet **seksjonsvis**, fra en arbeidskopi med prosjektroten som arbeidsmappe.

1. Legg inputfilene på plass og installer R-pakkene. Kjør seksjon 0.
   Standard er `download_from_database <- FALSE` og `analysis_year <- 2026L`.
2. Kjør seksjon 2 og 3 for artsindeksene. `createandclean()` sletter og oppretter
   `TRIM_Files/02_Inputs/`, `03_Outputs/` og `04_ONLT/` på nytt.
3. Kjør seksjon 4. Den kopierer artsfiler til `data_forest/`, `data_farmland/` og
   `data_mountain/` under `Combine_2.0/`.
4. Sett `IndexName` til `Forest`, `Farmland` eller `Mountain`. Følg tabellen nedenfor.
   Ved bytte av habitat: endre verdien uten å kjøre hele oppsettet eller artsanalysen på nytt.

| Habitat | Input og seksjoner etter artsberegningen | MSI-referanseår i koden |
|---|---|---:|
| Skog | Klargjør `Combine_2.0/data/` med skogartenes historiske filer (kode 62) og filer fra `data_forest/` (kode 63). Kjør 5 og 7. | 1996 |
| Jordbrukslandskap | Klargjør samme arbeidsmappe med jordbruksartenes historiske filer og filer fra `data_farmland/`. Kjør 5 og 7. | 1996 |
| Fjell | Kjør 6 og 7, deretter eventuelt 8 for fjellfiguren. Bruker `Trimind_mountain.csv`; Combine hoppes over. | 2008 |

`Combine_2.0/data/` skal bare inneholde filer for habitatet som kjøres. Ta vare på
resultatene fra hver kjøring og fjern tidligere genererte Combine-filer fra
arbeidsmappene før neste habitat. Behold inputarkivet og allerede lagrede
habitatresultater; ikke slett hele `output/` med resultatmappen i.

Ved nytt databaseuttrekk kjøres SQL-klargjøringen separat først. Sett deretter
miljøvariabelen `TOV_SQL_SERVER`, aktiver `download_from_database` og kjør seksjon 1.
Bruk nødvendig database-/ODBC-tilgang; passord skal ikke lagres i kode.

Pakken er gjennomgått statisk, men ikke kontrollkjørt mot resultatleveransen.
MSI bruker 10 000 simuleringer uten fast seed i hovedskriptet, slik at nye kjøringer
kan gi noe forskjellige tall. Beregningsformlene og simuleringsinnstillingene er bevart.

## 7. Lisens / Rettigheter

Behold [LICENSE](LICENSE) og opphavsrettsmerknadene i kildekoden. Tredjepartskode
følger sine egne vilkår; repoets lisens erstatter ikke disse.

BirdLife Norge eier de historiske dataene. Filene er oversendt Miljødirektoratet
med godkjenning og holdes utenfor GitHub. Øvrige datas bruksvilkår følger den
separate dataleveransen.
