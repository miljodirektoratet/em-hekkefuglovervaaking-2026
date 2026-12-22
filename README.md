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

Tabellen beskriver det leverte artsutvalget. Artsberegningen bruker den separat
leverte artslisten og analyseinnstillingene i `TRIM_Files/scheme.csv`.

### Startår, referanseår og avkorting

Standarduttrekket starter i 2007. For 14 arter valgt etter faglig vurdering fjernes
2007, slik at tidsserien starter i 2008. Disse artene står i `species_08` i hovedskriptet.
Når første positive telling for en art kommer senere, starter shell-koden serien
det året og lar tidligere indeksår stå som manglende verdier.

De korte artsseriene fra 2011 beregnes i en separat kjøring med alle tidligere år
utelatt fra input. Ved nytt databaseuttrekk velges `minYear <- 2011`; ved filbasert
kjøring brukes en tilsvarende inputfil med bare år fra og med 2011.

Startår, indeksens referanseår og trendperiode er ulike innstillinger.
`scheme.csv` angir 2008 som indeksreferanse og `year_from = 2011` for trendens
delperiode. `year_from` filtrerer ikke bort tidligere observasjoner.

`Truncation.xlsx` inneholder artene som etter faglig vurdering skal ha tellinger
over 10 avkortet til 10. Avkortingen gjennomføres i databaseuttrekksblokken før
den filtrerte inputfilen skrives. Ved filbasert start brukes den ferdig klargjorte filen.
For de nye artene er indeksene best egnet til å vise endringer over lengre tidsrom.
Utvalget er beskrevet i den separat leverte `Hekkefugl_supplering_nye_arter_2026.pdf`.

- [Systemdokumentasjon, NINA Rapport 2230](https://hdl.handle.net/11250/3047289)
- [PECBMS](https://pecbms.info/)
- [D2 på GBIF](https://doi.org/10.15468/6jmw2e)

## 3. Forutsetninger / Dependencies

Windows med **R 4.4.3 (2025-02-28 ucrt)**. Diego oppgir **RStudio 2026.12.0**.
Combine bruker PowerShell til ZIP-eksport.

Følgende pakkeversjoner er oppgitt i Diegos kommenterte R-skript:

| Pakke | Versjon | Bruk i den ryddede arbeidsflyten |
|---|---|---|
| tidyverse | 2.0.0 | Databehandling og figurer |
| rtrim | 2.3.1 | Artsindekser og Combine |
| readxl | 1.6.0 | Artsliste og avkortingsliste |
| stringr | 1.5.1 | Tekst og filnavn i shell-koden |
| zip | 2.3.3 | ZIP-eksport i shell-koden |
| DBI | 1.2.3 | Valgfritt databaseuttrekk |
| odbc | 1.6.1 | Valgfritt databaseuttrekk |

Databaseuttrekk bruker også `dbplyr`, en SQL Server ODBC-driver og tilgang til
NINAs `TOVTaksering`. Analyse fra de leverte filene krever ikke databasetilgang.
Inputfiler og plasseringer er beskrevet i [INPUT_FILES.md](INPUT_FILES.md).

Ekstern kode omfatter **RTRIM-shell 2.3**, **Combine 2.0** og MSI-kode fra PECBMS/CBS.
De medfølgende støttefunksjonene og analyseinnstillingene beholdes som levert.
ChatGPT er brukt til dokumentasjon og teknisk klargjøring av filstier og kjøreoppsett.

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
   Oppsettet oppretter arbeidsmappene, inkludert `Combine_2.0/data/`.
2. Kjør seksjon 2 og 3 for artsindeksene. `createandclean()` sletter og oppretter
   `TRIM_Files/02_Inputs/`, `03_Outputs/` og `04_ONLT/` på nytt.
3. Kjør seksjon 4. Den kopierer sju nye artsfiler per art (kode 63) til
   `data_farmland/`, `data_forest/` og `data_mountain/` under `Combine_2.0/`.
4. Beregn ett habitat om gangen med `IndexName` satt til `Farmland`, `Forest`
   eller `Mountain`, som beskrevet i tabellen nedenfor. Ved habitatbytte endres
   denne verdien uten å kjøre oppsettet eller artsberegningen på nytt.

| Habitat | Input og seksjoner etter artsberegningen | MSI-referanseår |
|---|---|---:|
| Jordbrukslandskap | Legg tre historiske filer per art (kode 62) og sju nye filer per art fra `data_farmland/` (kode 63) i `Combine_2.0/data/`. Kjør 5 og 7. | 1996 |
| Skog | Bytt til skogartenes historiske filer og filer fra `data_forest/`. Kjør 5 og 7 på nytt. | 1996 |
| Fjell | Kjør 6 for å lage `Trimind_mountain.csv`, deretter 7 for MSI og 8 for fjellfiguren. Combine brukes ikke. | 2008 |

For skog og jordbrukslandskap må **både Combine og MSI kjøres for hvert habitat**.
Combine lager de lange seriene fra 1996 ved å kombinere gammel ordning
(1996–2008, kode 62) og ny ordning (2007/2008–2026, kode 63).
MSI leser deretter den genererte `Combine_2.0/output/Trimind.csv`.

`Combine_2.0/data/` skal bare inneholde input for habitatet som kjøres. Fjern
arbeidskopiene der før neste habitat, og legg inn neste habitats filer.
Fjern også tidligere genererte Combine-filer direkte under `output/`, slik at
neste kjøring bygger nye samlefiler. Behold originalarkivet og `output/results_folder/`,
der de habitatvise MSI-resultatene lagres under ulike filnavn.

Fjell har ingen historiske serier. Seksjon 6 lager input fra de åtte fjellartenes
nye artsfiler, og seksjon 7 leser denne filen med 2008 som referanseår.
Seksjon 8 lager den tilhørende fjellfiguren.

### Separat artskjøring fra 2011

Bruk en egen arbeidskopi for de korte artsseriene. Ved databaseuttrekk settes
`minYear <- 2011` i seksjon 1. Ved filbasert start legges en klargjort CSV med
bare år fra og med 2011 som `TRIM_Files/00_Raw_data/Trim_data_2026_filtered.csv`.
Kjør seksjon 0, eventuelt 1, og deretter 2–3. Ta vare på disse artsresultatene
separat fra den ordinære kjøringen. Habitatindikatorene beregnes fra den ordinære
kjøringen med de lengre tidsseriene.

### Valgfritt databaseuttrekk hos NINA

Kjør SQL-klargjøringen separat først. Sett deretter miljøvariabelen
`TOV_SQL_SERVER`, aktiver `download_from_database` og kjør seksjon 1 med ønsket
`minYear`. Bruk nødvendig database-/ODBC-tilgang; passord skal ikke lagres i kode.

## 7. Lisens / Rettigheter

Behold [LICENSE](LICENSE) og opphavsrettsmerknadene i kildekoden. Tredjepartskode
følger sine egne vilkår; repoets lisens erstatter ikke disse.

BirdLife Norge eier de historiske dataene. Filene er oversendt Miljødirektoratet
med godkjenning og holdes utenfor GitHub. Øvrige datas bruksvilkår følger den
separate dataleveransen.
