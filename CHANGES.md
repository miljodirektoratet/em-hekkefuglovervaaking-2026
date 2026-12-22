# Tilpasninger av kodepakken

Utgangspunkt: mottatt R-kode i `FOR_ROALD_DEC2026_v2.zip` og repoets SQL-filer.
Sist oppdatert: 22.12.2026, med forklaringer og versjonsopplysninger fra
`Workflow_calculating_indexes_and_MSI_DPJedits.R` og Diegos kjørebeskrivelse.

- Filstier bruker prosjektroten. Databaseuttrekk er valgfritt, avslått som standard
  og bruker miljøvariabelen `TOV_SQL_SERVER`. Analyseåret er fastsatt til 2026.
- Rettet dupliserte mappeprefikser, SMI/MSI-stavefeil og peker fra en manglende
  PECBMS-mappe til `TRIM_Files/02_Inputs/`. Arbeidsmappen gjenopprettes etter verktøykjøring.
- Fjernet 20 ubrukte filer fra `R/`; bare `downloadData_TRIM.R` beholdes der.
  Den aktive shell-støttefilen beholdes under `TRIM_Files/01_Scripts/DO_NOT_MODIFY/`.
  Den separate shell-starteren er fjernet fordi hovedskriptet inneholder oppstarten.
- Fjernet våtmark fra artslister, kopiering og mappeoppretting.
- Fjernet ubrukt og duplisert pakkeinnlasting. Databasefunksjonen lastes bare ved
  databaseuttrekk, bruker eksplisitte ODBC-kall og lukker forbindelsen etter bruk.
- Habitatklargjøring kommer før Combine. `IndexName` velger habitat; fjell hopper
  over Combine, genererer og leser sin egen CSV med riktig skilletegn og bruker
  2008 som referanseår, i tråd med eksisterende fjell- og figurberegning.
  Fjellfiguren kjøres bare for fjell. Skog og jordbrukslandskap bruker fortsatt 1996.
- `recalculate()` kjøres bare dersom `scheme.csv` inneholder slike kjøringer.
  Den medfølgende konfigurasjonen har ingen, og funksjonen håndterer ikke tomt utvalg.
- MSI-arbeidsfiler og resultater skrives under `Combine_2.0/output/`, med habitat i filnavnet.
- Bevarer beregningsformlene, de tre habitaters artsutvalg, avkorting av tellinger,
  artskonfigurasjonen og simuleringsinnstillingene. Ingen seed er lagt til.
- SQL-setningene og de tre konfigurasjonsfilene er uendret. Bare utdaterte
  SQL-kommentarer er rettet; kjøreloggen er kortet ned til oppgitte fakta.
- README og inputoversikt er oppdatert. Git-metadata, data og genererte resultater
  følger ikke ZIP-pakken. Den eksisterende `.git`-mappen i arbeidsrepoet skal beholdes.

Ved oppdatering av en eksisterende arbeidskopi må de utelatte R-filene og
`TRIM_Files/01_Scripts/RTRIM-shell_2.3.R` også fjernes der; utpakking av ZIP-en
sletter ikke gamle filer.

## Innarbeidede opplysninger fra Diego

- Dokumentert R, RStudio og relevante pakkeversjoner fra det kommenterte skriptet.
  RTRIM-shell er versjon 2.3, og Combine er versjon 2.0.
- Forklart start i 2007, unntaket for de 14 artene fra 2008 og senere start ved
  første positive observasjon. Beskrevet separat kjøring med input fra 2011,
  både ved databaseuttrekk og filbasert oppstart.
- Forklart avkorting til 10 basert på det faglige artsutvalget i `Truncation.xlsx`,
  samt forskjellen mellom startår, indeksreferanse og trendens delperiode.
- Dokumentert tre historiske filer per art med kode 62 og sju nye med kode 63.
  Habitatkopieringen inkluderer nå også `fitted_values.csv` fra `03_Outputs/`.
- Presisert at skog og jordbrukslandskap krever ny Combine- og MSI-kjøring for
  hvert habitat, mens fjell bruker egen Trimind-fil og referanseår 2008.
- Beholdt oppryddingen, prosjektstiene, den valgfrie databaseblokken, habitatvalget
  og den betingede omkjøringen. Ingen endringer i de eksterne analysefunksjonene,
  analysekonfigurasjonen, de tre habitaters artsutvalg eller MSI-formlene.
