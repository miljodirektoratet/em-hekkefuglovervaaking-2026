# Norsk hekkefuglovervåking - 2026

Kode og dokumentasjon for klargjøring av analysegrunnlag og beregning av artsindekser og flerartsindekser.

- **Norsk tittel**: Norsk hekkefuglovervåking - 2026
- **Prosjekteier**: Miljødirektoratet
- **Oppdragstaker**: Norsk institutt for naturforskning (NINA), i samarbeid med BirdLife Norge
- **Leveringsdato**: 31.12.2026
- **Nedlastingslenke:** [dataleveranser.miljodirektoratet.no/nedlasting/leveranse-id](https://dataleveranser.miljodirektoratet.no/nedlasting/<leveranse-id>) _Fyll inn URL til nedlastingssiden for leveransen i Dataleveranse-applikasjonen (kun for offentlige leveranser)._

Kort beskrivelse av formål og innhold i repoet.

- **English**: Code and documentation for preparing analysis data and calculating species-specific population indices and multi-species indicators for the Norwegian breeding bird monitoring scheme, using data through 2026.
- **Norwegian**: Kode og dokumentasjon for klargjøring av analysedata og beregning av bestandsindekser og flerartsindekser i Norsk hekkefuglovervåking, med data til og med 2026.

## 1. Bidragsytere / Kontakt

- **Navn**: Bård Stokke, Roald Vang, Diego Pavón-Jordán
- **Organisasjon**: NINA
- **Epost**: bard.stokke@nina.no, roald.vang@nina.no, diego.pavon-jordan@nina.no
- **Eventuelle eksterne samarbeidspartnere:** BirdLife Norge samarbeider med NINA om gjennomføringen av overvåkingsprogrammet.

## 2. Formål / Bakgrunn

Norsk hekkefuglovervåking følger bestandsutviklingen hos terrestriske hekkefugler gjennom standardiserte, gjentatte tellinger i et landsdekkende nettverk av telleruter. Registreringene omfatter punkttellinger og linjetellinger for utvalgte arter mellom tellepunktene.

Artsindekser og trendanalyser beregnes etter metodikk fra Pan-European Common Bird Monitoring Scheme (PECBMS), ved bruk av RTRIM/rtrim og rtrim-shell. Flerartsindekser beregnes ved bruk av MSI-tool. De konkrete programvareversjonene og innstillingene som brukes, dokumenteres for årsleveransen.

SQL-skriptene klargjør analysegrunnlaget i prosjektets database. Eksporterte data formateres videre til analyseverktøyenes inputformat. For å kunne gjenskape indeksene uten tilgang til NINAs database skal årsleveransen omfatte det eksakte analysegrunnlaget, nødvendige skript og kjøreinstruksjoner.

Relevante referanser og lenker:
- Vang mfl. (2023): Norsk hekkefuglovervåking – systemdokumentasjon. NINA Rapport 2230. https://hdl.handle.net/11250/3047289
- Prosjektets nettside: https://hekkefuglovervakingen.nina.no/
- Feltmetode: https://hekkefuglovervakingen.nina.no/Fugl/public/papirskjema/MethodologyEng.pdf
- PECBMS: https://pecbms.info/
- Offentlig datasett på rutenivå (D2): https://doi.org/10.15468/6jmw2e
- NINAs arbeidsrepo: https://github.com/NINAnor/norwegian-bird-monitoring

## 3. Forutsetninger / Dependencies

_Dokumenter alle forutsetninger som kreves for å kjøre analysen og gjenskape resultatene._

- **Hardware**:
  - **OS:** [name, version/build]
  - **Memory (RAM):** [total GB, speed]
  - **CPU:** [model, total cores/threads]
  - **GPU:** [model, VRAM, driver/CUDA]
  - **Storage:** [type, size]
  - **Ytelse:** _Gjerne spesifiser forventet kjøretid eller benchmarktester for analysene._
- **Kjøringsmiljø:**
  - **Container:** _Dockerfile, docker compose, andre relevante konfigfiler._
  - **Lokal PC:** _OS og version/build, viktige systemavhengigheter (f.eks. GDAL) og eventuelle andre avhengigheter som kreves av Python-/R-pakker._
  - **Databricks:** _Databricks Runtime-versjon, eventuelle cluster init-scripts eller policykrav._
  - **Andre kjøringsmiljø:** _Beskriv relevante konfigurasjoner og systemkrav._
- **Programvare:**
  - Microsoft SQL Server 2022, versjon 16.0.4315.2, for klargjøring og eksport fra databasen TOVTaksering.
  - _Dokumenter alle nødvendige programvareavhengigheter og versjoner (QGIS, ArcGIS Pro, E-cognition, FME, osv.)_
- **KI-verktøy:**
  - ChatGPT er brukt til støtte for dokumentasjon.Eksakt modell- og versjonsbetegnelse er ikke dokumentert her.
- **Programmeringsspråk:**
  - T-SQL for klargjøring og eksport. Versjon knyttes til brukt SQL Server-versjon.
  - R for formatering og analyser. Eksakt versjon er ikke oppgitt.
- **Definisjon av analysemiljø:**
  - Alle nødvendige pakker, avhengigheter og versjoner skal spesifiseres i en miljøfil som er lagret i repoet.
  - Miljøfilen skal være tilstrekkelig til at analysemiljøet kan gjenskapes uten manuell installasjon eller spesifikasjon av pakker og versjoner.
  - `renv.lock` (_anbefalt for R_), `pyproject.toml` (_anbefalt for Python_), `environment.yml`, `pixi.toml` eller `requirements.txt`.

  **R-miljø:**
  - Vi anbefaler å bruke `renv` for å håndtere pakker og avhengigheter.
  - Eventuelle systemavhengigheter som kreves for å bygge eller kjøre pakker (f.eks. GDAL, PROJ og GEOS for geospatiale pakker), skal dokumenteres.
  - Dersom installasjon av systemavhengigheter krever egne kommandoer, anbefaler vi å legge ved et skript (f.eks. `.sh`) som dokumenterer installasjonstrinnene.
  - R versjon skal være >4.4

  **Python-miljø:**
  - Vi anbefaler å bruke `uv` som pakkebehandler og definere miljøet i `pyproject.toml`.
  - Dersom conda-støtte er nødvendig, anbefaler vi å bruke `pixi`.
  - Se [uv-demo](https://github.com/miljodirektoratet/uv-demo)-repoet for anbefalt praksis for Python-utvikling og reproducerbare miljøer.
  - Python versjon skal være >3.11

  **ArcPy-miljø:**
  - For analyser som bruker ArcPy, anbefales ArcGIS Pro sitt conda-miljø.
  - Miljøet bør eksporteres til en `environment.yml`-fil som lagres i repoet.
  - Se [gis-utils-public](https://github.com/miljodirektoratet/gis-utils-public) for anbefalt praksis for ArcPy-utvikling og reproducerbare miljøer.

## 4. Struktur

Dette repoet følger en standard mappestruktur for å gjøre det enkelt å navigere

| Mappe eller fil | Innhold |
| --- | --- |
| `README.md` | Samlet beskrivelse av leveransen, input/output, avhengigheter og kjøring |
| `LICENSE` | Lisensvilkår for repoet |
| `sql/` | SQL for klargjøring og nødvendig eksport fra databasen |
| `R/` | NINA-forvaltede skript som brukes til formatering og analyser |
| Miljøfil og nødvendige oppsettfiler | Pakkemiljø for analyse, eksempelvis `renv.lock` med tilhørende prosjektfiler |

## 5. Input / Output

- **Input**: De eksakte filene som brukes til årsanalysene, leveres gjennom Dataleveranser. Filene kan være eksport av klargjorte analysetabeller eller et videre bearbeidet format. D1 og D2 er egne dataprodukter og skal ikke uten videre brukes i stedet for analysegrunnlaget.

| Fil | Innhold og format | Brukes av |
| --- | --- | --- |
| [Faktisk filnavn] | [Tellinger per rute, år og art; format, tegnsett og skilletegn] | [Skript/verktøy] |
| [Øvrige nødvendige filer] | [Innhold og format] | [Skript/verktøy] |

- **Dataversjon og uttrekksdato:** [Versjon, faktisk uttrekksdato og tidsdekning].
- **Databeskrivelse:** [Navn på dokument i dataleveransen, eller beskrivelse her av kolonner, enheter, kodeverk, manglende verdier og koblinger].
- **Inputversjon for analysen:** [Identifikator for den konkrete leveransen som ble brukt].

Nulltellinger og manglende tellinger er forskjellige og skal håndteres som beskrevet i databeskrivelsen. Analysegrunnlaget skal ikke generelt filtreres til bare `Count > 0`. Eventuelle koder som `-1` forklares for det leverte formatet.

- **Output**: Artsindekser, trendresultater og flerartsindekser med tilhørende usikkerhetsmål.
- **Resultatfiler og tilgang:** [Filnavn, formater og leveranselenke eller annen tilgangsvei].
- **Referanseår og artsgrupper:** [Verdier som brukes, eller henvisning til de aktuelle skriptene/filene].

## 6. Installasjon / Kjøring

### Klargjøring i NINAs database

1. Kontroller at kvalitetssikringen er avsluttet og at SQL-skriptet kjøres mot riktig database.
2. Sett siste dataår til 2026 i `sql/prepare-analysis-data.sql`, og kjør skriptet. Skriptet endrer analysetabeller og krever nødvendige skrivetilganger.
3. Eksporter nødvendige data med [eksportskript og eventuelle formateringsskript]. Bevar filene som brukes til den endelige analysen, og lever disse gjennom Dataleveranser.

Denne delen krever NINAs database. Analysene nedenfor skal kunne kjøres fra de leverte filene uten databasetilgang.

### Analyse fra leverte filer

1. Last ned analysegrunnlaget angitt i punkt 5, og plasser filene i [lokal mappe eller relativ filsti].
2. Installer programvareversjonene angitt i punkt 3, og gjenopprett analysemiljøet med [kommando eller konkret instruksjon for miljøfilen].
3. Kjør [formateringsskript, dersom nødvendig] med [parametere].
4. Kjør [skript/kommando for artsindekser] med [modellinnstillinger og referanseår]. Eventuelle manuelle trinn i rtrim-shell beskrives her: [trinn og innstillinger].
5. Beregn flerartsindekser med [skript eller konkrete trinn i MSI-tool], med [artsgrupper og innstillinger].
6. Resultatene lagres i [plassering] og tilsvarer filene oppgitt under Output.

- **Kodeversjon brukt:** [Commit-ID eller annen entydig kodeversjon].
- **Kjøredato:** [Dato for den endelige kjøringen].

## 7. Lisens / Rettigheter

Se [**LICENSE**-filen](LICENSE) for mer informasjon.

Ved gjenbruk av kode fra NINA-repoet beholdes relevante opphavsretts- og lisensmerknader. Eventuelle forskjeller mellom lisensene må avklares. Eksterne verktøy følger sine egne lisenser. Bruksvilkår og eventuelle tilgangsbegrensninger for data dokumenteres i dataleveransen; D2-lisensen gjelder ikke automatisk andre analysefiler eller presise lokalitetsdata.
​‌
