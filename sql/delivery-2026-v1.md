# SQL-kjøring – analysegrunnlag til og med 2026

Opplysninger fra den mottatte kjøreloggen for `sql/prepare-analysis-data.sql`
i databasen `TOVTaksering`, med `@CurrentYear = 2026`. Utført av Roald Vang.

| Kontroll | Oppgitt resultat |
|---|---:|
| Rader i `TrimResults` | 3 591 505 |
| Faktiske tellinger | 141 119 |
| Ruter | 491 |
| Arter | 229 |
| Dataår | 2006–2026 |

Loggen oppgir at en treg cursor-løkke ble skrevet om, og at det ikke ble
rapportert SQL-feil. Snapshot-tabellene er `dbo.TrimResults_2025` og
`dbo.TrimSites_2025`. Kjøredato er ikke registrert i loggen.

