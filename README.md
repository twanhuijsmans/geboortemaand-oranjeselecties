# Geboortemaandeffect in Oranje-selecties (WK 1994 – WK 2026)
[teaching material for sociology bachelor course 'Individuals in their social context: the micro-macro link', taught at Radboud University]

Interactieve app waarmee je de geboortemaanden van spelers in de selecties van het Nederlands elftal bekijkt. Je kiest de peildatum (de KNVB gebruikte 1 augustus tot 1999 en gebruikt sindsdien 1 januari) en het geboortecohort.

De app draait volledig in de browser via [Shinylive](https://posit-dev.github.io/r-shinylive/). R hoeft niet geïnstalleerd te zijn.

## Inhoud

- `app/app.R`: de Shiny-app
- `app/oranje_selecties_1994_2026.csv`: 329 selectieplekken van 14 eindtoernooien (WK 1994 – WK 2026; Oranje plaatste zich niet voor WK 2002, EK 2016 en WK 2018)
- `.github/workflows/deploy-app.yaml`: bouwt de app en zet hem op GitHub Pages bij elke push naar `main`

## Bronnen

Selecties en geboortedata: Engelstalige Wikipedia-pagina's "[jaar] FIFA World Cup squads" en "UEFA Euro [jaar] squads", definitieve selecties inclusief vervangingen. Geraadpleegd op 30 november 2026. De volledige bronvermelding per toernooi staat in het bijbehorende spreadsheet (tabblad Bronnen).

## Lokaal draaien

```r
install.packages(c("shiny", "ggplot2"))
shiny::runApp("app")
```

