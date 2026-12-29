# chill-tracker

Winter chill and growing degree days for Rhode Island and nearby Connecticut and Massachusetts, computed every day from public weather stations.

Run by the Villouta Lab, Controlled Environment Agriculture, University of Rhode Island ([villoutalab.com](https://villoutalab.com)).

**Status: in testing, not launched.** The calculations have been checked against reference implementations and against the stations' own records, and the page for growers is under review. Until the lab announces the page, treat these numbers as provisional.

## What this repository holds

- `R/`: the code that downloads hourly and daily temperatures, checks their quality and computes each chill and heat model.
- `tests/`: tests that compare the calculations with reference implementations and published examples.
- `scripts/` and `.github/workflows/`: the jobs that run on GitHub's servers.
- `stations.csv`: the weather stations.
- `web/`: the page growers see (`index.html` and `app.js`), the methods page (`methods.html`, built from `METHODS.md`) and their images and town list. Every run publishes it next to the data it reads.
- `tools/`: scripts that build the methods page and the town and ZIP code list, and that click through the page to check it.
- `METHODS.md`: the conventions and references.
- The branch `site` holds what the page shows now. The branch `log-update` holds the log of the newest run, with notes on what the public page was showing and what the sources of silent stations have (`outside.json`).

## Data sources

- NOAA NCEI, U.S. Climate Reference Network (Kingston, RI)
- NWS and FAA airport stations (ASOS and AWOS), through the Iowa Environmental Mesonet
- USDA NRCS Soil Climate Analysis Network (Narragansett Tribal site)
- NWS Cooperative Observer stations, through the Regional Climate Centers' ACIS
