# chill-tracker

Winter chill and growing degree days for Rhode Island and nearby Connecticut and Massachusetts, computed every day from public weather stations.

Run by the Villouta Lab, Controlled Environment Agriculture, University of Rhode Island ([villoutalab.com](https://villoutalab.com)).

**Status: under construction.** Nothing here has been validated yet. Do not use these numbers for decisions.

## What this repository holds

- `R/`: the code that downloads hourly and daily temperatures, checks their quality and computes each chill and heat model.
- `tests/`: tests that compare the calculations with reference implementations and published examples.
- `scripts/` and `.github/workflows/`: the jobs that run on GitHub's servers.
- `stations.csv`: the weather stations.
- `METHODS.md`: the conventions and references.

## Data sources

- NOAA NCEI, U.S. Climate Reference Network (Kingston, RI)
- NWS and FAA airport stations (ASOS and AWOS), through the Iowa Environmental Mesonet
- USDA NRCS Soil Climate Analysis Network (Narragansett Tribal site)
- NWS Cooperative Observer stations, through the Regional Climate Centers' ACIS
