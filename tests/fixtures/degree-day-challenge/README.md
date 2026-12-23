# Degree Days Validation Challenge: reference data

Two files copied unchanged on 2026-12-23 from the Degree Days Validation Challenge
(https://ucanr-igis.github.io/degree-day-challenge/, repository
https://github.com/UCANR-IGIS/degree-day-challenge), which is published under the
MIT License (see `LICENSE` in this folder, copyright (c) 2022 Andy Lyons).

- `espartoa-weather-2020.csv`: daily low and high in °F at the CIMIS station Esparto-A, California, for 2020.
- `ucipm_low50_high70_all.csv`: the degree days that the UC IPM website calculator returns for those days with a lower threshold of 50 °F and an upper threshold of 70 °F, for twelve method variants.

The tracker uses the single-sine method with a horizontal cutoff, column `sngsine_horiz`. `tests/test_models.R` compares the tracker's function with that column day by day.
