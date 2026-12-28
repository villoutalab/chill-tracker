# Methods

How the tracker turns public temperature records into chill and heat totals.
Choices that are ours, and not taken from a publication, are marked **(our choice)**.

## Stations and sources

| Kind | Stations | Source | What is read |
|---|---|---|---|
| Reference | Kingston (URI) | NOAA NCEI, U.S. Climate Reference Network, hourly files | Mean of the last 5 minutes of each hour (`T_CALC`); the highest and lowest reading within each hour for daily highs and lows |
| Airports | Providence, Westerly, Block Island, Smithfield, Newport, North Kingstown, Windham, Groton, Taunton, New Bedford, Worcester | NWS and FAA stations, from the Iowa Environmental Mesonet archive | The report closest to 6 minutes before each hour, which is where the routine hourly report sits **(our choice)** |
| Soil climate | Narragansett Tribal site | USDA NRCS Tribal Soil Climate Analysis Network, site 3053 (`3053:RI:CSCAN`) | Air temperature observed on the hour, in tenths of a degree Fahrenheit, on a clock that stays on Eastern Standard Time |
| Daily | North Foster, West Thompson Lake | NWS Cooperative Observer stations, from RCC-ACIS | One high and one low a day, in whole degrees Fahrenheit |

`stations.csv` lists every station with its identifiers.

## Time

- Every hourly value is stamped at the end of its hour.
- Days run midnight to midnight Eastern Standard Time (UTC-5) all year, so every day has 24 hours.
- Results are published for complete days only. The newest day shown is yesterday.

## Preparing the hourly record

1. **Rounding.** Temperatures are rounded to 0.1 °C before any model sees them. A reading of 45.0 °F therefore becomes 7.2 °C and counts as chill.
2. **Quality checks (our choice of limits).** A value is removed if it is outside -40 to 45 °C, if it is more than 8 °C away from both the hour before and the hour after in the same direction (a spike), or if it belongs to a run of 30 or more identical readings (a stuck sensor).
3. **Gaps.**
   - Up to 3 hours: straight-line interpolation (flag `I`).
   - Longer, at Kingston: the second reference station next door, Kingston 1 NW, shifted by the usual difference between the two (flag `B`).
   - Longer, elsewhere: the nearest station that has data, shifted by the median difference between the two stations over the 72 hours either side of the gap (flag `N`).
   - Still missing (flag `M`): bridged by a straight line so the models can run, and counted as missing.
4. **Complete days.** A day is complete when at least 20 of its 24 hours are measured, interpolated or from the Kingston backup.
5. **Estimated seasons.** A season total is marked as estimated when more than 5% of its hours carry a flag other than `B`.

Every hour's flag is in the hourly download.

## Chill models

All chill models start on September 1 and run to April 30.

| Model | Rule for each hour (°C) | Reference |
|---|---|---|
| Chill hours, 32 to 45 °F | 1 if 0 ≤ T ≤ 7.2 | Common variant of Weinberger (1950); same rule as `chillR::Chilling_Hours` |
| Chill hours, below 45 °F | 1 if T ≤ 7.2 | Weinberger (1950) |
| Utah | ≤1.4: 0; 1.5 to 2.4: 0.5; 2.5 to 9.1: 1; 9.2 to 12.4: 0.5; 12.5 to 15.9: 0; 16 to 18: -0.5; >18: -1 | Richardson, Seeley and Walker (1974) |
| Positive Utah | Utah units summed within each day; a day below zero counts as zero | Linsley-Noakes, Louw and Allan (1995) |
| North Carolina | ≤-1.1: 0; -1.0 to 1.6: 0.5; 1.7 to 7.2: 1; 7.3 to 13.0: 0.5; 13.1 to 16.5: 0; 16.6 to 19.0: -0.5; 19.1 to 20.7: -1; 20.8 to 22.1: -1.5; ≥22.2: -2 | Shaltout and Unrath (1983), as tabulated by the NC State Climate Office |
| Dynamic (chill portions) | Two-step process; constants and recursion as in `chillR::Dynamic_Model` | Fishman, Erez and Couvillon (1987a, 1987b); Erez et al. (1990) |

Notes:

- The North Carolina table as published stops at 23.3 °C. Hotter hours keep -2 **(our choice)**.
- Utah and North Carolina totals are given two ways: from September 1, and from the most negative point the running total has reached so far. That point is the lowest end-of-day total, not the lowest hour **(our choice)**.
- Chill portions are identical to `chillR::Dynamic_Model` on the same hours. chillR, and so the tracker, reports each hour's result one hour after the hour whose temperature produced it, where the original spreadsheet of the model's authors reports it in that hour. The two running totals are the same series one hour apart. A portion completed in the last hour of a day therefore appears in the next day's total: this happened on 4 of the first 113 days of the 2026-27 season at Kingston, by up to one portion, and the total caught up the next day.

## Heat models

Growing degree days start on January 1 and run to October 31. They use each day's high and low in °F. At Kingston these are the highest and the lowest reading within the day's hours. At the airports and the Narragansett Tribal site they are the highest and the lowest of the day's 24 hourly values, which on average sit a little under the true high and over the true low.

| Model | Rule | Reference |
|---|---|---|
| Single sine | Area under a sine curve through the day's low and high, above the base | Baskerville and Emin (1969), in the form of Zalom et al. (1983) |
| Average | (high + low) / 2 - base, never below zero | |
| Corn, 86/50 | Highs above 86 °F count as 86, and lows and highs below 50 °F count as 50, then the average method with base 50 | |
| Growing degree hours | Hourly curve with base 4 °C, optimum 25 °C and critical 36 °C | Anderson, Richardson and Kesner (1986); same formula as `chillR::GDH` |

Bases offered: 32, 40, 43, 45 and 50 °F.

## Daily stations

North Foster and West Thompson Lake report one high and one low a day.

- **Date of the high.** An observer who reads the thermometers in the morning writes down a high that was reached the afternoon before, so in the record it sits one day late. An evening reading does not have this problem. The record states the hour of reading, but that is not always right: North Foster was on file as read at 23:00 through October 31, 2026, while its highs already followed its neighbors a day late. So each month is decided from the data **(our choice)**: the record's highs are held against the median high of the three nearest hourly stations, on the same day and on the day before, and the better fit wins if it is better by at least 1 °F. A month that cannot be decided takes the answer of the nearest month that can. Where the high sits a day late it is moved back one day; the low stays.
- **Growing degree days** use the reported high and low directly.
- **Chill and growing degree hours** need hourly temperatures. They are rebuilt from the daily high and low with the idealized curve of Linvill (1990), as coded in `chillR::make_hourly_temps`, and are labeled as estimates.
- One or two missing days in a row are bridged by a straight line. A longer gap follows the three nearest hourly stations: their high and low of the day, plus the usual difference between this station and them around the gap. Either way the day is counted as estimated.

## Normals and past years

- "Normal" is the median of the last 20 finished seasons at the station, with a band from the 10th to the 90th percentile.
- A season counts toward the normal when it is complete and no more than 10% of it is estimated **(our choice)**.
- A station needs 10 such seasons to show a normal **(our choice)**.
- A past season with more than 25% estimated is not shown at all **(our choice)**.
- Seasons are lined up by calendar day. In years without February 29 that day repeats February 28.

## Checks before publishing

- The tracker's own model code is compared with chillR and degday on every code change (`tests/`), and with chillR on the day's real hours at every update when chillR is installed.
- Daily highs and lows are compared with the official daily values in RCC-ACIS for the same station. An official value that was read in the morning is compared with the previous day's high, and its low is left out.
- When a station's source cannot be reached, its last published files are kept and marked as such, so one unreachable service does not blank a station.
- If a check fails, nothing is published and the page keeps the last good data.

## References

- Anderson JL, Richardson EA, Kesner CD (1986) Validation of chill unit and flower bud phenology models for 'Montmorency' sour cherry. Acta Horticulturae 184:71-78. https://doi.org/10.17660/ActaHortic.1986.184.7
- Baskerville GL, Emin P (1969) Rapid estimation of heat accumulation from maximum and minimum temperatures. Ecology 50:514-517. https://doi.org/10.2307/1933912
- Erez A, Fishman S, Linsley-Noakes GC, Allan P (1990) The dynamic model for rest completion in peach buds. Acta Horticulturae 276:165-174. https://doi.org/10.17660/ActaHortic.1990.276.18
- Fishman S, Erez A, Couvillon GA (1987a) The temperature dependence of dormancy breaking in plants: mathematical analysis of a two-step model involving a cooperative transition. Journal of Theoretical Biology 124:473-483. https://doi.org/10.1016/S0022-5193(87)80221-7
- Fishman S, Erez A, Couvillon GA (1987b) The temperature dependence of dormancy breaking in plants: computer simulation of processes studied under controlled temperatures. Journal of Theoretical Biology 126:309-321. https://doi.org/10.1016/S0022-5193(87)80237-0
- Linsley-Noakes GC, Louw M, Allan P (1995) Estimating daily positive Utah chill units using daily minimum and maximum temperatures. Journal of the Southern African Society for Horticultural Sciences 5:19-23. (No DOI or online copy found; cited from secondary sources.)
- Linvill DE (1990) Calculating chilling hours and chill units from daily maximum and minimum temperature observations. HortScience 25:14-16. https://doi.org/10.21273/HORTSCI.25.1.14
- Richardson EA, Seeley SD, Walker DR (1974) A model for estimating the completion of rest for 'Redhaven' and 'Elberta' peach trees. HortScience 9:331-332. https://doi.org/10.21273/hortsci.9.4.331
- Shaltout AD, Unrath CR (1983) Rest completion prediction model for 'Starkrimson Delicious' apples. Journal of the American Society for Horticultural Science 108:957-961. https://doi.org/10.21273/jashs.108.6.957
- Weinberger JH (1950) Chilling requirements of peach varieties. Proceedings of the American Society for Horticultural Science 56:122-128 (the journal is now the Journal of the American Society for Horticultural Science). https://doi.org/10.21273/jashs.56.1.122
- Zalom FG, Goodell PB, Wilson LT, Barnett WW, Bentley WJ (1983) Degree-days: the calculation and use of heat units in pest management. University of California Division of Agriculture and Natural Resources, Leaflet 21373. https://catalog.hathitrust.org/Record/008707238

The DOIs above were checked against their Crossref records on December 23, 2026.

Software used as reference implementations: the R packages chillR and degday, both on CRAN.
