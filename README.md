# Independent recomputation, 2026-12-23

A second program that recomputes the tracker's published numbers from the written definitions.
It was written in Python by a separate Claude agent that was never shown the tracker's code.

## What it was given

The files in `inputs/`, taken from the `site` branch on 2026-12-23 (data through 2026-12-22):

- `METHODS.md`: the written methods.
- `kingston_hourly.csv`, `providence_hourly.csv`: the hourly temperatures.
- `*_chill_2026-27_daily.csv`, `*_heat_2026_daily.csv`: the tracker's published running totals, to compare against.

## What it found

- Equal on every day at both stations (113 chill days, 304 degree-day days each): chill hours, hours at or
  below 45 F, Utah units, Positive Utah units, North Carolina units, and all 11 degree-day totals.
  The sine-method totals agree within 0.005, the rounding of the published files.
- The two totals counted from the lowest point are equal once the lowest point is taken among end-of-day
  totals. Taking it among hourly totals moves them by up to 3.5 units. `METHODS.md` now states the rule.
- Chill portions are equal when the running total is read one hour before the end of the day. The tracker
  follows chillR, which credits each hour with the portion completed by the hour before. Totals to date are
  the same (Kingston 41.84, Providence 42.15); on 3 or 4 of the 113 days a portion lands one day later than
  in the model authors' spreadsheet form.

## Files

- `recheck.py`: the program (Python standard library only).
- `results.csv`: one row per station, model and reading of the definitions: days compared, largest difference,
  days over tolerance, final totals.
- `recheck_output.txt`: what the program printed.

To run it again, set `BASE` at the top of `recheck.py` to a folder that holds the files of `inputs/` and has
an empty subfolder `work/`.
