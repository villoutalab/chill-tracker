#!/usr/bin/env python3
"""Independent recomputation of the tracker's published chill (Task A) and heat
(Task B) running totals for Kingston and Providence.

Standard library only. All model arithmetic is written here from the
definitions in the task statement and the tables in METHODS.md; no chill or
degree-day package is used and the tracker's own code was not consulted.

Outputs (in this folder):
  <station>_chill_recomputed.csv   my running totals per day, full precision
  <station>_heat_recomputed.csv    my running totals per day, full precision
  results.csv                      one row per station x model: comparison summary
"""
import csv
import datetime as dt
import math
import os
from decimal import Decimal
from fractions import Fraction

BASE = "/home/claude/recheck"
OUT = os.path.join(BASE, "work")
STATIONS = ("kingston", "providence")


def read_csv(path):
    """Rows of a CSV as dicts; lines starting with # are comments."""
    with open(path, newline="") as f:
        lines = [ln for ln in f.read().splitlines() if ln.strip() and not ln.startswith("#")]
    return list(csv.DictReader(lines))


# ----------------------------------------------------------------------------
# Task A: chill
# ----------------------------------------------------------------------------
def utah_units(t10):
    """Utah model, classes as tabulated in METHODS.md. t10 = temperature in tenths of deg C.
    <=1.4: 0; 1.5-2.4: 0.5; 2.5-9.1: 1; 9.2-12.4: 0.5; 12.5-15.9: 0; 16-18: -0.5; >18: -1"""
    if t10 <= 14:
        return 0.0
    if t10 <= 24:
        return 0.5
    if t10 <= 91:
        return 1.0
    if t10 <= 124:
        return 0.5
    if t10 <= 159:
        return 0.0
    if t10 <= 180:
        return -0.5
    return -1.0


def nc_units(t10):
    """North Carolina model, classes as tabulated in METHODS.md (tenths of deg C).
    <=-1.1: 0; -1.0-1.6: 0.5; 1.7-7.2: 1; 7.3-13.0: 0.5; 13.1-16.5: 0;
    16.6-19.0: -0.5; 19.1-20.7: -1; 20.8-22.1: -1.5; >=22.2: -2"""
    if t10 <= -11:
        return 0.0
    if t10 <= 16:
        return 0.5
    if t10 <= 72:
        return 1.0
    if t10 <= 130:
        return 0.5
    if t10 <= 165:
        return 0.0
    if t10 <= 190:
        return -0.5
    if t10 <= 207:
        return -1.0
    if t10 <= 221:
        return -1.5
    return -2.0


E0, E1, A0, A1, SLP, TETMLT = 4153.5, 12888.8, 139500.0, 2.567e18, 1.6, 277.0


def dyn_terms(t_c, kelvin_offset=273.0):
    tk = t_c + kelvin_offset
    sr = math.exp(SLP * TETMLT * (tk - TETMLT) / tk)
    xi = sr / (1.0 + sr)
    xs = (A0 / A1) * math.exp((E1 - E0) / tk)
    ak1 = A1 * math.exp(-E1 / tk)
    return xi, xs, ak1


def dynamic_gains(temps_c, variant="stated", kelvin_offset=273.0):
    """Chill portions gained in each hour (Dynamic model, hourly step).

    variant "stated": the form written in the task statement. Start value of the
        first hour is 0 and the first hour's end value is computed like any other.
    variant "first_end_zero": same, but the end value of the very first hour is
        set to 0 (the first hour forms no intermediate product).
    variant "lagged": the end value of hour l is formed with xs and ak1 of hour
        l-1 (end value of the first hour = 0), while the portion gained in hour l
        uses xi of hour l.
    The two alternatives are only used to diagnose differences.
    """
    terms = [dyn_terms(t, kelvin_offset) for t in temps_c]
    gains, ends = [], []
    for l, (xi, xs, ak1) in enumerate(terms):
        if l == 0:
            start = 0.0
            if variant == "stated":
                end = xs - (xs - start) * math.exp(-ak1)
            else:
                end = 0.0
        else:
            prev_end, prev_xi = ends[-1], terms[l - 1][0]
            start = prev_end if prev_end < 1.0 else prev_end * (1.0 - prev_xi)
            if variant == "lagged":
                _, xs_p, ak1_p = terms[l - 1]
                end = xs_p - (xs_p - start) * math.exp(-ak1_p)
            else:
                end = xs - (xs - start) * math.exp(-ak1)
        ends.append(end)
        gains.append(end * xi if end >= 1.0 else 0.0)
    return gains


def running(values):
    out, s = [], 0.0
    for v in values:
        s += v
        out.append(s)
    return out


def from_lowest(run):
    """Running total minus the lowest value it has reached so far, when that
    lowest value is below zero."""
    out, low = [], 0.0
    for v in run:
        if v < low:
            low = v
        out.append(v - low)
    return out


def load_hourly(station):
    rows = read_csv(f"{BASE}/{station}_hourly.csv")
    recs = []
    for r in rows:
        t_end = dt.datetime.strptime(r["time_est"], "%Y-%m-%d %H:%M")
        day = (t_end - dt.timedelta(hours=1)).date()  # stamp is the END of the hour
        t10 = Decimal(r["temp_c"]) * 10
        assert t10 == t10.to_integral_value(), r
        recs.append((t_end, day, int(t10)))
    for a, b in zip(recs, recs[1:]):
        assert b[0] - a[0] == dt.timedelta(hours=1)
    return recs


def chill(station, neg_basis="hourly", cp_variant="stated", kelvin_offset=273.0, cp_read_back=0):
    """Running totals at the end of every day. Returns (days, {model: [values]}).

    Primary settings (the task's definitions): neg_basis="hourly", cp_variant="stated",
    kelvin_offset=273, cp_read_back=0. The other settings exist only to diagnose
    differences: neg_basis="daily" takes the lowest point among end-of-day totals;
    cp_read_back=k reads the chill-portion total k hours before the end of the day."""
    recs = load_hourly(station)
    t10 = [r[2] for r in recs]
    tc = [v / 10.0 for v in t10]
    days = sorted(set(r[1] for r in recs))
    last_idx = {}
    for i, r in enumerate(recs):
        last_idx[r[1]] = i
    counts = {}
    for r in recs:
        counts[r[1]] = counts.get(r[1], 0) + 1
    assert all(counts[d] == 24 for d in days), "every day should have 24 hours"

    h = {}
    h["ch"] = running([1.0 if 0 <= v <= 72 else 0.0 for v in t10])
    h["ch45"] = running([1.0 if v <= 72 else 0.0 for v in t10])
    u = [utah_units(v) for v in t10]
    n = [nc_units(v) for v in t10]
    h["utah"] = running(u)
    h["nc"] = running(n)
    h["cp"] = running(dynamic_gains(tc, cp_variant, kelvin_offset))

    d = {k: [h[k][last_idx[day]] for day in days] for k in h}
    if cp_read_back:
        d["cp"] = [h["cp"][last_idx[day] - cp_read_back] for day in days]

    # Positive Utah: units summed within each day, a negative day counts as zero
    day_sum = {day: 0.0 for day in days}
    for r, uu in zip(recs, u):
        day_sum[r[1]] += uu
    d["putah"] = running([max(0.0, day_sum[day]) for day in days])

    if neg_basis == "hourly":      # lowest point of the hourly running total
        d["utah_neg"] = [from_lowest(h["utah"])[last_idx[day]] for day in days]
        d["nc_neg"] = [from_lowest(h["nc"])[last_idx[day]] for day in days]
    else:                          # lowest point among the end-of-day totals
        d["utah_neg"] = from_lowest(d["utah"])
        d["nc_neg"] = from_lowest(d["nc"])
    return days, d


# ----------------------------------------------------------------------------
# Task B: heat
# ----------------------------------------------------------------------------
def exact_f(fstr):
    """Shown F value (one decimal) -> tenths of deg C it came from -> exact F."""
    f10 = Decimal(fstr) * 10
    assert f10 == f10.to_integral_value()
    q = Fraction((int(f10) - 320) * 5, 9)          # (f - 32) / 1.8, in tenths of C
    c10 = math.floor(q + Fraction(1, 2))
    assert abs(q - c10) < Fraction(1, 2)           # never a tie
    fx = 32 + Fraction(18 * c10, 100)
    roundtrip_ok = abs(fx * 10 - int(f10)) < Fraction(1, 2)
    return float(fx), c10, roundtrip_ok


def sine_dd(lo, hi, base):
    """Single-sine degree days, lower threshold only (no upper threshold).
    Derived: T(t) = m + a sin t over one period; area above base / (2 pi)."""
    if lo >= base:
        return (hi + lo) / 2.0 - base
    if hi <= base:
        return 0.0
    m = (hi + lo) / 2.0
    a = (hi - lo) / 2.0
    theta = math.asin((base - m) / a)
    return ((m - base) * (math.pi / 2.0 - theta) + a * math.cos(theta)) / math.pi


def avg_dd(lo, hi, base):
    return max(0.0, (hi + lo) / 2.0 - base)


def corn_dd(lo, hi):
    hi2 = min(max(hi, 50.0), 86.0)
    lo2 = max(lo, 50.0)
    return (hi2 + lo2) / 2.0 - 50.0


BASES = (32, 40, 43, 45, 50)


def heat(station, use_exact=True):
    rows = read_csv(f"{BASE}/{station}_heat_2026_daily.csv")
    days = [dt.date.fromisoformat(r["date"]) for r in rows]
    daily = {f"gdd{b}": [] for b in BASES}
    daily.update({f"gdd{b}avg": [] for b in BASES})
    daily["corn"] = []
    bad_roundtrip = 0
    for r in rows:
        if use_exact:
            lo, _, ok1 = exact_f(r["tmin_f"])
            hi, _, ok2 = exact_f(r["tmax_f"])
            bad_roundtrip += (not ok1) + (not ok2)
        else:
            lo, hi = float(r["tmin_f"]), float(r["tmax_f"])
        for b in BASES:
            daily[f"gdd{b}"].append(sine_dd(lo, hi, b))
            daily[f"gdd{b}avg"].append(avg_dd(lo, hi, b))
        daily["corn"].append(corn_dd(lo, hi))
    return days, {k: running(v) for k, v in daily.items()}, bad_roundtrip


# ----------------------------------------------------------------------------
# Comparison
# ----------------------------------------------------------------------------
CHILL_COLS = [("cp", 2), ("ch", 0), ("ch45", 0), ("utah", 1), ("utah_neg", 1),
              ("putah", 1), ("nc", 1), ("nc_neg", 1)]
HEAT_COLS = [(f"gdd{b}", 2) for b in BASES] + [(f"gdd{b}avg", 2) for b in BASES] + [("corn", 2)]
TOL = {2: 0.006, 1: 0.06, 0: 0.5}


def compare(days, mine, published_rows, col, nd):
    pub = {dt.date.fromisoformat(r["date"]): r[col] for r in published_rows}
    n = 0
    max_abs, max_day = -1.0, None
    first_over, n_over, n_round_mismatch = None, 0, 0
    my_last = pub_last = None
    for day, v in zip(days, mine):
        if day not in pub or pub[day] == "":
            continue
        p = float(pub[day])
        n += 1
        diff = abs(v - p)
        if diff > max_abs:
            max_abs, max_day = diff, day
        if diff > TOL[nd]:
            n_over += 1
            if first_over is None:
                first_over = day
        if abs(round(v, nd) - p) > 1e-9:
            n_round_mismatch += 1
        my_last, pub_last = v, p
    return dict(days_compared=n, max_abs_diff=max_abs, date_of_max_abs_diff=max_day,
                tolerance=TOL[nd], days_over_tolerance=n_over,
                first_date_over_tolerance=first_over,
                days_where_my_rounded_value_differs=n_round_mismatch,
                my_final_total=my_last, published_final_total=pub_last)


def write_daily(path, days, d, cols):
    with open(path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["date"] + [c for c, _ in cols])
        for i, day in enumerate(days):
            w.writerow([day.isoformat()] + [repr(d[c][i]) for c, _ in cols])


PRIMARY = "primary: definitions as given in the task"


def main():
    results, alts = [], []
    for st in STATIONS:
        # ---- chill
        days, d = chill(st)
        pub = read_csv(f"{BASE}/{st}_chill_2026-27_daily.csv")
        assert len(pub) == len(days) and [r["date"] for r in pub] == [x.isoformat() for x in days]
        write_daily(f"{OUT}/{st}_chill_recomputed.csv", days, d, CHILL_COLS)
        for col, nd in CHILL_COLS:
            res = compare(days, d[col], pub, col, nd)
            results.append(dict(station=st, task="A chill", model=col, basis=PRIMARY, **res))
        # diagnostic alternatives for the columns that differ (not the task's definitions)
        _, d_alt = chill(st, neg_basis="daily")
        for col in ("utah_neg", "nc_neg"):
            alts.append(dict(station=st, task="A chill", model=col,
                             basis="ALTERNATIVE: lowest point taken among end-of-day totals, not hourly totals",
                             **compare(days, d_alt[col], pub, col, 1)))
        _, d_alt = chill(st, cp_read_back=1)
        alts.append(dict(station=st, task="A chill", model="cp",
                         basis="ALTERNATIVE: same recursion, total read at the hour ending 23:00 (one hour before the end of the day)",
                         **compare(days, d_alt["cp"], pub, "cp", 2)))
        _, d_alt = chill(st, cp_read_back=2)
        alts.append(dict(station=st, task="A chill", model="cp",
                         basis="ALTERNATIVE: same recursion, total read at the hour ending 22:00",
                         **compare(days, d_alt["cp"], pub, "cp", 2)))
        _, d_alt = chill(st, cp_variant="first_end_zero")
        alts.append(dict(station=st, task="A chill", model="cp",
                         basis="ALTERNATIVE: end value of the very first hour set to 0",
                         **compare(days, d_alt["cp"], pub, "cp", 2)))
        _, d_alt = chill(st, kelvin_offset=273.15)
        alts.append(dict(station=st, task="A chill", model="cp",
                         basis="ALTERNATIVE: TK = T + 273.15",
                         **compare(days, d_alt["cp"], pub, "cp", 2)))
        _, d_alt = chill(st, cp_variant="lagged")
        alts.append(dict(station=st, task="A chill", model="cp",
                         basis="ALTERNATIVE: end value of hour l formed with the temperature of hour l-1, converted with xi of hour l",
                         **compare(days, d_alt["cp"], pub, "cp", 2)))
        # ---- heat
        hdays, hd, bad = heat(st)
        hpub = read_csv(f"{BASE}/{st}_heat_2026_daily.csv")
        assert len(hpub) == len(hdays)
        write_daily(f"{OUT}/{st}_heat_recomputed.csv", hdays, hd, HEAT_COLS)
        print(f"{st}: shown F values that do not round-trip through tenths of C: {bad}")
        for col, nd in HEAT_COLS:
            res = compare(hdays, hd[col], hpub, col, nd)
            results.append(dict(station=st, task="B heat", model=col, basis=PRIMARY, **res))
        _, hd_alt, _ = heat(st, use_exact=False)
        for col, nd in HEAT_COLS:
            alts.append(dict(station=st, task="B heat", model=col,
                             basis="ALTERNATIVE: F values used as shown, without recovering the exact tenths of deg C",
                             **compare(hdays, hd_alt[col], hpub, col, nd)))

    results = results + alts
    fields = ["station", "task", "model", "basis", "days_compared", "max_abs_diff", "date_of_max_abs_diff",
              "tolerance", "days_over_tolerance", "first_date_over_tolerance",
              "days_where_my_rounded_value_differs", "my_final_total", "published_final_total"]
    with open(f"{OUT}/results.csv", "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields)
        w.writeheader()
        for r in results:
            row = dict(r)
            row["max_abs_diff"] = f"{r['max_abs_diff']:.6f}"
            row["my_final_total"] = f"{r['my_final_total']:.6f}"
            row["first_date_over_tolerance"] = r["first_date_over_tolerance"] or ""
            w.writerow(row)

    print(f"{'station':<11}{'model':<10}{'days':>5}{'max|diff|':>12}  {'on':<11}{'tol':>6}{'n>tol':>6}  {'first>tol':<11}{'rnd!=':>6}{'mine(final)':>14}{'published':>11}")
    for r in results:
        if r["basis"] != PRIMARY:
            continue
        print(f"{r['station']:<11}{r['model']:<10}{r['days_compared']:>5}{r['max_abs_diff']:>12.6f}  "
              f"{str(r['date_of_max_abs_diff']):<11}{r['tolerance']:>6}{r['days_over_tolerance']:>6}  "
              f"{str(r['first_date_over_tolerance'] or '-'):<11}{r['days_where_my_rounded_value_differs']:>6}"
              f"{r['my_final_total']:>14.4f}{r['published_final_total']:>11}")
    print()
    print("Diagnostic alternatives (not the task's definitions):")
    for r in results:
        if r["basis"] == PRIMARY:
            continue
        print(f"  {r['station']:<11}{r['model']:<9} max|diff|={r['max_abs_diff']:.6f} days>tol={r['days_over_tolerance']:>3} "
              f"rounded-differs={r['days_where_my_rounded_value_differs']:>3} first>tol={str(r['first_date_over_tolerance'] or '-'):<11} | {r['basis']}")


if __name__ == "__main__":
    main()
