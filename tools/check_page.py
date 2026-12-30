"""Open the tracker page from a folder that holds the page and its data/, click
through it and report what it shows. A development check, not part of the daily job.

Usage: python3 tools/check_page.py <site_dir> <shots_dir> [chrome_path]
(needs the Python package "playwright" and a Chrome or Chromium)
"""
import csv
import functools
import http.server
import json
import os
import sys
import threading

from playwright.sync_api import sync_playwright

site, shots = os.path.abspath(sys.argv[1]), os.path.abspath(sys.argv[2])
chrome = sys.argv[3] if len(sys.argv) > 3 else None
os.makedirs(shots, exist_ok=True)


class Quiet(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *a):
        pass


srv = http.server.ThreadingHTTPServer(("127.0.0.1", 0), functools.partial(Quiet, directory=site))
threading.Thread(target=srv.serve_forever, daemon=True).start()
base = f"http://127.0.0.1:{srv.server_address[1]}/"

problems = []


def watch(page, tag):
    page.on("console", lambda m: m.type == "error" and "fonts.g" not in m.text and "ERR_" not in m.text and problems.append(f"[{tag}] console: {m.text[:200]}"))
    page.on("pageerror", lambda e: problems.append(f"[{tag}] error: {str(e)[:300]}"))
    page.on("requestfailed", lambda r: "fonts.g" not in r.url and problems.append(f"[{tag}] failed: {r.url[:120]}"))
    page.on("response", lambda r: r.status >= 400 and "fonts.g" not in r.url and problems.append(f"[{tag}] {r.status}: {r.url[:120]}"))


def panel(page):
    page.wait_for_function("() => !document.getElementById('panel').hidden && document.querySelector('#chart-box svg, #headline')", timeout=8000)
    page.wait_for_timeout(250)
    return {
        "name": page.inner_text("#st-name"), "sub": page.inner_text("#st-sub"),
        "tiles": [t.replace("\n", " | ") for t in page.locator("#tiles .tile").all_inner_texts()],
        "tags": page.eval_on_selector_all("#tiles .tile", "els => els.map(t => (t.querySelector('em') || {}).textContent || '')"),
        "model": page.eval_on_selector("#model", "e => e.options[e.selectedIndex].text"),
        "models": page.eval_on_selector("#model", "e => e.options.length"),
        "headline": page.inner_text("#headline"),
        "keys": page.inner_text("#keys").replace("\n", " | "),
        "note": page.inner_text("#daily-note") if page.is_visible("#daily-note") else "",
        "status": page.inner_text("#status-text"),
    }


def point(page, share):
    """Put the pointer on the chart, `share` of the way across, and return the read-out."""
    page.locator("#chart-box").scroll_into_view_if_needed()
    box = page.locator("#chart-box svg").bounding_box()
    page.mouse.move(box["x"] + box["width"] * share - 4, box["y"] + box["height"] * 0.5)
    page.mouse.move(box["x"] + box["width"] * share, box["y"] + box["height"] * 0.5)
    return page.inner_text("#readout")


MONTHS = {"Jan": 1, "Feb": 2, "Mar": 3, "Apr": 4, "May": 5, "Jun": 6, "Jul": 7, "Aug": 8, "Sept": 9, "Oct": 10, "Nov": 11, "Dec": 12}


def other_year(page, tag, station, model, pick_index, share):
    """Pick another year in the Compare with menu and hold the legend and the read-out against the files."""
    import re
    fam = "chill" if page.get_attribute("#tab-chill", "aria-pressed") == "true" else "heat"
    block = json.load(open(os.path.join(site, "data", "station", station + ".json")))[fam]
    opts = page.eval_on_selector_all("#yr option", "els => els.map(e => [e.value, e.textContent])")
    usable = [q["season"] for q in block["past"] if q["usable"] and q["total"].get(model) is not None]
    print(f"   compare-with menu ({tag}): {len(opts)} choices, newest {opts[:2]}, oldest {opts[-1:]} | complete past seasons in the file: {len(usable)} | shown: {page.is_visible('#yr-row')}")
    if len(opts) != len(set(usable) | {block["last"]["season"]}):
        problems.append(f"[{tag}] the menu has {len(opts)} years, the file {len(set(usable) | {block['last']['season']})}")
    if not os.path.isdir(os.path.join(site, "data", "seasons")) or len(opts) <= pick_index:
        return None
    pick = opts[pick_index][0]
    page.select_option("#yr", pick)
    page.wait_for_function("p => document.getElementById('keys').textContent.indexOf(p) >= 0", arg=pick, timeout=8000)
    d = panel(page)
    curve = [x for x in json.load(open(os.path.join(site, "data", "seasons", station, model + ".json")))["seasons"] if x["season"] == pick][0]["values"]
    keys = json.load(open(os.path.join(site, "data", "seasons", station, model + ".json")))["keys"]
    past = [q for q in block["past"] if q["season"] == pick][0]
    ro = point(page, share)
    print(f"   picked {pick} | legend: {d['keys']}")
    print(f"   read-out: {ro}")
    name = ("winter " + pick) if fam == "chill" else (pick + " season")
    m = re.match(r"(\w+) (\d+): .*" + re.escape(name) + r" ([\d,.]+)", ro)
    if not m:
        problems.append(f"[{tag}] the read-out does not name {name}: {ro}")
    else:
        want = curve[keys.index("%02d-%02d" % (MONTHS[m.group(1)], int(m.group(2))))]
        got = float(m.group(3).replace(",", ""))
        if abs(got - want) > (0.051 if "." in m.group(3) else 0.51):      # the page rounds to the model's own decimals
            problems.append(f"[{tag}] read-out says {got} for {name} on {m.group(1)} {m.group(2)}, the file {want}")
    total = "{:,.1f}".format(past["total"][model]) if model == "cp" else "{:,.0f}".format(past["total"][model])
    if (total + " in all") not in d["keys"]:
        problems.append(f"[{tag}] the legend lacks '{total} in all' for {name}: {d['keys']}")
    if page.locator("#chart-box svg path[stroke='#184453']").count() != 1 or page.locator("#chart-box svg path[stroke='#BF2F6A']").count() != 1:
        problems.append(f"[{tag}] the chart does not hold one pink line for this season and one dark line for {name}")
    return pick


def two_years(page, tag, station, model, a_index, b_index, share):
    """Two past seasons against each other: the Season menu sets the main line, Compare with the dashed one."""
    import re
    if not os.path.isdir(os.path.join(site, "data", "seasons")):
        return
    fam = "chill" if page.get_attribute("#tab-chill", "aria-pressed") == "true" else "heat"
    block = json.load(open(os.path.join(site, "data", "station", station + ".json")))[fam]
    doc = json.load(open(os.path.join(site, "data", "seasons", station, model + ".json")))
    opts = page.eval_on_selector_all("#show option", "els => els.map(e => e.value)")
    a = opts[a_index]
    page.select_option("#show", a)
    page.wait_for_function("p => document.getElementById('keys').textContent.indexOf(p) >= 0", arg=a, timeout=8000)
    rest = page.eval_on_selector_all("#yr option", "els => els.map(e => e.value)")
    if a in rest:
        problems.append(f"[{tag}] {a} is offered on both sides")
    b = rest[b_index]
    page.select_option("#yr", b)
    page.wait_for_function("p => document.getElementById('keys').textContent.indexOf(p) >= 0", arg=b, timeout=8000)
    d = panel(page); ro = point(page, share)
    print(f"   two years ({tag}): {a} against {b} | headline: {d['headline']}")
    print(f"   legend: {d['keys']}")
    print(f"   read-out: {ro}")
    dec = 1 if model == "cp" else 0
    tot = {x["season"]: x["total"][model] for x in block["past"]}
    name = (lambda y: "winter " + y) if fam == "chill" else (lambda y: y + " season")
    for y in (a, b):
        want_total = "{:,.{}f}".format(tot[y], dec)
        if (name(y)[0].upper() + name(y)[1:]) not in d["keys"] or want_total not in d["keys"]:
            problems.append(f"[{tag}] the legend lacks {name(y)} with {want_total}: {d['keys']}")
        m = re.match(r"(\w+) (\d+): .*" + re.escape(name(y)) + r" ([\d,.]+)", ro)
        if not m:
            problems.append(f"[{tag}] the read-out does not name {name(y)}: {ro}")
        else:
            curve = [x for x in doc["seasons"] if x["season"] == y][0]["values"]
            want = curve[doc["keys"].index("%02d-%02d" % (MONTHS[m.group(1)], int(m.group(2))))]
            if abs(float(m.group(3).replace(",", "")) - want) > (0.051 if "." in m.group(3) else 0.51):
                problems.append(f"[{tag}] read-out says {m.group(3)} for {name(y)}, the file {want}")
    # the headline's difference must be the one between the two totals as the legend prints them
    seen = [re.search(re.escape(name(y)[0].upper() + name(y)[1:]) + r": ([\d,.]+\d)", d["keys"]) for y in (a, b)]
    if not all(seen):
        problems.append(f"[{tag}] could not read both totals in the legend: {d['keys']}")
    else:
        va, vb = (float(x.group(1).replace(",", "")) for x in seen)
        diff = round(va - vb, dec)
        word = "level" if diff == 0 else ("more" if diff > 0 else "fewer")
        if word not in d["headline"] or (diff != 0 and (" {:,.{}f} ".format(abs(diff), dec)) not in d["headline"]):
            problems.append(f"[{tag}] headline does not give the difference {diff} of the printed totals {va} and {vb}: {d['headline']}")
    if "this " in ro or page.locator("#chart-box svg [stroke='#BF2F6A'], #chart-box svg [fill='#BF2F6A']").count() != 0:
        problems.append(f"[{tag}] the season in progress still shows in a two-year view")
    if page.locator("#chart-box svg path[stroke='#D55E00']").count() != 1 or page.locator("#chart-box svg path[stroke='#184453']").count() != 1:
        problems.append(f"[{tag}] the two seasons are not drawn as one orange and one dark line")
    widths = page.eval_on_selector_all("#chart-box svg path[stroke='#D55E00'], #chart-box svg path[stroke='#184453']", "els => els.map(e => +e.getAttribute('stroke-width'))")
    if not widths or min(widths) < 2.5 or any(page.eval_on_selector_all("#chart-box svg path[stroke='#184453']", "els => els.map(e => e.getAttribute('stroke-dasharray'))")):
        problems.append(f"[{tag}] the compared season is not a full line of similar weight: widths {widths}")
    return a, b


def tile_tags(tag, d, fam, in_progress, season):
    """Every big number says whose it is: the station's current season, or a normal one."""
    now = ("This winter" if fam == "chill" else "This season") if in_progress else (("Winter " + season) if fam == "chill" else (season + " season"))
    normal = "Normal winter" if fam == "chill" else "Normal season"
    if not d["tags"] or any(t not in (now, normal) for t in d["tags"]) or d["tags"][0] != now:
        problems.append(f"[{tag}] the big numbers are not labelled {now!r} / {normal!r}: {d['tags']}")


# ---------- the download buttons ----------
def station_file(station):
    return json.load(open(os.path.join(site, "data", "station", station + ".json")))


def grab(page, tag, button="#dl-btn"):
    """Click a download button; return the file's name, heading lines and rows, and the line the page shows."""
    with page.expect_download() as dl:
        page.click(button)
    d = dl.value
    path = os.path.join(shots, "dl-" + d.suggested_filename)
    d.save_as(path)
    raw = open(path, "rb").read()
    if any(b > 127 for b in raw):
        problems.append(f"[{tag}] {d.suggested_filename} is not plain ASCII")
    text = raw.decode("utf-8")
    head = [l for l in text.splitlines() if l.startswith("#")]
    rows = list(csv.DictReader([l for l in text.splitlines() if not l.startswith("#")]))
    said = page.inner_text("#dl-all-msg" if button == "#dl-all" else "#dl-msg")
    if d.suggested_filename not in said:
        problems.append(f"[{tag}] the page does not name the saved file: {said}")
    for want in ("# Source of the temperatures", "# How to cite:", "# Data through"):
        if not any(l.startswith(want) for l in head):
            problems.append(f"[{tag}] {d.suggested_filename} lacks the line '{want}'")
    print(f"   file ({tag}): {d.suggested_filename} | {len(rows)} rows | columns {list(rows[0].keys()) if rows else []}")
    return d.suggested_filename, head, rows


def same(got, want):
    """A cell against the value on file: an empty cell for no value, the same number otherwise."""
    return (got == "" and want is None) or (got != "" and want is not None and abs(float(got) - want) < 1e-9)


def leap(fam, season):
    y = int(season[:4]) + 1 if fam == "chill" else int(season)
    return (y % 4 == 0 and y % 100 != 0) or y % 400 == 0


def dl_season(page, tag, station, fam, key):
    """In the season view the file holds the lines of the chart: the two seasons picked and the normal range."""
    block = station_file(station)[fam]
    w = "winter" if fam == "chill" else "season"
    show = page.eval_on_selector("#show", "e => e.value")
    menus = page.is_visible("#yr-row")
    yr = page.eval_on_selector("#yr", "e => e.value") if menus else ""
    name, head, rows = grab(page, tag)
    keys = block["keys"]
    curves = {}
    path = os.path.join(site, "data", "seasons", station, key + ".json")
    if os.path.exists(path):
        curves = {x["season"]: x["values"] for x in json.load(open(path))["seasons"]}

    def past(season):
        v = list(curves[season])
        if not leap(fam, season):
            v[keys.index("02-29")] = None       # the year files carry Feb 28 over a Feb 29 that did not exist
        return v

    a_name = show or block["season"]
    if show:
        a = past(show)
    else:
        a = [None] * len(keys)
        for d, v in zip(block["dates"], block["this"][key]):
            a[keys.index(d[5:])] = v
    b = past(yr) if yr else None
    normal = block["normal"].get(key) if menus and block.get("normal") else None
    want_cols = ["month", "day", f"{w}_{a_name}"] + ([f"{w}_{yr}"] if yr else []) + (["normal_low", "normal_middle", "normal_high"] if normal else [])
    if not rows or list(rows[0].keys()) != want_cols:
        problems.append(f"[{tag}] {name}: columns {list(rows[0].keys()) if rows else None}, expected {want_cols}")
        return
    if f"_{a_name}" not in name or (yr and f"_vs_{yr}" not in name):
        problems.append(f"[{tag}] the file name {name} does not name the seasons on screen ({a_name}, {yr})")
    seen, bad = set(), 0
    for r in rows:
        i = keys.index("%02d-%02d" % (int(r["month"]), int(r["day"])))
        seen.add(i)
        ok = same(r[want_cols[2]], a[i]) and (b is None or same(r[f"{w}_{yr}"], b[i]))
        if normal:
            ok = ok and same(r["normal_low"], normal["p10"][i]) and same(r["normal_middle"], normal["p50"][i]) and same(r["normal_high"], normal["p90"][i])
        bad += 0 if ok else 1
    missing = [keys[i] for i in range(len(keys)) if i not in seen and (a[i] is not None or (b is not None and b[i] is not None))]
    if bad or missing:
        problems.append(f"[{tag}] {name}: {bad} rows differ from the files, days with a value left out: {missing[:5]}")
    if not any(a_name in l for l in head[:2]) or (yr and not any(yr in l for l in head[:2])):
        problems.append(f"[{tag}] {name}: the heading does not name the seasons: {head[:2]}")
    return name, rows


def dl_years(page, tag, station, fam, key):
    block = station_file(station)[fam]
    w = "winter" if fam == "chill" else "season"
    name, head, rows = grab(page, tag)
    usable = [p for p in block["past"] if p["usable"] and p["total"].get(key) is not None][-20:]
    live = bool(block["in_progress"])
    now = block["this"][key][-1]
    want = [(p["season"], (p.get("todate") or {}).get(key) if live else None, p["total"][key]) for p in usable] + [(block["season"], now if live else None, None if live else now)]
    by = [c for c in (rows[0].keys() if rows else []) if c.startswith("total_by_")]
    if len(rows) != len(want) or (live and len(by) != 1) or (not live and by):
        problems.append(f"[{tag}] {name}: {len(rows)} rows and columns {list(rows[0].keys()) if rows else None}; expected {len(want)} rows")
        return
    for r, (season, sofar, total) in zip(rows, want):
        if r[w] != season or not same(r[w + "_total"], total) or (live and not same(r[by[0]], sofar)):
            problems.append(f"[{tag}] {name}: row {r} differs from the station file ({season}, {sofar}, {total})")
            break


def dl_compare(page, tag, a_id, b_id, fam, key):
    name, head, rows = grab(page, tag)
    if not rows or list(rows[0].keys()) != ["date", a_id, b_id] or a_id not in name or b_id not in name:
        problems.append(f"[{tag}] {name}: columns {list(rows[0].keys()) if rows else None}, expected date, {a_id}, {b_id}")
        return
    A, B = ({d: v for d, v in zip(f[fam]["dates"], f[fam]["this"][key])} for f in (station_file(a_id), station_file(b_id)))
    days = sorted(d for d in set(A) | set(B) if A.get(d) is not None or B.get(d) is not None)
    if [r["date"] for r in rows] != days or any(not same(r[a_id], A.get(r["date"])) or not same(r[b_id], B.get(r["date"])) for r in rows):
        problems.append(f"[{tag}] {name}: the rows differ from the two station files")


def dl_all(page, tag, station, fam, column, key):
    block = station_file(station)[fam]
    name, head, rows = grab(page, tag, "#dl-all")
    if [r["date"] for r in rows] != block["dates"] or column not in rows[0] or any(not same(r[column], v) for r, v in zip(rows, block["this"][key])) or len(rows[0]) < 4:
        problems.append(f"[{tag}] {name}: not the station's current season with every model ({list(rows[0].keys()) if rows else None})")


def pick_years(page, show, yr):
    page.select_option("#show", show)
    if show:
        page.wait_for_function("p => document.getElementById('keys').textContent.indexOf(p) >= 0", arg=show, timeout=8000)
    if yr:
        page.select_option("#yr", yr)
        page.wait_for_function("p => document.getElementById('keys').textContent.indexOf(p) >= 0", arg=yr, timeout=8000)
    panel(page)


def downloads(page, tag, full):
    """Each download holds what is on screen where its button stands."""
    panel(page)
    dl_season(page, f"{tag}, this winter against last winter", "kingston", "chill", "cp")
    pick_years(page, "2008-09", "2014-15")
    dl_season(page, f"{tag}, two past winters", "kingston", "chill", "cp")
    if not full:
        pick_years(page, "", ""); return
    pick_years(page, "2007-08", "2014-15")
    got = dl_season(page, f"{tag}, a leap winter against a plain one", "kingston", "chill", "cp")
    if got:
        feb29 = [r for r in got[1] if r["month"] == "2" and r["day"] == "29"]
        if len(feb29) != 1 or feb29[0]["winter_2007-08"] == "" or feb29[0]["winter_2014-15"] != "":
            problems.append(f"[{tag}] Feb 29 is not kept for the leap winter alone: {feb29}")
    pick_years(page, "", "")
    page.select_option("#model", "utah"); panel(page)
    dl_season(page, f"{tag}, Utah model", "kingston", "chill", "utah_neg")
    page.select_option("#model", "cp"); panel(page)
    page.click("#view-years"); panel(page)
    dl_years(page, f"{tag}, past years", "kingston", "chill", "cp")
    page.click("#view-compare"); page.select_option("#cmp-b", "providence"); panel(page)
    dl_compare(page, f"{tag}, two stations", "kingston", "providence", "chill", "cp")
    page.select_option("#cmp-b", "nfoster"); panel(page)
    dl_compare(page, f"{tag}, with a daily station", "kingston", "nfoster", "chill", "cp")
    page.select_option("#cmp-b", "providence"); page.click("#view-season"); panel(page)
    if page.is_visible("#dl-all"):
        problems.append(f"[{tag}] the every-model download shows while the table is closed")
    page.click("#all-btn"); panel(page)
    dl_all(page, f"{tag}, every model", "kingston", "chill", "chill_portions", "cp")
    page.click("#tab-heat"); panel(page)
    dl_all(page, f"{tag}, every model, heat", "kingston", "heat", "gdd_base50_sine", "gdd50")
    page.click("#all-btn"); panel(page)
    dl_season(page, f"{tag}, heat", "kingston", "heat", "gdd50")
    pick_years(page, "2009", "2021")
    dl_season(page, f"{tag}, heat, two past seasons", "kingston", "heat", "gdd50")
    page.click("#view-years"); panel(page)
    dl_years(page, f"{tag}, heat, past years", "kingston", "heat", "gdd50")
    page.click("#view-season"); pick_years(page, "", "")
    page.select_option("#station", "nfoster"); panel(page)
    dl_season(page, f"{tag}, heat at a station that started late (drawn alone)", "nfoster", "heat", "gdd50")
    page.click("#tab-chill"); panel(page)
    dl_season(page, f"{tag}, a daily station", "nfoster", "chill", "cp")
    page.select_option("#station", "kingston"); panel(page)
    said = page.is_visible("#dl-msg")
    if said:
        problems.append(f"[{tag}] the line about the saved file stays after the chart changed")


NAMES = """() => {
  const R = (e, trim) => { const q = e.getBoundingClientRect(); return {l: q.left, r: q.right, t: q.top + trim, b: q.bottom - trim}; };
  const hit = (a, b) => Math.min(a.r, b.r) - Math.max(a.l, b.l) > 0.5 && Math.min(a.b, b.b) - Math.max(a.t, b.t) > 0.5;
  const names = [...document.querySelectorAll('#map-dots .lab')].map(e => ({name: e.textContent, ...R(e, 3)}));
  const dots = [...document.querySelectorAll('#map-dots .dot')].map(e => ({name: e.getAttribute('aria-label'), ...R(e.querySelector('i'), 0)}));
  const m = R(document.querySelector('#map'), 0), out = [];
  names.forEach((a, i) => {
    names.slice(i + 1).forEach(b => { if (hit(a, b)) out.push(a.name + ' runs into ' + b.name); });
    dots.forEach(d => { if (hit(a, d)) out.push(a.name + ' runs into the dot of ' + d.name); });
    if (a.l < m.l || a.r > m.r || a.t < m.t - 3 || a.b > m.b + 3) out.push(a.name + ' runs off the map');
  });
  return out;
}"""


def names_clear(browser, widths=(360, 390, 768, 1280)):
    """No station name on the map may touch a dot, another name or the edge: as the page opens, and with every station picked."""
    looked = 0
    for w in widths:
        ctx = browser.new_context(viewport={"width": w, "height": 844}, device_scale_factor=2)
        page = ctx.new_page(); watch(page, f"map names, {w} px")
        page.goto(base + "index.html"); page.wait_for_selector("#map-dots .dot"); page.wait_for_timeout(700)
        for x in page.evaluate(NAMES): problems.append(f"[map names, {w} px, as it opens] {x}")
        looked += 1
        for v in page.eval_on_selector_all("#station option", "els => els.map(e => e.value)"):
            page.select_option("#station", v); page.wait_for_timeout(40)
            for x in page.evaluate(NAMES): problems.append(f"[map names, {w} px, {v} picked] {x}")
            looked += 1
        ctx.close()
    print("   names on the map: looked at", looked, "maps, at widths", ", ".join(map(str, widths)))


def season_of(station, fam):
    b = json.load(open(os.path.join(site, "data", "station", station + ".json")))[fam]
    return bool(b["in_progress"]), b["season"]


def show(tag, d):
    print(f"--- {tag}")
    for k, v in d.items():
        if v not in ("", [], None):
            print(f"   {k}: {v}")


with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path=chrome, args=["--no-sandbox"]) if chrome else pw.chromium.launch()

    # ---- computer
    ctx = browser.new_context(viewport={"width": 1280, "height": 900}, device_scale_factor=1)
    page = ctx.new_page(); watch(page, "computer")
    page.goto(base + "index.html")
    d = panel(page); show("Kingston, winter chill, this season", d)
    tile_tags("computer, Kingston, winter chill", d, "chill", *season_of("kingston", "chill"))
    print("   stations on the map:", page.locator("#map-dots button").count(), "| in the list:", page.eval_on_selector("#station", "e => e.options.length"), "|", page.inner_text("#count-line"), "|", page.inner_text("#hero-eyebrow"))
    page.screenshot(path=f"{shots}/1-computer-top.png", clip={"x": 0, "y": 0, "width": 1280, "height": 1250})

    # read-out under the pointer
    print("   read-out:", point(page, 0.42))

    # another year against this one
    picked = other_year(page, "computer", "kingston", "cp", 8, 0.42)
    page.locator(".card.read").screenshot(path=f"{shots}/2b-computer-other-year.png")
    if picked:
        page.select_option("#station", "narragansett"); d = panel(page)      # few seasons on file: back to the last one
        print("   same view at the USDA site: menu shown:", page.is_visible("#yr-row"), "| choice:", page.eval_on_selector("#yr", "e => e.value") or "last", "| legend:", d["keys"])
        page.select_option("#station", "kingston"); d = panel(page)
        if page.eval_on_selector("#yr", "e => e.selectedIndex") != 0:
            problems.append("[computer] the year stayed picked after a station without it")
        page.select_option("#model", "ch"); other_year(page, "computer, chill hours", "kingston", "ch", 3, 0.6); page.select_option("#model", "cp")
        # two past winters against each other, then the plain view again
        two_years(page, "computer, a past winter against the last one", "kingston", "cp", 18, 0, 0.55)
        two_years(page, "computer", "kingston", "cp", 18, 11, 0.55)
        tile_tags("computer, two past winters on the chart", panel(page), "chill", *season_of("kingston", "chill"))
        page.locator(".card.read").screenshot(path=f"{shots}/2c-computer-two-years.png")
        page.select_option("#station", "narragansett"); d = panel(page)
        print("   two years, then the USDA site: Season:", page.eval_on_selector("#show", "e => e.options[e.selectedIndex].textContent"), "| Compare with:", page.eval_on_selector("#yr", "e => e.options[e.selectedIndex].textContent"), "| legend:", d["keys"])
        page.select_option("#station", "kingston"); d = panel(page)
        if page.eval_on_selector("#show", "e => e.value") != "" or "This winter" not in d["keys"] or "Last winter" not in d["keys"]:
            problems.append("[computer] the plain view did not come back after a station without the picked years: " + d["keys"])

    page.click("#view-years"); show("Kingston, past years", panel(page))
    print("   read-out:", point(page, 0.6), "| note:", page.inner_text("#view-note"))
    page.locator(".card.read").screenshot(path=f"{shots}/2-computer-years.png")

    page.click("#view-compare"); show("Kingston with Providence", panel(page))
    print("   read-out:", point(page, 0.3))
    page.locator(".card.read").screenshot(path=f"{shots}/3-computer-compare.png")
    page.select_option("#cmp-b", "nfoster"); show("Kingston with North Foster (a daily station)", panel(page))
    page.select_option("#cmp-b", "worcester"); page.select_option("#model", "ch"); show("Kingston with Worcester, chill hours", panel(page))

    page.click("#view-season"); page.select_option("#model", "utah"); show("Kingston, Utah model", panel(page))
    print("   note:", page.inner_text("#view-note"))
    page.select_option("#model", "cp")

    page.click("#tab-heat"); d = panel(page); show("Kingston, heat, 2026 season", d)
    tile_tags("computer, Kingston, heat", d, "heat", *season_of("kingston", "heat"))
    page.locator(".card.read").screenshot(path=f"{shots}/4-computer-heat.png")
    if other_year(page, "computer, heat", "kingston", "gdd50", 5, 0.7):
        two_years(page, "computer, heat", "kingston", "gdd50", 17, 4, 0.7)
        page.select_option("#show", ""); panel(page)
    page.click("#view-years"); show("Kingston, heat, past years", panel(page))
    page.select_option("#station", "providence"); page.click("#view-season"); show("Providence, heat (ended above normal)", panel(page))
    page.select_option("#model", "gdh"); show("Providence, growing degree hours", panel(page))
    page.select_option("#model", "gdd50")

    page.click("#tab-chill")
    page.select_option("#station", "nfoster"); d = panel(page); show("North Foster (daily), winter chill", d)
    tile_tags("computer, North Foster, winter chill", d, "chill", *season_of("nfoster", "chill"))
    page.click("#all-btn"); page.wait_for_timeout(150)
    print("   all models table:", page.inner_text("#all-box").replace("\n", " | ")[:600])
    page.locator(".card.read").screenshot(path=f"{shots}/5-computer-daily-station.png")
    page.click("#tab-heat"); show("North Foster, heat (season began late)", panel(page))
    page.click("#tab-chill")
    page.select_option("#station", "narragansett"); show("Westerly USDA site (no normal)", panel(page))
    page.click("#view-years"); show("Westerly USDA site, past years", panel(page)); page.click("#view-season")
    page.select_option("#station", "kingston")
    print("   all models table, Kingston:", page.inner_text("#all-box").replace("\n", " | ")[:900])
    page.click("#all-btn")

    for text in ["Foster", "02881", "warren", "Wes", "Springfield", "99999", "Scituate, MA"]:
        page.fill("#place", text); page.click("#find-btn"); page.wait_for_timeout(500)
        print(f"   find '{text}':", page.inner_text("#found"), "->", page.inner_text("#st-name"))
    page.fill("#place", "Foster"); page.click("#find-btn"); page.wait_for_timeout(400)
    page.locator("section.card").first.screenshot(path=f"{shots}/6-computer-map.png")

    page.goto(base + "index.html#models"); page.wait_for_timeout(400)
    page.locator("#models").screenshot(path=f"{shots}/7-computer-models.png")
    page.goto(base + "methods.html"); page.wait_for_timeout(300)
    page.screenshot(path=f"{shots}/8-computer-methods.png", clip={"x": 0, "y": 0, "width": 1280, "height": 1100})
    print("   methods page: h2 count", page.locator("article h2").count(), "| cite section:", page.locator("#cite").count())
    ctx.close()

    # ---- numbers that are no longer renewed: the page has to notice by itself
    import datetime
    ran = datetime.datetime.fromisoformat(json.load(open(os.path.join(site, "data", "stations.json")))["updated"].replace("Z", "+00:00"))
    for hours, tag in ((30, "a day later"), (60, "two and a half days later")):
        ctx = browser.new_context(viewport={"width": 390, "height": 844}, device_scale_factor=2, is_mobile=True, has_touch=True)
        page = ctx.new_page(); watch(page, "old numbers")
        page.clock.set_fixed_time(ran + datetime.timedelta(hours=hours))
        page.goto(base + "index.html"); page.wait_for_function("!document.getElementById('panel').hidden", timeout=8000)
        shown, status = page.is_visible("#old-note"), page.inner_text("#status")
        print(f"   numbers read {tag}: notice {'shown' if shown else 'not shown'} | status: {status}")
        if shown != (hours > 48) or ("Not updated since" in status) != (hours > 48):
            problems.append(f"[old numbers] {tag} the notice is {'shown' if shown else 'missing'}; status: {status}")
        if shown:
            print("      ", page.inner_text("#old-note"))
            page.evaluate("document.getElementById('old-note').scrollIntoView({block: 'center'})"); page.wait_for_timeout(200)
            page.screenshot(path=f"{shots}/14-phone-old-numbers.png")
        ctx.close()

    # ---- the names on the map
    names_clear(browser)

    # ---- the download buttons, in every view
    if os.path.isdir(os.path.join(site, "data", "seasons")):
        ctx = browser.new_context(viewport={"width": 1280, "height": 900}, device_scale_factor=1)
        page = ctx.new_page(); watch(page, "downloads")
        page.goto(base + "index.html")
        downloads(page, "computer", True)
        ctx.close()
        ctx = browser.new_context(viewport={"width": 390, "height": 844}, device_scale_factor=2, is_mobile=True, has_touch=True)
        page = ctx.new_page(); watch(page, "downloads, phone")
        page.goto(base + "index.html")
        downloads(page, "phone", False)
        page.evaluate("document.getElementById('dl-btn').scrollIntoView({block: 'center'})"); page.wait_for_timeout(200)
        page.click("#dl-btn"); page.wait_for_timeout(300)
        page.screenshot(path=f"{shots}/13-phone-download.png")
        ctx.close()

    # ---- phone
    ctx = browser.new_context(viewport={"width": 390, "height": 844}, device_scale_factor=2, is_mobile=True, has_touch=True)
    page = ctx.new_page(); watch(page, "phone")
    page.goto(base + "index.html"); d = panel(page)
    show("phone: " + d["name"], d)
    wide = page.evaluate("() => document.documentElement.scrollWidth - document.documentElement.clientWidth")
    print("   sideways overflow on the phone (px):", wide)
    page.screenshot(path=f"{shots}/9-phone-top.png", clip={"x": 0, "y": 0, "width": 390, "height": 2050})
    page.locator("#models").screenshot(path=f"{shots}/10-phone-models.png")
    page.goto(base + "methods.html"); page.wait_for_timeout(300)
    print("   methods sideways overflow (px):", page.evaluate("() => document.documentElement.scrollWidth - document.documentElement.clientWidth"))
    page.goto(base + "index.html"); panel(page)
    if other_year(page, "phone", "kingston", "cp", 4, 0.5):
        page.evaluate("document.getElementById('view-season').scrollIntoView()"); page.wait_for_timeout(300)
        page.screenshot(path=f"{shots}/11-phone-other-year.png")
        two_years(page, "phone", "kingston", "cp", 18, 11, 0.5)
        page.evaluate("document.getElementById('view-season').scrollIntoView()"); page.wait_for_timeout(300)
        page.screenshot(path=f"{shots}/12-phone-two-years.png")
        print("   sideways overflow with a year picked (px):", page.evaluate("() => document.documentElement.scrollWidth - document.documentElement.clientWidth"))
    ctx.close()

    # a year whose file cannot be had: the chart still comes, with last season and a plain note
    if os.path.isdir(os.path.join(site, "data", "seasons")):
        ctx = browser.new_context(viewport={"width": 1280, "height": 900})
        page = ctx.new_page(); errs = []
        page.on("pageerror", lambda e: errs.append(str(e)[:200]))
        page.route("**/data/seasons/**", lambda route: route.abort())
        page.goto(base + "index.html"); panel(page)
        opts = page.eval_on_selector_all("#yr option", "els => els.map(e => e.value)")
        if len(opts) > 2:
            page.select_option("#yr", opts[2])
            page.wait_for_function("() => /could not be loaded/.test(document.getElementById('view-note').textContent)", timeout=8000)
            print("   year file missing:", page.inner_text("#view-note"), "| last season's line still drawn:", page.locator("#chart-box svg path[stroke='#184453']").count() == 1, "| errors:", errs)
            if errs or page.locator("#chart-box svg path[stroke='#184453']").count() != 1:
                problems.append("[missing year file] the chart did not fall back cleanly")
        ctx.close()
    browser.close()

print("\nproblems:", len(problems))
for p in problems[:30]:
    print("  ", p)
srv.shutdown()
