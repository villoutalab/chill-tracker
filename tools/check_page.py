"""Open the tracker page from a folder that holds the page and its data/, click
through it and report what it shows. A development check, not part of the daily job.

Usage: python3 tools/check_page.py <site_dir> <shots_dir> [chrome_path]
(needs the Python package "playwright" and a Chrome or Chromium)
"""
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
