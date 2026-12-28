"""Open the tracker page on the days saved by tools/rehearse_year.R and read what it says.

Usage: python3 tools/look_at_days.py <days_dir> <shots_dir> <chrome> [date ...]
Each folder in <days_dir> is the published site as of that date (its data/); the page files are taken from web/.
Clicks through both tabs, every view and a few stations, prints the headlines, and reports script errors, empty
charts and words no reader should see (NaN, undefined, null).
"""
import functools
import http.server
import os
import re
import shutil
import sys
import threading

from playwright.sync_api import sync_playwright

days_dir, shots, chrome = sys.argv[1:4]
web = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "web")
days = sys.argv[4:] or sorted(os.listdir(days_dir))
os.makedirs(shots, exist_ok=True)
problems = []


class Quiet(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *a):
        pass


READ = """() => { const t = id => { const e = document.getElementById(id); return e && !e.hidden ? e.innerText.replace(/\\s+/g, ' ').trim() : ''; };
  return { head: t('headline'), tiles: [...document.querySelectorAll('#tiles .tile')].map(x => x.innerText.replace(/\\s+/g, ' ')).join(' || '),
    keys: t('keys'), note: t('view-note'), status: t('status'), old: t('old-note'), body: document.querySelector('.card.read').innerText,
    menus: ['show', 'yr'].map(i => { const e = document.getElementById(i); return e && e.offsetParent && e.selectedOptions[0] ? e.selectedOptions[0].textContent : ''; }),
    drawn: !!document.querySelector('#chart-box svg') }; }"""

with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path=chrome, args=["--no-sandbox"])
    for day in days:
        root = os.path.join(days_dir, day)
        shutil.copytree(web, root, dirs_exist_ok=True)
        srv = http.server.ThreadingHTTPServer(("127.0.0.1", 0), functools.partial(Quiet, directory=root))
        threading.Thread(target=srv.serve_forever, daemon=True).start()
        ctx = browser.new_context(viewport={"width": 1280, "height": 1000}, reduced_motion="reduce")
        page = ctx.new_page()
        page.on("pageerror", lambda e, d=day: problems.append(f"{d}: script error {str(e)[:200]}"))
        page.goto(f"http://127.0.0.1:{srv.server_address[1]}/index.html")
        try:
            page.wait_for_function("!document.getElementById('panel').hidden", timeout=8000)
        except Exception:
            problems.append(f"{day}: the page did not open")
            ctx.close(); srv.shutdown(); continue
        ids = page.eval_on_selector_all("#station option", "e => e.map(x => x.value)")
        print(f"\n== {day}: {len(ids)} stations on the map; opens on {'chill' if page.get_attribute('#tab-chill', 'aria-pressed') == 'true' else 'heat'}")
        for sid in [i for i in ("kingston", "nfoster") if i in ids] or ids[:1]:
            page.select_option("#station", sid)
            for fam in ("chill", "heat"):
                page.click(f"#tab-{fam}")
                for view in ("season", "years", "compare"):
                    page.click(f"#view-{view}")
                    page.wait_for_timeout(250)
                    d = page.evaluate(READ)
                    where = f"{day} {sid} {fam} {view}"
                    if re.search(r"\bNaN\b|undefined|\bnull\b|Infinity", d["body"]):
                        problems.append(f"{where}: a word no reader should see")
                    if not d["drawn"] and not d["head"].startswith("No "):
                        problems.append(f"{where}: no chart ({d['head']})")
                    if sid == "kingston" or view == "season":
                        print(f"  [{sid} {fam} {view}] {d['head']}")
                    if view == "season":
                        print(f"      tiles: {d['tiles']}\n      legend: {d['keys']}\n      menus: {d['menus']} | status: {d['status']} | note: {d['note']}")
                    if d["old"]:
                        problems.append(f"{where}: says its numbers are old: {d['old']}")
                page.click("#view-season")
                if sid == "kingston":
                    page.wait_for_timeout(200)
                    page.locator(".card.read").screenshot(path=f"{shots}/{day}-{fam}.png")
        ctx.close()
        srv.shutdown()
    browser.close()
print(f"\nproblems: {len(problems)}")
for p in problems:
    print("  ", p)
