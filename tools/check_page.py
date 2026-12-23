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
    show("Kingston, winter chill, this season", panel(page))
    print("   stations on the map:", page.locator("#map-dots button").count(), "| in the list:", page.eval_on_selector("#station", "e => e.options.length"), "|", page.inner_text("#count-line"), "|", page.inner_text("#hero-eyebrow"))
    page.screenshot(path=f"{shots}/1-computer-top.png", clip={"x": 0, "y": 0, "width": 1280, "height": 1250})

    # read-out under the pointer
    print("   read-out:", point(page, 0.42))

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

    page.click("#tab-heat"); show("Kingston, heat, 2026 season", panel(page))
    page.locator(".card.read").screenshot(path=f"{shots}/4-computer-heat.png")
    page.click("#view-years"); show("Kingston, heat, past years", panel(page))
    page.select_option("#station", "providence"); page.click("#view-season"); show("Providence, heat (ended above normal)", panel(page))
    page.select_option("#model", "gdh"); show("Providence, growing degree hours", panel(page))
    page.select_option("#model", "gdd50")

    page.click("#tab-chill")
    page.select_option("#station", "nfoster"); show("North Foster (daily), winter chill", panel(page))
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
    ctx.close(); browser.close()

print("\nproblems:", len(problems))
for p in problems[:30]:
    print("  ", p)
srv.shutdown()
