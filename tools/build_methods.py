"""Build web/methods.html from METHODS.md, in the tracker page's look.

Usage: python3 -I tools/build_methods.py METHODS.md web/index.html web/methods.html
(needs the Python package "markdown"). Run it again whenever METHODS.md changes.
"""
import re
import sys

import markdown

src, index, out = sys.argv[1], sys.argv[2], sys.argv[3]
md = open(src, encoding="utf-8").read()
md = re.sub(r"\A# Methods\s*", "", md)                       # the page has its own title
# bare web addresses become links (the file writes them out in full, as a text file should)
md = re.sub(r"(?<![<(\[\"=])\bhttps?://[^\s<>)]+", lambda m: "<" + m.group(0).rstrip(".,;") + ">" + m.group(0)[len(m.group(0).rstrip(".,;")):], md)
body = markdown.markdown(md, extensions=["tables", "toc"], output_format="html5")
body = body.replace("<table>", '<div class="scroll"><table>').replace("</table>", "</table></div>")
body = re.sub(r'<a href="(https?://[^"]+)"', r'<a href="\1" rel="noopener"', body)

page = open(index, encoding="utf-8").read()
header = page[page.index('<header class="site-head">'):page.index("</header>") + len("</header>")]
header = header.replace('<a href="#top" aria-current="page">Grower tools</a>', '<a href="index.html" aria-current="page">Grower tools</a>')
footer = page[page.index('<footer class="site-foot"'):page.index("</footer>") + len("</footer>")]
fonts = re.search(r'<link rel="stylesheet" href="https://fonts\.googleapis\.com.*?</noscript>', page, re.S).group(0)

extra = """
<h2 id="shown">Stations on the page</h2>
<p>The page shows a station only while it is reporting. A station with no complete day in the last three days leaves the map until its readings return; in December 2026 that is Newport, whose airport sensor has sent no temperature since August 1, 2026. North Kingstown (Quonset airport) is read by the tracker but not shown: none of its last 20 seasons was complete enough to compare with other years, and it reports whole degrees Celsius.</p>
<p>The USDA soil-climate station appears on the page as Westerly (USDA site). Its official name is the Narragansett Tribal site of the Soil Climate Analysis Network (site 3053). It stands in Westerly, about a mile and a half from the airport station, and it has fewer than ten complete seasons on record, so the page shows its totals without a normal.</p>
<p>At the two daily stations, North Foster and West Thompson Lake, the page shows chill portions, degree days and growing degree hours, and leaves out the other chill models. Rebuilt from one high and one low a day, chill portions stayed within 3.4% of the measured season total at Kingston and Providence over 21 and 22 seasons, while the other chill models were off by 2 to 11% on average.</p>

<h2 id="cite">How to cite</h2>
<p>Cite the tracker, the station and the day you read it. For example:</p>
<p class="cite">Villouta Lab chill and growing degree day tracker (2026), Kingston (URI). Temperatures from NOAA NCEI, U.S. Climate Reference Network. Retrieved 2026-12-23.</p>
<p>Every file from the Download data button starts with this line, filled in for its station and date. The temperatures belong to the agencies that measure them: NOAA's National Centers for Environmental Information, the National Weather Service and FAA airport network (read from the Iowa Environmental Mesonet archive), the USDA Natural Resources Conservation Service, and the National Weather Service cooperative observers (read from RCC-ACIS).</p>

<h2 id="nearest">Finding the nearest station</h2>
<p>The Find nearest box measures the straight-line distance from the middle of your ZIP code area, or of your town's ZIP code areas, to each station. ZIP code areas are the U.S. Census Bureau's 2010 ZIP Code Tabulation Areas. Post-office place names come from the GeoNames postal code list (Creative Commons Attribution). The nearest station is not always the most alike: a farm on a hill, in a frost pocket or near the bay can run differently from a station a few miles away.</p>

<h2 id="code">Code and records</h2>
<p>The code, the tests, a record of every daily update and the validation tables are public at <a href="https://github.com/villoutalab/chill-tracker" rel="noopener">github.com/villoutalab/chill-tracker</a>.</p>
"""

html = f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Chill and growing degree day methods</title>
<meta name="claude:search" content="The methods page of the Villouta Lab chill and growing degree day tracker. It says which weather stations are read and from which public sources, how each chill model and degree day method is calculated, how gaps and quality checks are handled, what normal means, and how to cite the numbers. Plain page with tables and formulas.">
<meta name="description" content="How the Villouta Lab tracker turns public temperature records into winter chill and growing degree day totals for Rhode Island and nearby Connecticut and Massachusetts.">
<link rel="icon" href="assets/logo-badge.png">
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
{fonts}
<style>
:root{{
  /* Same palette and faces as the tracker page; one reading column, 46rem wide. */
  --ink:#13272D; --ink-2:#4B6066; --paper:#F4F6F3; --card:#FFFFFF; --line:#D2DBD7;
  --teal-900:#103440; --teal-800:#184453; --teal-600:#2C6375; --mist:#AEC6C8; --on-teal:#EFF5F2; --accent:#BF2F6A; --accent-soft:#FF93B9;
  --display:Besley,Georgia,serif; --body:'IBM Plex Sans','Helvetica Neue',Arial,sans-serif; --mono:'IBM Plex Mono',ui-monospace,Menlo,monospace;
  color-scheme:light;
}}
*{{box-sizing:border-box}}
html{{-webkit-text-size-adjust:100%}}
body{{margin:0;min-height:100vh;display:flex;flex-direction:column;background:var(--paper);color:var(--ink);font-family:var(--body);font-size:17px;line-height:1.6}}
a{{color:var(--ink);text-decoration-color:var(--accent);text-decoration-thickness:2px;text-underline-offset:.2em}}a:hover{{color:var(--accent)}}
:focus-visible{{outline:3px solid var(--accent);outline-offset:2px}}
@media (prefers-reduced-motion:reduce){{*,*::before,*::after{{animation:none!important;transition:none!important}}}}
.wrap{{max-width:1152px;margin:0 auto;padding-left:24px;padding-right:24px}}
.gt-foot{{display:grid;grid-template-columns:1.3fr 1fr 1fr;gap:28px 48px}}
.site-head{{background:var(--teal-900);color:var(--on-teal);border-bottom:3px solid var(--teal-600)}}
.head-row{{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px 32px;padding-top:10px;padding-bottom:10px}}
.brand{{display:flex;align-items:center;gap:11px;text-decoration:none;color:var(--on-teal)}}.brand:hover{{color:var(--on-teal)}}
.brand img{{height:46px;width:auto;display:block}}
.brand strong{{display:block;font-family:var(--display);font-weight:600;font-size:19px;line-height:1.1}}
.brand small{{display:block;margin-top:2px;font-family:var(--mono);font-size:10.5px;line-height:1.3;letter-spacing:.07em;text-transform:uppercase;color:var(--mist)}}
.site-nav{{display:flex;flex-wrap:wrap;gap:2px 4px;margin:0 -10px}}
.site-nav a{{padding:7px 10px;font-size:15px;font-weight:500;text-decoration:none;color:var(--mist);border-bottom:2px solid transparent}}
.site-nav a:hover{{color:var(--on-teal)}}
.site-nav a[aria-current=page]{{color:var(--on-teal);border-bottom-color:var(--accent-soft)}}
html.embed .site-head,html.embed .site-foot{{display:none}}
.band{{background:var(--teal-800);color:var(--on-teal)}}
.band .wrap{{padding-top:40px;padding-bottom:40px}}
.band p{{margin:0 0 10px;font-family:var(--mono);font-size:12px;font-weight:500;letter-spacing:.08em;text-transform:uppercase;color:var(--mist)}}
.band a{{color:var(--mist);text-decoration-color:var(--accent-soft)}}
.band h1{{margin:0;font-family:var(--display);font-weight:600;font-size:40px;line-height:1.1;letter-spacing:-.01em;text-wrap:balance}}
article{{width:100%;max-width:calc(46rem + 48px);margin:0 auto;padding:36px 24px 64px}}
article h2{{margin:2.2em 0 .5em;padding-top:14px;border-top:2px solid var(--ink);font-family:var(--display);font-weight:600;font-size:25px;line-height:1.2;text-wrap:balance}}
article h2:first-child{{margin-top:0}}
article p,article li{{color:var(--ink);overflow-wrap:anywhere}}
article ul{{padding-left:1.2em}}article li{{margin:.35em 0}}
article code{{font-family:var(--mono);font-size:.88em;background:#E8EDE9;padding:1px 4px;border-radius:3px;overflow-wrap:anywhere}}
.scroll{{overflow-x:auto;margin:1em 0;border:1px solid var(--line);border-radius:6px;background:var(--card)}}
table{{width:100%;border-collapse:collapse;font-size:14.5px;line-height:1.45}}
th,td{{padding:8px 12px;border-bottom:1px solid var(--line);text-align:left;vertical-align:top}}
thead th{{font-family:var(--mono);font-size:11.5px;font-weight:500;color:var(--ink-2)}}
tbody tr:last-child td{{border-bottom:0}}
.cite{{padding:12px 14px;border:1px solid var(--line);border-radius:6px;background:var(--card);font-size:15.5px}}
@media (max-width:900px){{.gt-foot{{grid-template-columns:minmax(0,1fr)}}}}
@media (max-width:600px){{body{{font-size:16px}}.wrap{{padding-left:16px;padding-right:16px}}.band h1{{font-size:31px}}article{{padding:24px 16px 44px}}article h2{{font-size:22px}}th,td{{min-width:9.5rem}}}}
</style>
</head>
<body>

{header}

<div class="band"><div class="wrap">
<p><a href="index.html">Grower tools</a> · Methods</p>
<h1>How the numbers are calculated</h1>
</div></div>

<article>
{body}
{extra}
<p style="margin-top:2.4em"><a href="index.html">Back to the chill and growing degree day tracker</a></p>
</article>

{footer}

<script>if (/[?&]embed=1/.test(location.search)) document.documentElement.classList.add('embed');</script>
</body>
</html>
"""
open(out, "w", encoding="utf-8").write(html)
print(out, len(html), "chars;", html.count("<h2"), "sections;", html.count("<table>"), "tables")
