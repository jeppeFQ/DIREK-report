"""Browsertest af barometeret.

Åbner barometeret i en headless Chromium, indtaster testtilfældene fra
tests/browser/tilfaelde.json og sammenligner de tal, appen viser, med de tal,
funktionerne i R/ giver for de samme tilfælde (tests/browser/forventet.R).

Virker både mod den eksporterede Shinylive-app (webR i browseren) og mod
appen kørt i almindelig R:

    # Shinylive (som på den publicerede side), efter quarto render:
    python3 -m http.server --directory _site 8000 &
    python3 tests/browser/test_barometer.py http://127.0.0.1:8000/barometer-app/

    # Almindelig R:
    Rscript -e 'shiny::runApp("_byg/app", port = 8780)' &
    python3 tests/browser/test_barometer.py http://127.0.0.1:8780/

Kræver: pip install playwright && python3 -m playwright install chromium
Køres fra projektets rodmappe.
"""

import argparse
import json
import math
import subprocess
import sys
import time
from pathlib import Path

from playwright.sync_api import sync_playwright

ROD = Path(__file__).resolve().parents[2]
TAL = ["andel", "forandring", "n_arbejdssteder", "p10", "p25", "p50", "p75", "p90",
       "interval", "udg_steget", "udg_faldet"]
TEKST = ["dimension", "branche", "stoerrelse", "sektor", "region", "udvidet", "udgangspunkt_jer"]


def forventede_tal(fil):
    if fil:
        return json.loads(Path(fil).read_text(encoding="utf-8"))
    ud = subprocess.run(
        ["Rscript", "tests/browser/forventet.R"], cwd=ROD, check=True,
        capture_output=True, text=True, encoding="utf-8",
    )
    return json.loads(ud.stdout)


def forskelle(vist, forventet, hvad):
    """Liste over forskelle mellem appens tal og de forventede."""
    fejl = []
    if len(vist) != len(forventet):
        return [f"{hvad}: {len(vist)} rækker, forventede {len(forventet)}"]
    for v, f in zip(vist, forventet):
        for k in TAL + TEKST:
            if k not in f:
                continue
            a, b = v.get(k), f.get(k)
            if k in TAL and a is not None and b is not None:
                if not math.isclose(float(a), float(b), rel_tol=1e-9, abs_tol=1e-6):
                    fejl.append(f"{hvad} {f['dimension']} {k}: appen {a}, R {b}")
            elif a != b:
                fejl.append(f"{hvad} {f['dimension']} {k}: appen {a!r}, R {b!r}")
    return fejl


def find_appens_ramme(side, timeout):
    """Den ramme (frame), appen kører i. Shinylive lægger appen i en iframe."""
    slut = time.time() + timeout
    while time.time() < slut:
        for ramme in side.frames:
            try:
                if ramme.evaluate("() => !!(window.Shiny && document.getElementById('testdata') && document.getElementById('testdata').textContent.length > 2)"):
                    return ramme
            except Exception:
                pass
        time.sleep(0.5)
    raise TimeoutError("Appen blev ikke indlæst (fandt ikke #testdata).")


SAET_VALG = """([id, vaerdi, valgfri]) => {
  const el = document.getElementById(id);
  if (!el) { if (valgfri) return; throw new Error('Mangler input ' + id); }
  if (el.selectize) { el.selectize.setValue(String(vaerdi)); }
  else { el.value = String(vaerdi); el.dispatchEvent(new Event('change', {bubbles: true})); }
}"""


def udfyld_antal(ramme, antal, suffiks=""):
    for navn in ["ansatte", "kvinder", "seniorer", "indvandrere"]:
        v = antal.get(navn)
        ramme.fill(f"#{navn}{suffiks}", "" if v is None else str(v))


def laes_testdata(ramme):
    tekst = ramme.evaluate("() => document.getElementById('testdata').textContent")
    return json.loads(tekst)


def vent_paa(ramme, betingelse, timeout):
    slut = time.time() + timeout
    sidste = None
    while time.time() < slut:
        try:
            sidste = laes_testdata(ramme)
            if betingelse(sidste):
                return sidste
        except (json.JSONDecodeError, Exception):
            pass
        time.sleep(0.3)
    return sidste


def koer_tilfaelde(side, url, t, forventet, timeout):
    side.goto(url)
    ramme = find_appens_ramme(side, timeout)
    # Sektorvalget er skjult, når tallene ikke kan skelne mellem sektorerne
    # (forventet.R bruger så begge sektorer); de andre valg skal altid findes.
    for id_, vaerdi, valgfri in [("branche", t["branche"], False), ("sektor", t["sektor"], True),
                                 ("region", t["region"], False)]:
        ramme.evaluate(SAET_VALG, [id_, vaerdi, valgfri])
    udfyld_antal(ramme, t["antal"])

    def placering_klar(d):
        return not forskelle(d.get("placering", []), forventet["placering"], "placering")

    data = vent_paa(ramme, placering_klar, 30)
    fejl = forskelle((data or {}).get("placering", []), forventet["placering"], "placering")

    # De viste tal (afrundede procenter) i placeringsrækkerne.
    vist_tal = ramme.eval_on_selector_all(".placering .placering-tal", "els => els.map(e => e.textContent.trim())")
    forventet_tal = [x if x is not None else "–" for x in forventet["vist"]["tal"]]
    if vist_tal[:3] != forventet_tal:
        fejl.append(f"viste tal {vist_tal[:3]}, forventede {forventet_tal}")
    medianer = ramme.eval_on_selector_all(".placering .placering-tekst span", "els => els.map(e => e.textContent)")
    for m, f in zip(medianer, forventet["vist"]["median"]):
        if f is not None and f not in m:
            fejl.append(f"medianen {f} står ikke i teksten {m!r}")

    if "forandring" in forventet:
        # Fanen "Forandring 2014–2024" bruger de samme valg; tallene ligger i testdata.
        def forandring_klar(d):
            f = d.get("forandring")
            return isinstance(f, list) and not forskelle(f, forventet["forandring"], "forandring")

        data = vent_paa(ramme, forandring_klar, 30)
        f = (data or {}).get("forandring")
        fejl += forskelle(f if isinstance(f, list) else [], forventet["forandring"], "forandring")
    return fejl


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("url", help="Adressen på appen")
    p.add_argument("--forventet", help="JSON fra tests/browser/forventet.R (ellers køres scriptet)")
    p.add_argument("--timeout", type=float, default=300, help="Sekunder, appen må bruge på at starte")
    p.add_argument("--skaermbillede", help="Gem et skærmbillede af sidste tilfælde her")
    a = p.parse_args()

    tilfaelde = json.loads((ROD / "tests" / "browser" / "tilfaelde.json").read_text(encoding="utf-8"))
    forventet = forventede_tal(a.forventet)
    alle_fejl = 0
    with sync_playwright() as pw:
        browser = pw.chromium.launch()
        side = browser.new_page(viewport={"width": 1280, "height": 1000})
        meddelelser = []
        side.on("console", lambda m: meddelelser.append(f"{m.type}: {m.text}") if m.type == "error" else None)
        for t, f in zip(tilfaelde, forventet):
            start = time.time()
            fejl = koer_tilfaelde(side, a.url, t, f, a.timeout)
            status = "OK" if not fejl else "FEJL"
            print(f"[{status}] {t['navn']} ({time.time() - start:.1f} s)")
            for x in fejl:
                print("   ", x)
            alle_fejl += len(fejl)
        if a.skaermbillede:
            side.screenshot(path=a.skaermbillede, full_page=True)
        if meddelelser:
            print("Fejl i browserens konsol:")
            for m in meddelelser[:20]:
                print("   ", m)
        browser.close()
    if alle_fejl:
        print(f"{alle_fejl} forskelle mellem appen og R.")
        sys.exit(1)
    print("Appen viser de samme tal som funktionerne i R.")


if __name__ == "__main__":
    main()
