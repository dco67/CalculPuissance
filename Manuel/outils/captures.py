"""
captures.py — parcourt l'application « Comprendre la puissance statistique »
avec Playwright, vérifie qu'aucune erreur n'apparaît et produit les captures
d'écran du manuel.

Usage : python3 captures.py URL DOSSIER_IMAGES
MathJax est servi depuis une copie locale (MATHJAX_DIR) si le CDN est
inaccessible ; les polices distantes sont bloquées.
"""
import os, re, sys
from playwright.sync_api import sync_playwright

URL = sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:7779"
OUT = sys.argv[2] if len(sys.argv) > 2 else "captures"
MATHJAX_DIR = os.environ.get("MATHJAX_DIR", "/tmp/claude-0/src/mj/package")
os.makedirs(OUT, exist_ok=True)
erreurs = []


def attendre(page, extra=0.8):
    page.wait_for_timeout(300)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=60000)
    page.wait_for_timeout(int(extra * 1000))


def onglet(page, nom):
    page.locator("a.nav-link:visible", has_text=nom).first.click()
    attendre(page)


def nombre(page, ident, valeur):
    page.evaluate(f"$('#{ident}').val({valeur}).trigger('change')")
    attendre(page, 0.6)


def choisir(page, ident, valeur):
    page.evaluate(f"$('#{ident}')[0].selectize.setValue('{valeur}')")
    attendre(page, 0.8)


def cocher(page, ident, etat=True):
    page.evaluate(f"$('#{ident}').prop('checked', {str(etat).lower()}).trigger('change')")
    attendre(page, 0.6)


def radio(page, nom, valeur):
    page.evaluate(f"$('input[name={nom}][value={valeur}]').prop('checked', true).trigger('change')")
    attendre(page, 0.7)


def curseur(page, ident, valeur):
    page.evaluate(f"var e = $('#{ident}'); e.data('ionRangeSlider').update({{from: {valeur}}}); e.trigger('change')")
    attendre(page, 0.7)


def cliquer(page, ident, extra=1.0):
    page.locator(f"#{ident}").click()
    attendre(page, extra)


def reinitialiser(page):
    page.goto(URL); attendre(page, 2.5)
    onglet(page, "Explorer et planifier"); attendre(page, 1.5)


def verifier(page, contexte):
    errs = [e for e in page.locator(".shiny-output-error:visible").all_inner_texts() if e.strip()]
    if errs:
        erreurs.append(f"{contexte} : {errs}")


def capture_zone(page, nom, selecteurs, marge=10, bas=0):
    page.locator(selecteurs[0]).first.scroll_into_view_if_needed()
    page.evaluate("window.scrollBy(0, -160)")
    page.wait_for_timeout(300)
    r = page.evaluate("""(sels) => { let x1=1e9,y1=1e9,x2=-1e9,y2=-1e9;
        for (const s of sels) { const e = document.querySelector(s); if (!e) continue;
          const b0 = e.getBoundingClientRect();
          const nodes = (b0.width === 0 || getComputedStyle(e).display === 'contents') ? e.querySelectorAll(':scope > *') : [e];
          for (const n of nodes) { const b = n.getBoundingClientRect(); if (b.width === 0) continue;
            x1=Math.min(x1,b.left); y1=Math.min(y1,b.top); x2=Math.max(x2,b.right); y2=Math.max(y2,b.bottom); } }
        return {x: x1 + window.scrollX, y: y1 + window.scrollY, w: x2 - x1, h: y2 - y1}; }""", selecteurs)
    if r["w"] <= 0:
        erreurs.append(f"capture {nom} : aucun élément visible"); return
    chemin = os.path.join(OUT, nom + ".png")
    page.screenshot(path=chemin, full_page=True,
                    clip={"x": max(0, r["x"] - marge), "y": max(0, r["y"] - marge),
                          "width": r["w"] + 2 * marge, "height": r["h"] + 2 * marge + bas})
    print("capture", chemin)


def capture_page(page, nom):
    chemin = os.path.join(OUT, nom + ".png"); page.screenshot(path=chemin); print("capture", chemin)


with sync_playwright() as p:
    nav = p.chromium.launch()
    page = nav.new_page(viewport={"width": 1440, "height": 1000}, device_scale_factor=1.5)
    page.on("pageerror", lambda e: erreurs.append("pageerror : " + str(e)))
    page.route(re.compile(r"https://fonts\.(googleapis|gstatic)\.com/.*"), lambda r: r.abort())

    def servir_mathjax(route):
        rel = re.sub(r"^https://[^/]+/(mathjax/)?(latest|[0-9.]+)/", "", route.request.url).split("?")[0]
        chemin = os.path.join(MATHJAX_DIR, rel)
        route.fulfill(path=chemin) if os.path.exists(chemin) else route.abort()
    page.route(re.compile(r"https://(mathjax\.rstudio\.com|cdn\.jsdelivr\.net/npm/mathjax@[^/]+|cdnjs\.cloudflare\.com/ajax/libs/mathjax/[^/]+)/.*"), servir_mathjax)

    page.goto(URL); attendre(page, 3)
    verifier(page, "Introduction")
    capture_page(page, "app-introduction")

    # ── Explorer : scénario par défaut (t bilatéral, d = 0,5, n = 25) ──
    onglet(page, "Explorer et planifier"); attendre(page, 2)
    verifier(page, "Explorer défaut")
    capture_page(page, "app-explorer")
    capture_zone(page, "app-barre", [".bslib-sidebar-layout > aside.sidebar"])
    capture_zone(page, "app-resume-calcul", ["#resume", "#calcul"])
    capture_zone(page, "app-courbe-n", ["#courbe"])
    capture_zone(page, "app-densites-t", ["#densites", "#interpretation_densites"])
    # Courbe selon la différence, bilatéral puis à droite
    choisir(page, "axe", "delta"); attendre(page, 1.2)
    capture_zone(page, "app-courbe-delta-bil", ["#courbe"])
    choisir(page, "alternative", "droite"); attendre(page, 1.2)
    capture_zone(page, "app-courbe-delta-droite", ["#courbe"])
    # Effet opposé
    nombre(page, "mu1", -0.5); attendre(page, 1.2)
    verifier(page, "Effet opposé")
    capture_zone(page, "app-oppose", ["#resume", "#densites"])
    nombre(page, "mu1", 0.5); choisir(page, "alternative", "bilateral"); choisir(page, "axe", "n")
    # Test z et échelle de la moyenne
    cocher(page, "sigma_connu", True); attendre(page, 1)
    radio(page, "echelle", "moyenne"); attendre(page, 1.2)
    verifier(page, "Échelle moyenne z")
    capture_zone(page, "app-densites-moyenne", ["#densites", "#interpretation_densites"])
    cocher(page, "sigma_connu", False); attendre(page, 1)
    verifier(page, "Échelle moyenne t (message)")
    radio(page, "echelle", "stat")
    # Scénario « Étude pilote »
    choisir(page, "scenario", "pilote"); attendre(page, 1.5)
    verifier(page, "Pilote")
    capture_zone(page, "app-pilote-calcul", ["#resume", "#calcul"])

    # ── Planifier ──────────────────────────────────────────────────────
    reinitialiser(page)
    onglet(page, "Planifier un échantillon"); attendre(page, 2)
    verifier(page, "Planifier défaut")
    page.locator("details:has(#plan) summary, #plan details summary").first.click() if page.locator("#plan details summary").count() else None
    attendre(page, 0.8)
    capture_zone(page, "app-plan", ["#plan"])
    capture_zone(page, "app-plan-courbe", ["#plan_courbe"])
    capture_zone(page, "app-plan-tableaux", ["#comparaison", "#sensibilite"])
    nombre(page, "pertes", 10); attendre(page, 1)
    capture_zone(page, "app-plan-pertes", ["#plan .alert-success"])
    curseur(page, "cible", 0.9); attendre(page, 1)
    verifier(page, "Cible 90 %")
    # Cible impossible : effet nul
    nombre(page, "mu1", 0); attendre(page, 1)
    if "ne peut pas être atteinte" not in page.locator("#plan").inner_text():
        erreurs.append("Planifier : message cible inatteignable absent")

    # ── Simuler ────────────────────────────────────────────────────────
    reinitialiser(page)
    page.set_viewport_size({"width": 1440, "height": 2400})
    onglet(page, "Simuler des études"); attendre(page, 1)
    if "Lancer la simulation" not in page.locator("#simulation_resume").inner_text():
        erreurs.append("Simuler : message initial absent")
    cliquer(page, "lancer_simulation", 2.5)
    verifier(page, "Simulation défaut")
    capture_zone(page, "app-simulation", ["#simulation_resume", "#simulation_graphique"])
    capture_zone(page, "app-simulation-exemples", ["#simulation_exemples"])
    nombre(page, "mu1", 0)
    if "ont changé" not in page.locator("#simulation_resume").inner_text():
        erreurs.append("Simuler : avertissement de péremption absent")
    cliquer(page, "lancer_simulation", 2.5)
    verifier(page, "Simulation H0")
    capture_zone(page, "app-simulation-h0", ["#simulation_resume", "#simulation_graphique"])

    page.set_viewport_size({"width": 1440, "height": 1000})
    # ── Cas limites ────────────────────────────────────────────────────
    reinitialiser(page)
    for v, txt in [(1, "entier entre 2"), (2.5, "entier entre 2")]:
        nombre(page, "n", v)
        if txt not in page.locator("body").inner_text():
            erreurs.append(f"n = {v} : message absent")
    nombre(page, "n", 25); nombre(page, "sigma", 0)
    if "strictement positif" not in page.locator("body").inner_text():
        erreurs.append("σ = 0 : message absent")
    nombre(page, "sigma", 1); nombre(page, "n", 20000); attendre(page, 2)
    verifier(page, "n = 20 000")
    for ax in ["delta", "alpha", "sigma"]:
        choisir(page, "axe", ax); verifier(page, "axe " + ax)
    nav.close()

print("\n=== ERREURS ===" if erreurs else "\n=== Aucune erreur ===")
for e in erreurs:
    print(" -", e)
