"""Compare les pages annoncées par le site au début réel des chapitres dans chaque PDF. Il faut pdftotext (Poppler) et PyYAML.
Usage, depuis la racine du dépôt : python outils/verifier_pages.py"""
import re, subprocess, sys, yaml
from pathlib import Path
racine = Path(__file__).resolve().parent.parent
def volumes(x):
    if isinstance(x, dict):
        if "pages_chapitres" in x: yield x
        for v in x.values(): yield from volumes(v)
    elif isinstance(x, list):
        for v in x: yield from volumes(v)
fautes = 0
accueil = (racine / "index.qmd").read_text(encoding="utf-8")
for v in volumes(yaml.safe_load((racine / "donnees/catalogue.yml").read_text(encoding="utf-8"))):
    texte = subprocess.run(["pdftotext", str(racine / "telechargements" / v["pdf"]), "-"], capture_output=True).stdout.decode("utf-8")
    pages = texte.split("\f")[:-1]
    debuts = [i + 1 for i, p in enumerate(pages) if p.startswith("Chapitre ")]
    liens = [int(n) for n in re.findall(re.escape(v["pdf"]) + r"#page=(\d+)", accueil)]
    juste = debuts == v["pages_chapitres"] and len(pages) == v["pages"] and len(debuts) == v["chapitres_parus"] and set(liens) <= set(debuts)
    fautes += not juste
    print(v["id"], "juste" if juste else f"À CORRIGER : {len(pages)} pages, chapitres {debuts}, accueil {liens}")
sys.exit(bool(fautes))
