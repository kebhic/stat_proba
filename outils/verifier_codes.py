"""Exécute chaque bloc R et Python des pages et compare sa sortie aux lignes « #> ».

Usage, depuis la racine du dépôt : python outils/verifier_codes.py
Il faut R, et Python avec NumPy et SciPy.
"""
import re, subprocess, sys
from pathlib import Path

racine = Path(__file__).resolve().parent.parent
propre = lambda t: [" ".join(l.split()) for l in t.splitlines() if l.strip()]
bons = faux = 0
for page in sorted(racine.rglob("*.qmd")):
    parties = page.relative_to(racine).parts
    dossier = racine / "sources" / parties[1] if parties[0] == "sources" else racine      # donnees propres a chaque manuel
    for langue, bloc in re.findall(r"^```(r|python)\n(.*?)^```", page.read_text(encoding="utf-8"), re.M | re.S):
        attendu = "\n".join(l[2:] for l in bloc.splitlines() if l.startswith("#>"))
        code = "\n".join(l for l in bloc.splitlines() if not l.startswith("#>"))
        if not attendu:
            continue
        commande = ["Rscript", "-e", code] if langue == "r" else [sys.executable, "-c", code]
        r = subprocess.run(commande, capture_output=True, text=True, encoding="utf-8", cwd=dossier)
        if propre(r.stdout) == propre(attendu):
            bons += 1
        else:
            faux += 1
            print(f"{page.relative_to(racine)} ({langue})\n  attendu : {propre(attendu)}\n  obtenu  : {propre(r.stdout)} {r.stderr[-300:]}")
print(bons, "bloc(s) exact(s),", faux, "à corriger")
sys.exit(bool(faux))
