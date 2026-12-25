"""Exécute chaque bloc R et Python du manuel et compare sa sortie aux lignes « #> ». Il faut R, et Python avec NumPy et SciPy.
Usage, depuis ce dossier : python verifier.py"""
import os, re, subprocess, sys
from pathlib import Path
propre = lambda t: [" ".join(l.split()) for l in t.splitlines() if l.strip()]
bons = faux = 0
for page in sorted(Path(__file__).resolve().parent.glob("*.qmd")):
    for langue, bloc in re.findall(r"^```(r|python)\n(.*?)^```", page.read_text(encoding="utf-8"), re.M | re.S):
        attendu = "\n".join(l[2:] for l in bloc.splitlines() if l.startswith("#>"))
        code = "\n".join(l for l in bloc.splitlines() if not l.startswith("#>"))
        commande = ["Rscript", "-e", code] if langue == "r" else [sys.executable, "-c", code]
        r = subprocess.run(commande, capture_output=True, text=True, encoding="utf-8", cwd=page.parent,
                           env={**os.environ, "MPLBACKEND": "Agg"})
        if r.returncode == 0 and propre(r.stdout) == propre(attendu): bons += 1
        else:
            faux += 1
            print(f"--- {langue} : {code.splitlines()[0]}\n  attendu : {propre(attendu)}\n  obtenu  : {propre(r.stdout)} {r.stderr[-300:]}")
(Path(__file__).resolve().parent / "Rplots.pdf").unlink(missing_ok=True)
print(bons, "bloc(s) exact(s),", faux, "à corriger")
sys.exit(bool(faux))
