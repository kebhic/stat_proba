"""Crée la page de chaque volume du catalogue qui n'en a pas encore. Aucun module à installer.

Usage, depuis la racine du dépôt : python outils/fiches.py
Une page existante n'est jamais modifiée.
"""
import re
from pathlib import Path

racine = Path(__file__).resolve().parent.parent
texte = (racine / "donnees" / "catalogue.yml").read_text(encoding="utf-8")
motif = re.compile(r'^      - id: (\S+)\n        titre: "(.*)"\n(?:        .*\n)*?        sujet: "(.*)"', re.M)
nouvelles = 0
for ident, titre, sujet in motif.findall(texte):
    page = racine / "manuels" / f"{ident}.qmd"
    if page.exists():
        continue
    page.write_text(f'---\ntitle: "{titre}"\ndescription: "{sujet}"\ntoc: false\npage-layout: full\n---\n\n'
                    f'::: {{.auto-volume volume="{ident}"}}\n:::\n', encoding="utf-8")
    nouvelles += 1
print(nouvelles, "page(s) créée(s)")
