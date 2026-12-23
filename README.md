# Statistique et probabilités

Bibliothèque de manuels de statistique et de probabilités, de la L1 à la recherche, tournée vers l'économétrie, l'apprentissage automatique et l'IA.

- Site : <https://kebhic.github.io/stat_proba/>
- Construire : `quarto render` écrit le site dans `docs/`.

## Où modifier quoi

| Fichier | Contenu |
|:--|:--|
| `donnees/catalogue.yml` | Les volumes : titre, niveau, état, chapitres, prérequis, usages, références |
| `donnees/parcours.yml` | Les itinéraires de la carte |
| `donnees/references.yml` | Les références contrôlées |
| `figures/index.qmd`, `js/figures.js` | Les figures à manipuler |
| `lois/index.qmd`, `js/lois.js` | Les lois et leurs calculs |
| `theme/` | Les couleurs et la mise en page |

Une ligne modifiée dans `donnees/` met à jour toutes les pages au rendu suivant.

## Publier un volume

1. Déposer le PDF dans `telechargements/`.
2. Dans `donnees/catalogue.yml`, passer `etat` à `preparation` ou `disponible`, et ajouter `pdf: Nom.pdf`, `pages: 320`, `chapitres_parus: 3`.
3. Lancer `quarto render`.

Pour un nouveau volume, l'ajouter au catalogue, puis lancer `python outils/fiches.py`, qui crée sa page.

## Sources des manuels

Chaque manuel a son dossier dans `sources/`. Pour Statistique descriptive I : `cd sources/descriptive-1`, puis `quarto render --to pdf`. Le PDF est écrit dans `_livre/` ; on le copie dans `telechargements/`. `python verifier.py` relance ses calculs.

## Vérifier

`python outils/verifier_codes.py` exécute tous les blocs R et Python des pages et compare leurs sorties à celles affichées.
