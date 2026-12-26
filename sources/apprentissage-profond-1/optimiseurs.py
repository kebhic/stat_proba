"""Quatre facons de descendre, pour les reseaux de reseau.py (chapitre 4)."""
import numpy as np
from reseau import pente

def apprendre(R, X, Y, nom, eta, epoques, rng, paquet=30, decroit=False):
    """nom : simple, elan, rmsprop ou adam. Change les poids de R sur place."""
    P = [p for etage in R for p in etage]
    M = [np.zeros_like(p) for p in P]; V = [np.zeros_like(p) for p in P]
    tours = max(1, len(X) // paquet); t = 0
    for _ in range(epoques):
        for i in np.array_split(rng.permutation(len(X)), tours):
            t += 1; h = eta * (1 - (t - 1) / (epoques * tours)) if decroit else eta
            G = [g for etage in pente(R, X[i], Y[i]) for g in etage]
            for p, g, m, v in zip(P, G, M, V):
                if nom == "simple":
                    p -= h * g
                elif nom == "elan":
                    m *= 0.9; m += g; p -= h * m
                elif nom == "rmsprop":
                    v *= 0.9; v += 0.1 * g**2; p -= h * g / (np.sqrt(v) + 1e-8)
                elif nom == "adam":
                    m *= 0.9; m += 0.1 * g; v *= 0.999; v += 0.001 * g**2
                    p -= h * m / (1 - 0.9**t) / (np.sqrt(v / (1 - 0.999**t)) + 1e-8)
    return R
