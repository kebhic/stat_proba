"""Un reseau de neurones et sa pente, avec NumPy seulement (chapitre 3)."""
import numpy as np

def creer(tailles, rng):
    """tailles = [entrees, caches, ..., sorties]. Poids de variance 2 / entrees."""
    return [[rng.normal(size=(n, m)) * np.sqrt(2 / m), np.zeros(n)]
            for m, n in zip(tailles[:-1], tailles[1:])]

def aller(R, X):
    """Rend les sorties de chaque etage. X : une ligne par cas."""
    H = [X]
    for W, b in R[:-1]: H.append(np.maximum(0, H[-1] @ W.T + b))
    W, b = R[-1]; S = H[-1] @ W.T + b; E = np.exp(S - S.max(1, keepdims=True))
    return H + [E / E.sum(1, keepdims=True)]

def perte(R, X, Y):
    return -np.log((aller(R, X)[-1] * Y).sum(1)).mean()

def pente(R, X, Y):
    """La retropropagation : la meme forme que R, avec les derivees."""
    H = aller(R, X); D = (H[-1] - Y) / len(X); G = []
    for k in range(len(R) - 1, -1, -1):
        G.append([D.T @ H[k], D.sum(0)])
        if k: D = (D @ R[k][0]) * (H[k] > 0)
    return G[::-1]
