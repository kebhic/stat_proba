"""Le boosting de petits arbres, avec NumPy seulement (chapitre 7)."""
import numpy as np

def petit_arbre(X, g, h, prof, mini, lam):
    """Arbre de profondeur prof. Reponse d'une feuille : somme(g) / (somme(h) + lam)."""
    G, H, N = g.sum(), h.sum(), len(g); feuille = (G / (H + lam),)
    if prof == 0 or N < 2 * mini: return feuille
    ordre = X.argsort(0, kind="stable"); Z = np.take_along_axis(X, ordre, 0)
    a, b = g[ordre].cumsum(0)[:-1], h[ordre].cumsum(0)[:-1]
    gain = a**2 / (b + lam) + (G - a)**2 / (H - b + lam)
    gain[Z[1:] == Z[:-1]] = -1; gain[:mini - 1] = -1; gain[N - mini:] = -1
    i, j = np.unravel_index(gain.argmax(), gain.shape)
    if gain[i, j] < 0: return feuille
    s = (Z[i, j] + Z[i + 1, j]) / 2; q = X[:, j] <= s
    return (j, s, petit_arbre(X[q], g[q], h[q], prof - 1, mini, lam),
            petit_arbre(X[~q], g[~q], h[~q], prof - 1, mini, lam))

def valeur(A, X):
    if len(A) == 1: return np.full(len(X), A[0])
    j, s, gauche, droite = A; q = X[:, j] <= s; v = np.empty(len(X))
    v[q] = valeur(gauche, X[q]); v[~q] = valeur(droite, X[~q])
    return v

def carre(y, F): return y - F, np.ones(len(y))         # pente, courbure de la perte
def logistique(y, F): p = 1 / (1 + np.exp(-F)); return y - p, p * (1 - p)
def quantile(t): return lambda y, F: (t - (y < F), np.ones(len(y)))

def booster(X, y, T, perte, depart, M, pas, prof, mini=5, lam=0):
    """Rend les predictions sur T apres 0, 1, ..., M arbres."""
    F, P = np.full(len(y), depart), np.full(len(T), depart); suite = [P.copy()]
    for _ in range(M):
        g, h = perte(y, F); A = petit_arbre(X, g, h, prof, mini, lam)
        F += pas * valeur(A, X); P += pas * valeur(A, T); suite.append(P.copy())
    return np.array(suite)
