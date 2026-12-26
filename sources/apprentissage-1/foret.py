"""Un arbre et une foret, avec NumPy seulement (chapitre 6)."""
import numpy as np

def arbre(X, Y, m, mini, rng):
    """X : n x p, Y : n x K, m : variables par coupe, mini : taille des feuilles."""
    F = []                       # noeud : variable, seuil, gauche, droite, moyenne
    def pousse(i):
        y, N, k = Y[i], len(i), len(F)
        F.append([0, 0.0, 0, 0, y.mean(0)])
        if N < 2 * mini or (y == y[0]).all(): return k
        c = rng.choice(X.shape[1], m, replace=False)
        Z = X[np.ix_(i, c)]; ordre = Z.argsort(0); Z = np.take_along_axis(Z, ordre, 0)
        S = y[ordre].cumsum(0); g = np.arange(1, N)[:, None]
        gain = (S[:-1]**2).sum(2) / g + ((S[-1] - S[:-1])**2).sum(2) / (N - g)
        gain[Z[1:] == Z[:-1]] = -1           # pas de coupe entre deux valeurs egales
        gain[:mini - 1] = -1; gain[N - mini:] = -1
        a, b = np.unravel_index(gain.argmax(), gain.shape)
        if gain[a, b] < 0: return k
        seuil = (Z[a, b] + Z[a + 1, b]) / 2; q = X[i, c[b]] <= seuil
        F[k][:4] = [c[b], seuil, pousse(i[q]), pousse(i[~q])]
        return k
    pousse(np.arange(len(X))); return F

def lire(F, X):
    var, seuil, gauche, droite, valeur = (np.array(v) for v in zip(*F))
    k = np.zeros(len(X), int); lignes = np.arange(len(X))
    while (gauche[k] > 0).any():
        cote = np.where(X[lignes, var[k]] <= seuil[k], gauche[k], droite[k])
        k = np.where(gauche[k] > 0, cote, k)
    return valeur[k]

def foret(X, Y, T, m, B, rng, mini=1):
    """Moyenne de B arbres, chacun sur un tirage avec remise de X."""
    total = 0
    for _ in range(B):
        i = rng.integers(len(X), size=len(X))
        total = total + lire(arbre(X[i], Y[i], m, mini, rng), T)
    return total / B
