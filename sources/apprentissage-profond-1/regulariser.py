"""Freinage, extinction et normalisation dans un reseau ReLU, avec Adam (chapitre 5)."""
import numpy as np

def apprendre(X, Y, tailles, rng, alpha=0, p=0, norme=False, epoques=60, pas=0.003,
              paquet=30, suivre=None):
    """alpha : freinage. p : part eteinte. suivre(f) : appele a chaque epoque."""
    L = len(tailles) - 1
    W = [rng.normal(size=(b, a)) * np.sqrt(2 / a) for a, b in zip(tailles, tailles[1:])]
    B = [np.zeros(b) for b in tailles[1:]]; C = [np.ones(b) for b in tailles[1:-1]]
    moy = [0 * c for c in C]; ect = [1 * c for c in C]     # pour prevoir plus tard
    P = W + B + C; M = [0 * q for q in P]; V = [0 * q for q in P]; t = 0

    def aller(H, apprend):
        carnet = []
        for l in range(L):
            S = H @ W[l].T; Z, e = S, 1.0
            if l < L - 1 and norme:                     # centrer, reduire, puis regler
                m, e = (S.mean(0), S.std(0) + 1e-5) if apprend else (moy[l], ect[l])
                if apprend: moy[l] += 0.1 * (m - moy[l]); ect[l] += 0.1 * (e - ect[l])
                Z = (S - m) / e; S = Z * C[l]
            S = S + B[l]; carnet.append((H, Z, e, S > 0)); K = 1.0
            if l < L - 1:
                H = np.maximum(0, S)
                if apprend and p: K = (rng.random(H.shape) >= p) / (1 - p); H = H * K
            carnet[-1] += (K,)
        E = np.exp(S - S.max(1, keepdims=True))
        return E / E.sum(1, keepdims=True), carnet

    for epoque in range(epoques):
        for i in np.array_split(rng.permutation(len(X)), max(1, len(X) // paquet)):
            t += 1; Q, carnet = aller(X[i], True)
            D = (Q - Y[i]) / len(i); G = [0] * len(P)
            for l in range(L - 1, -1, -1):
                H, Z, e, vif, K = carnet[l]
                if l < L - 1:
                    D = D * K * vif
                G[L + l] = D.sum(0)
                if l < L - 1 and norme:                   # la proposition sur la norme
                    G[2 * L + l] = (D * Z).sum(0); D = D * C[l]
                    D = (D - D.mean(0) - Z * (D * Z).mean(0)) / e
                elif l < L - 1: G[2 * L + l] = 0 * C[l]
                G[l] = D.T @ H; D = D @ W[l]
            for q, g, m, v in zip(P, G, M, V):
                m *= 0.9; m += 0.1 * g; v *= 0.999; v += 0.001 * g**2
                q -= pas * m / (1 - 0.9**t) / (np.sqrt(v / (1 - 0.999**t)) + 1e-8)
            for w in W: w *= 1 - pas * alpha
        if suivre: suivre(lambda A: aller(A, False)[0])
    return lambda A: aller(A, False)[0]
