"""Un petit reseau convolutif, avec NumPy et Adam (chapitre 6)."""
import numpy as np

def morceaux(H, k):
    """Les fenetres k x k : (images, lignes, colonnes, k * k * canaux)."""
    r = k // 2; H = np.pad(H, ((0, 0), (r, r), (r, r), (0, 0)))
    F = np.lib.stride_tricks.sliding_window_view(H, (k, k), axis=(1, 2))
    return F.transpose(0, 1, 2, 4, 5, 3).reshape(*F.shape[:3], -1)

def recoller(D, k, c):
    """Le chemin du retour : chaque point additionne ses fenetres."""
    n, a, b = D.shape[:3]; r = k // 2; D = D.reshape(n, a, b, k, k, c)
    H = np.zeros((n, a + 2 * r, b + 2 * r, c))
    for i in range(k):
        for j in range(k): H[:, i:i + a, j:j + b] += D[:, :, :, i, j]
    return H[:, r:r + a, r:r + b]

def apprendre(X, Y, canaux, rng, k=3, epoques=30, pas=0.003, paquet=30, partout=False):
    """X : (images, cote, cote). A chaque etage : filtres k x k, ReLU, maximum 2 x 2.
    partout : a la fin, on garde le maximum de chaque filtre sur toute l'image."""
    c = [1, *canaux]; cote = X.shape[1] // 2**len(canaux)
    bout = c[-1] * (1 if partout else cote**2)
    W = [rng.normal(size=(v, k * k * u)) * np.sqrt(2 / (k * k * u))
         for u, v in zip(c, c[1:])] + [rng.normal(size=(Y.shape[1], bout)) / bout**0.5]
    P = W + [np.zeros(len(w)) for w in W]; L = len(canaux); t = 0
    M = [0 * q for q in P]; V = [0 * q for q in P]

    def aller(H):
        H = H[..., None]; carnet = []
        for l in range(L):
            F = morceaux(H, k); S = np.maximum(0, F @ P[l].T + P[L + 1 + l])
            n, a, b, v = S.shape; B = S.reshape(n, a // 2, 2, b // 2, 2, v)
            H = B.max((2, 4)); G = B == H[:, :, None, :, None]        # qui a gagne ?
            carnet.append((F, (G * (B > 0)).reshape(n, a, b, v)))
        A = H.max((1, 2)) if partout else H.reshape(len(H), -1)
        S = A @ P[L].T + P[-1]; E = np.exp(S - S.max(1, keepdims=True))
        return E / E.sum(1, keepdims=True), A, H, carnet
    for _ in range(epoques):
        for i in np.array_split(rng.permutation(len(X)), max(1, len(X) // paquet)):
            t += 1; Q, A, H, carnet = aller(X[i]); D = (Q - Y[i]) / len(i)
            G = [0] * len(P); G[L] = D.T @ A; G[-1] = D.sum(0); D = D @ P[L]
            if partout: D = D[:, None, None] * (H == A[:, None, None])
            else: D = D.reshape(H.shape)
            for l in range(L - 1, -1, -1):
                F, gagne = carnet[l]; D = D.repeat(2, 1).repeat(2, 2) * gagne
                G[l] = np.tensordot(D, F, ((0, 1, 2), (0, 1, 2)))   # la meme pente partout
                G[L + 1 + l] = D.sum((0, 1, 2)); D = recoller(D @ P[l], k, c[l])
            for q, g, m, v in zip(P, G, M, V):
                m *= 0.9; m += 0.1 * g; v *= 0.999; v += 0.001 * g**2
                q -= pas * m / (1 - 0.9**t) / (np.sqrt(v / (1 - 0.999**t)) + 1e-8)
    return (lambda Z: aller(Z)[0]), P
