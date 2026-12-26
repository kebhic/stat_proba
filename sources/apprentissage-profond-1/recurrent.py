"""Un reseau recurrent simple et un LSTM, avec NumPy et Adam (chapitre 7)."""
import numpy as np
sig = lambda s: 1 / (1 + np.exp(-s))

def aller(P, X, lstm):
    """X : (cas, dates, variables). Rend la prevision et le carnet de route."""
    W, w = P; n, T, d = X.shape; m = len(w) - 1; h = np.zeros((n, m)); c, carnet = h, []
    for t in range(T):
        Z = np.concatenate([X[:, t], h, np.ones((n, 1))], 1); S = Z @ W.T
        if lstm:                                      # oublier, ecrire, montrer, proposer
            f, i, o = [sig(S[:, k * m:(k + 1) * m]) for k in range(3)]
            g = np.tanh(S[:, 3 * m:]); avant = c; c = f * c + i * g; h = o * np.tanh(c)
            carnet.append((Z, f, i, o, g, avant, c))
        else: h = np.tanh(S); carnet.append((Z, h))
    return h @ w[:-1] + w[-1], h, carnet

def pente(P, X, Y, lstm, classe):
    """Le retour a travers le temps. Y : 0 ou 1 si classe, sinon un nombre."""
    W, w = P; m = len(w) - 1; d = X.shape[2]; s, h, carnet = aller(P, X, lstm)
    D = ((sig(s) if classe else s) - Y) / len(Y)
    gw = np.append(h.T @ D, D.sum()); dh = D[:, None] * w[:-1]; dc = 0; gW = 0 * W
    for pas in reversed(carnet):
        if lstm:
            Z, f, i, o, g, avant, c = pas; th = np.tanh(c)
            dc = dc + dh * o * (1 - th**2)            # l'erreur de la memoire
            dS = np.concatenate([dc * avant * f * (1 - f), dc * g * i * (1 - i),
                                 dh * th * o * (1 - o), dc * i * (1 - g**2)], 1)
            dc = dc * f                               # la route directe vers hier
        else: Z, h = pas; dS = dh * (1 - h**2)
        gW += dS.T @ Z; dh = (dS @ W)[:, d:d + m]
    return [gW, gw]

def apprendre(X, Y, m, rng, lstm=True, classe=False, epoques=20, pas=0.003, paquet=50,
              suivre=None):
    d = X.shape[2]; k = 4 * m if lstm else m
    W = rng.normal(size=(k, d + m + 1)) / np.sqrt(d + m); W[:, -1] = 0
    if lstm: W[:m, -1] = 1                         # au depart, on garde 73 % de la memoire
    P = [W, np.zeros(m + 1)]; M = [0 * p for p in P]; V = [0 * p for p in P]; t = 0
    for _ in range(epoques):
        for i in np.array_split(rng.permutation(len(X)), max(1, len(X) // paquet)):
            G = pente(P, X[i], Y[i], lstm, classe); t += 1
            taille = np.sqrt(sum((g**2).sum() for g in G)); frein = min(1, 1 / taille)
            for p, g, a, b in zip(P, G, M, V):        # une pente trop grande est coupee
                g = g * frein; a *= 0.9; a += 0.1 * g; b *= 0.999; b += 0.001 * g**2
                p -= pas * a / (1 - 0.9**t) / (np.sqrt(b / (1 - 0.999**t)) + 1e-8)
        if suivre: suivre(P)
    return P
