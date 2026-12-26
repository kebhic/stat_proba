# Filtre et lisseur de Kalman, avec R de base (volume Series temporelles II)
# etat :   a[t] = M a[t-1] + choc de variance Q
# mesure : y[t] = Z[t, ] a[t] + bruit de variance h   (Z : une ligne, ou une par date)
kalman <- function(y, M, Z, Q, h, a = rep(0, nrow(Q)),
                   P = diag(1e7, nrow(Q)), saute = 0) {
  n <- length(y); k <- nrow(Q); if (!is.matrix(Z)) Z <- matrix(Z, n, k, byrow = TRUE)
  A <- B <- matrix(0, n, k); PA <- PB <- array(0, c(k, k, n)); v <- f <- rep(NA, n)
  for (t in 1:n) { z <- Z[t, ]
    if (t > 1) { a <- M %*% a; P <- M %*% P %*% t(M) + Q }          # 1. prevoir
    B[t, ] <- a; PB[, , t] <- P; f[t] <- sum(z * (P %*% z)) + h
    if (!is.na(y[t])) {                                             # 2. corriger
      v[t] <- y[t] - sum(z * a); g <- P %*% z / f[t]                # surprise, gain
      a <- a + g * v[t]; P <- P - g %*% t(z) %*% P }
    A[t, ] <- a; PA[, , t] <- P }
  l <- -(log(2 * pi * f) + v^2 / f) / 2                             # vraisemblance
  list(etat = A, var = PA, prevu = B, varprevu = PB, M = M, surprise = v, f = f,
       logvrais = sum(l[seq_len(n) > saute], na.rm = TRUE)) }

lisser <- function(k) { S <- k$etat; V <- k$var             # 3. revenir en arriere
  for (t in (nrow(S) - 1):1) {
    C <- matrix(k$var[, , t], ncol(S)) %*% t(k$M) %*% solve(k$varprevu[, , t + 1])
    S[t, ] <- S[t, ] + C %*% (S[t + 1, ] - k$prevu[t + 1, ])
    V[, , t] <- V[, , t] + C %*% (V[, , t + 1] - k$varprevu[, , t + 1]) %*% t(C) }
  list(etat = S, var = V) }
