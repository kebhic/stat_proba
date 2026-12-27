# Plusieurs issues possibles (volume Donnees de duree)
# y : dernier moment ; issue : 0 si coupe, sinon 1, 2, 3...
# incidence : part de l'issue k, survie de l'ensemble, et marge
incidence <- function(y, issue, k) {
  t <- sort(unique(y[issue > 0])); n <- sapply(t, function(u) sum(y >= u))
  m <- sapply(t, function(u) sum(y == u & issue > 0))
  mk <- sapply(t, function(u) sum(y == u & issue == k))
  S <- cumprod(1 - m / n); avant <- c(1, S[-length(S)])   # S juste avant chaque date
  F <- cumsum(avant * mk / n)
  v <- sapply(seq_along(t), function(j) { i <- 1:j; e <- F[j] - F[i]
    sum(e^2 * m[i] / (n[i] * pmax(n[i] - m[i], 1)) + avant[i]^2 * mk[i] *
          (n[i] - mk[i]) / n[i]^3 - 2 * e * avant[i] * mk[i] / n[i]^2) })
  data.frame(t, n, mk, S, F, erreur = sqrt(v)) }
# valeur en escalier a la date u
en <- function(t, v, u, debut = 0) c(debut, v)[1 + sapply(u, function(x) sum(t <= x))]
# fine_gray : effet de X sur la part de l'issue k ; les autres sortis restent,
# avec un poids qui baisse comme la part des non coupes
fine_gray <- function(y, issue, k, X) {
  X <- as.matrix(X); b <- numeric(ncol(X)); dates <- sort(unique(y[issue == k]))
  c0 <- sort(unique(y[issue == 0]))                       # courbe des coupures
  G <- cumprod(1 - sapply(c0, function(u) sum(y == u & issue == 0) /
                            sum(y > u | (y == u & issue == 0))))
  Gav <- function(u) c(1, G)[1 + sapply(u, function(x) sum(c0 < x))]
  gy <- Gav(y); autre <- issue > 0 & issue != k
  for (tour in 1:25) { U <- 0 * b; I <- diag(0, length(b))
    for (u in dates) {
      p <- ((y >= u) + (autre & y < u) * Gav(u) / gy) * exp(c(X %*% b))
      p <- p / sum(p)
      e <- colSums(p * X); f <- y == u & issue == k; m <- sum(f)
      U <- U + colSums(X[f, , drop = FALSE]) - m * e
      I <- I + m * (crossprod(X, p * X) - tcrossprod(e)) }
    pas <- solve(I, U); b <- b + pas; if (max(abs(pas)) < 1e-9) break }
  e <- sqrt(diag(solve(I))); cbind(coef = b, erreur = e, rapport = exp(b),
        bas = exp(b - 1.96 * e), haut = exp(b + 1.96 * e)) }
