# Survie sans forme supposee (volume Donnees de duree)
# y : dernier moment observe ; d : 1 fini, 0 coupe ; a : entree (0 si suivi du debut)
km <- function(y, d, a = rep(0, length(y))) {
  t <- sort(unique(y[d == 1])); m <- sapply(t, function(u) sum(y == u & d == 1))
  n <- sapply(t, function(u) sum(y >= u & a < u))          # a risque juste avant u
  S <- cumprod(1 - m / n); v <- cumsum(m / (n * (n - m)))  # formule de Greenwood
  e <- sqrt(v) / log(S)                                    # marge sur ln(-ln S)
  data.frame(t, n, m, S, H = cumsum(m / n),
             bas = S^exp(-1.96 * e), haut = S^exp(1.96 * e)) }
# lire : hauteur de la courbe a une date ; aire : duree moyenne limitee a une date
lire <- function(k, u) sapply(u, function(x) c(1, k$S)[1 + sum(k$t <= x)])
aire <- function(k, fin) { b <- c(0, k$t[k$t < fin], fin)
  sum(diff(b) * c(1, k$S)[1:(length(b) - 1)]) }
# quantile_km : premiere date ou la courbe, et sa marge, passent sous p
quantile_km <- function(k, p = .5) sapply(k[c("S", "bas", "haut")], function(s)
  if (any(s <= p, na.rm = TRUE)) k$t[which(s <= p)[1]] else Inf)
# logrank : groupes 0 et 1 ; poids(n) vaut 1 par defaut, n pour le test de Gehan
logrank <- function(y, d, g, poids = function(n) 1) {
  t <- sort(unique(y[d == 1])); z <- sapply(t, function(u) {
    n <- mean(y >= u) * length(y); p <- mean(g[y >= u] == 1)
    m <- sum(y == u & d == 1)
    v <- if (n > 1) m * p * (1 - p) * (n - m) / (n - 1) else 0
    c(observe = sum(y == u & d == 1 & g == 1), attendu = m * p,
      v = v, w = poids(n)) })
  X <- sum(z[4, ] * (z[1, ] - z[2, ]))^2 / sum(z[4, ]^2 * z[3, ])
  c(rowSums(z[1:3, ]), khi2 = X, p = pchisq(X, 1, lower.tail = FALSE)) }
