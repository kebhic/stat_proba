# Comparer des courbes de repartition (volume Theorie asymptotique)
# hors_bande : chance que le plus grand ecart d'un pont brownien depasse x
hors_bande <- function(x) if (x < .2) 1 else {
  k <- 1:100; min(1, 2 * sum((-1)^(k - 1) * exp(-2 * k^2 * x^2))) }
# bande : marge a 95 % pour toute la courbe
bande <- function(x, c = 1.358) { v <- sort(unique(x)); F <- ecdf(x)(v)
  data.frame(v, bas = pmax(F - c / sqrt(length(x)), 0), F,
             haut = pmin(F + c / sqrt(length(x)), 1)) }
# deux_courbes : le plus grand ecart, ou il se trouve, et sa p-valeur par melange
deux_courbes <- function(x, y, B = 2000) {
  v <- sort(unique(c(x, y))); z <- c(x, y); n <- length(x); m <- length(y)
  D <- function(a, b) max(abs(ecdf(a)(v) - ecdf(b)(v)))
  e <- ecdf(x)(v) - ecdf(y)(v); k <- which.max(abs(e)); d <- abs(e[k])
  h <- replicate(B, { i <- sample(n + m, n); D(z[i], z[-i]) })
  c(ecart = d, en = v[k], p_limite = hors_bande(d * sqrt(n * m / (n + m))),
    p_melange = (1 + sum(h >= d - 1e-12)) / (B + 1)) }
