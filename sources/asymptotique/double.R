# Deux restes, deux chances et un croisement (volume Theorie asymptotique)
# outil(X, c) apprend c et rend une fonction qui predit
lineaire <- function(X, c) { b <- lm.fit(cbind(1, X), c)$coefficients
  function(Z) drop(cbind(1, Z) %*% b) }
# souple : droites, produits deux a deux, et un coude a chaque quartile
souple <- function(X, c) {
  q <- apply(X, 2, quantile, c(.25, .5, .75))
  u <- which(q[1, ] > apply(X, 2, min))
  base <- function(Z) { B <- model.matrix(~ .^2 - 1, as.data.frame(unname(Z)))
    for (j in u) B <- cbind(B, sapply(q[, j], function(a) pmax(Z[, j] - a, 0))); B }
  B <- base(X); m <- colMeans(B); e <- apply(B, 2, sd); e[e == 0] <- 1; mc <- mean(c)
  S <- scale(B, m, e); w <- solve(crossprod(S) + diag(ncol(S)), crossprod(S, c - mc))
  function(Z) drop(scale(base(Z), m, e) %*% w) + mc }
# croiser : chaque ligne est predite par un modele qui ne l'a pas vue
croiser <- function(outil, X, c, garde = rep(TRUE, length(c)), K = 5) {
  bloc <- rep_len(1:K, length(c)); p <- numeric(length(c))
  for (k in 1:K) p[bloc == k] <-
    outil(X[bloc != k & garde, ], c[bloc != k & garde])(X[bloc == k, ])
  p }
reponse <- function(psi)
  c(effet = mean(psi), erreur_type = sd(psi) / sqrt(length(psi)))
# deux_restes : y = theta d + courbe inconnue + bruit
deux_restes <- function(y, d, X, outil) {
  ry <- y - croiser(outil, X, y); rd <- d - croiser(outil, X, d)
  t <- sum(rd * ry) / sum(rd^2); reponse(t + rd * (ry - t * rd) / mean(rd^2)) }
# effet_moyen : d vaut 0 ou 1, l'effet peut changer d'une personne a l'autre
effet_moyen <- function(y, d, X, outil, bord = .01) {
  p <- pmin(pmax(croiser(outil, X, d), bord), 1 - bord)
  m1 <- croiser(outil, X, y, d == 1); m0 <- croiser(outil, X, y, d == 0)
  reponse(m1 - m0 + d * (y - m1) / p - (1 - d) * (y - m0) / (1 - p)) }
