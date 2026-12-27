# Un tableau vu comme un nuage de points (volume Analyse des donnees)
# X : individus en lignes, variables en colonnes ; p : poids, de somme 1
nuage <- function(X, p = rep(1 / nrow(X), nrow(X))) {
  X <- as.matrix(X); g <- colSums(p * X); Y <- sweep(X, 2, g)   # centrer
  V <- crossprod(Y, p * Y); s <- sqrt(diag(V))
  list(g = g, Y = Y, V = V, s = s, R = V / tcrossprod(s), p = p) }
# les trois metriques du chapitre 1
metrique <- function(n, type) switch(type, brute = diag(length(n$s)),
  reduite = diag(1 / n$s^2), mahalanobis = solve(n$V))
# carres des distances entre tous les individus, pour la metrique M
distances2 <- function(Y, M) { W <- Y %*% M %*% t(Y); k <- diag(W)
  D <- pmax(outer(k, k, "+") - 2 * W, 0)
  dimnames(D) <- list(rownames(Y), rownames(Y)); D }
inertie <- function(n, M) sum(diag(n$V %*% M))
