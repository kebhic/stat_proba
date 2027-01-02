# Corriger les poids avec ce que l'on sait (volume Theorie des sondages)
# d : poids de depart ; X : ce que l'on connait de chacun ; tx : les vrais totaux
caler <- function(d, X, tx, loi = "droite") {
  X <- as.matrix(X)
  if (loi == "droite")                       # une etape ; poids negatifs possibles
  return(d * drop(1 + X %*% solve(crossprod(X, d * X), tx - colSums(d * X))))
  l <- rep(0, ncol(X))                       # loi exponentielle : Newton
  for (i in 1:100) { w <- d * exp(drop(X %*% l)); ecart <- tx - colSums(w * X)
    if (max(abs(ecart)) < 1e-9 * max(abs(tx))) return(w)
    l <- l + solve(crossprod(X, w * X), ecart) }
  stop("pas de solution : marges impossibles ?") }
# une marge apres l'autre, sur un tableau
ratisser <- function(t, lignes, colonnes, tours = 50) {
  stopifnot(abs(sum(lignes) - sum(colonnes)) < 1e-9)
  for (i in 1:tours) { t <- t * (lignes / rowSums(t))
    t <- sweep(t, 2, colonnes / colSums(t), "*") }; t }
quotient <- function(y, x, X) X * sum(y) / sum(x)
# erreur type d'un total, sondage simple : on remplace y par son residu e
erreur_residu <- function(e, N, p = 1) { n <- length(e)
  N * sqrt((1 - n / N) * sum(e^2) / (n - p) / n) }
effet_poids <- function(w) length(w) * sum(w^2) / sum(w)^2      # Kish, chapitre 3
