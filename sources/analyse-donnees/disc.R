# Analyse discriminante (volume Analyse des donnees)
# X : tableau de nombres ; g : le groupe de chaque individu, connu
disc <- function(X, g, prior = NULL) {
  X <- as.matrix(X); g <- factor(g); n <- nrow(X); p <- c(table(g)) / n
  G <- rowsum(X, g) / c(table(g)); m <- colMeans(X)
  W <- crossprod(X - G[as.integer(g), , drop = FALSE]) / n          # dans les groupes
  R <- chol(W)            # metrique W^-1
  H <- backsolve(R, t(sweep(G, 2, m) * sqrt(p)), transpose = TRUE)  # les centres
  s <- svd(H); k <- seq_len(min(nlevels(g) - 1, ncol(X)))
  axes <- backsolve(R, s$u[, k, drop = FALSE]); rownames(axes) <- colnames(X)
  l <- s$d[k]^2; if (is.null(prior)) prior <- p
  U <- solve(W, t(G)); cst <- log(prior) - colSums(t(G) * U) / 2    # scores lineaires
  list(pouvoir = l / (1 + l), axes = axes, F = sweep(X, 2, m) %*% axes, centres = G,
       W = W, U = U, cst = cst, noms = levels(g)) }
scores <- function(a, X) sweep(as.matrix(X) %*% a$U, 2, a$cst, "+")
classer <- function(a, X) a$noms[max.col(scores(a, X), "first")]
un_dehors <- function(X, g, ...) sapply(seq_len(nrow(X)), function(i)   # un par un
  classer(disc(X[-i, , drop = FALSE], g[-i], ...), X[i, , drop = FALSE]))
