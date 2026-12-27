# Analyse en composantes principales (volume Analyse des donnees) ; il faut nuage.R
# reduite = TRUE : chaque variable est divisee par son ecart type
acp <- function(X, p = rep(1 / nrow(X), nrow(X)), reduite = TRUE) {
  n <- nuage(X, p); Z <- if (reduite) sweep(n$Y, 2, n$s, "/") else n$Y
  e <- eigen(crossprod(Z, p * Z), symmetric = TRUE)
  k <- e$values > 1e-10; val <- e$values[k]; U <- e$vectors[, k, drop = FALSE]
  U <- sweep(U, 2, ifelse(colSums(U) < 0, -1, 1), "*")     # signe : une convention
  C <- Z %*% U; d2 <- rowSums(Z^2)                         # C : les composantes
  cor <- crossprod(Z, p * C) / tcrossprod(sqrt(diag(crossprod(Z, p * Z))), sqrt(val))
  nom <- paste0("axe", seq_along(val)); names(val) <- nom
  dimnames(U) <- dimnames(cor) <- list(colnames(X), nom)
  dimnames(C) <- list(rownames(X), nom)
  list(val = val, part = val / sum(val), U = U, C = C, cor = cor, g = n$g, s = n$s,
       ctr = sweep(p * C^2, 2, val, "/"), cos2 = C^2 / d2) }
