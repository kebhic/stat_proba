# Analyse des correspondances (volume Analyse des donnees)
# N : tableau de comptages, une modalite par ligne et par colonne
afc <- function(N) {
  N <- as.matrix(N); P <- N / sum(N); r <- rowSums(P); s <- colSums(P)
  E <- (P - r %o% s) / sqrt(r %o% s)                       # ecarts a l'independance
  k <- min(dim(N)) - 1; e <- svd(E, nu = k, nv = k); val <- e$d[1:k]^2
  signe <- ifelse(colSums(e$u) < 0, -1, 1); nom <- paste0("axe", 1:k)
  F <- sweep(e$u / sqrt(r), 2, signe * e$d[1:k], "*")      # lignes
  G <- sweep(e$v / sqrt(s), 2, signe * e$d[1:k], "*")      # colonnes
  dimnames(F) <- list(rownames(N), nom); dimnames(G) <- list(colnames(N), nom)
  names(val) <- nom
  list(val = val, part = val / sum(val), khi2 = sum(N) * sum(val), F = F, G = G,
       r = r, s = s, ctrF = sweep(r * F^2, 2, val, "/"),
       ctrG = sweep(s * G^2, 2, val, "/"), cos2F = F^2 / rowSums(F^2),
       cos2G = G^2 / rowSums(G^2)) }
