# Classification ascendante hierarchique, critere de Ward (il faut nuage.R)
# D2 : carres des distances ; p : poids, de somme 1
cah <- function(D2, p = rep(1 / nrow(D2), nrow(D2))) {
  n <- nrow(D2); qui <- -(1:n); fusion <- matrix(0, n - 1, 2); perte <- numeric(n - 1)
  E <- D2 * outer(p, p) / outer(p, p, "+"); diag(E) <- Inf    # perte de chaque paire
  for (t in 1:(n - 1)) {
    ij <- sort(arrayInd(which.min(E), dim(E))); i <- ij[1]; j <- ij[2]
    perte[t] <- E[i, j]; fusion[t, ] <- qui[ij]; qui[i] <- t    # le groupe numero t
    e <- ((p[i] + p) * E[i, ] + (p[j] + p) * E[j, ] - p * E[i, j]) / (p[i] + p[j] + p)
    e[c(i, j)] <- Inf; E[i, ] <- E[, i] <- e; E[j, ] <- E[, j] <- Inf
    p[i] <- p[i] + p[j]; p[j] <- 0 }
  structure(list(merge = fusion, height = perte, labels = rownames(D2)),
            class = "hclust") }
# part de l'inertie gardee par k groupes
gardee <- function(a, k) sapply(k, function(k) sum(rev(a$height)[seq_len(k - 1)])) /
  sum(a$height)
# reference sans groupes : on melange chaque colonne separement
hasard <- function(Y, k, B = 200) rowMeans(replicate(B, {
  Z <- apply(Y, 2, sample); gardee(cah(as.matrix(dist(Z))^2), k) }))
