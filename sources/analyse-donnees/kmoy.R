# Methode des k-moyennes, avec des poids (volume Analyse des donnees)
# X : une ligne par individu ; p : poids, de somme 1 ; C : centres de depart
carres <- function(X, C) outer(rowSums(X^2), rowSums(C^2), "+") - 2 * X %*% t(C)
centres <- function(X, p, g, C) {           # un groupe vide garde son ancien centre
  C[sort(unique(g)), ] <- rowsum(X * p, g) / c(rowsum(p, g)); C }
iterer <- function(X, p, C, tours = 100) {
  suite <- c(); g <- 0
  for (t in 1:tours) {
    D <- carres(X, C); h <- max.col(-D, "first")         # 1. le centre le plus proche
    if (all(h == g)) break
    g <- h; C <- centres(X, p, g, C)                 # 2. le centre du groupe
    suite <- c(suite, sum(p * rowSums((X - C[g, , drop = FALSE])^2))) }
  list(groupe = g, centres = C, dans = min(suite), suite = suite) }
# departs eloignes les uns des autres (k-means++)
semer <- function(X, p, k) {
  i <- sample(nrow(X), 1, prob = p)
  while (length(i) < k) {
    D <- apply(carres(X, X[i, , drop = FALSE]), 1, min)
    i <- c(i, sample(nrow(X), 1, prob = p * pmax(D, 0))) }
  X[i, , drop = FALSE] }
kmoy <- function(X, k, p = rep(1 / nrow(X), nrow(X)), essais = 50) {
  r <- lapply(1:essais, function(e) iterer(X, p, semer(X, p, k)))
  v <- sapply(r, `[[`, "dans"); a <- r[[which.min(v)]]; a$essais <- v; a }
silhouette <- function(D, g) {                    # D : tableau des distances
  M <- sapply(sort(unique(g)), function(k) rowSums(D[, g == k, drop = FALSE]))
  n <- c(table(g)); i <- cbind(seq_along(g), match(g, sort(unique(g))))
  m <- n[i[, 2]]
  a <- M[i] / pmax(m - 1, 1); N <- sweep(M, 2, n, "/"); N[i] <- Inf
  b <- apply(N, 1, min); ifelse(m == 1, 0, (b - a) / pmax(a, b)) }
