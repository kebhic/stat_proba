# Un estimateur defini par des equations (volume Theorie asymptotique)
# psi(b) : une ligne par individu, une colonne par equation ; moyennes nulles
resoudre <- function(psi, b, tours = 100, pas = 1e-5) {
  for (k in 1:tours) { e <- solve(jacobien(psi, b, pas), colMeans(psi(b))); b <- b - e
    if (max(abs(e)) < 1e-9) break }
  b }
jacobien <- function(psi, b, pas = 1e-5) sapply(seq_along(b), function(j) {
  e <- replace(0 * b, j, pas * max(1, abs(b[j])))
  colMeans(psi(b + e) - psi(b - e)) / (2 * sum(e)) })
sandwich <- function(psi, b, pas = 1e-5, groupe = NULL) {
  P <- psi(b); n <- nrow(P); A <- jacobien(psi, b, pas)          # le pain
  if (!is.null(groupe)) P <- rowsum(P, groupe)                   # individus lies
  B <- crossprod(P) / n; solve(A) %*% B %*% t(solve(A)) / n }    # la garniture
