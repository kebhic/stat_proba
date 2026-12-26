# Regimes caches. A[i, j] : passer de i a j ; m, s : moyennes et ecarts types
filtrer <- function(y, m, s, A, p1) {
  n <- length(y); P <- F <- matrix(0, n, length(m)); l <- 0; p <- p1
  for (t in 1:n) {
    if (t > 1) p <- drop(F[t - 1, ] %*% A)            # 1. prevoir le regime
    w <- p * dnorm(y[t], m, s); P[t, ] <- p           # 2. corriger : regle de Bayes
    F[t, ] <- w / sum(w); l <- l + log(sum(w)) }
  S <- F; N <- 0 * A                                  # 3. revenir en arriere
  for (t in (n - 1):1) {
    J <- A * outer(F[t, ], S[t + 1, ] / P[t + 1, ])   # regimes de t et t + 1
    S[t, ] <- rowSums(J); N <- N + J }
  list(filtre = F, lisse = S, passages = N, logvrais = l) }
regimes <- function(y, m, s = sd(y), p = 0.9, variances = FALSE, tours = 2000) {
  K <- length(m); s <- rep(s, length.out = K); p1 <- rep(1 / K, K)
  A <- matrix((1 - p) / (K - 1), K, K); diag(A) <- p; avant <- -Inf
  for (i in 1:tours) {
    f <- filtrer(y, m, s, A, p1); W <- f$lisse        # E : qui etait ou ?
    if (f$logvrais - avant < 1e-8) break else avant <- f$logvrais
    A <- f$passages / rowSums(f$passages)
    p1 <- W[1, ]; m <- colSums(W * y) / colSums(W)         # M : moyennes
    v <- W * outer(y, m, "-")^2
    s <- sqrt(if (variances) colSums(v) / colSums(W) else rep(sum(v) / length(y), K)) }
  c(list(m = m, s = s, A = A, tours = i), f) }
