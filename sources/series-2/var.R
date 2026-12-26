# Trois outils pour les modeles VAR, avec R de base (volume Series temporelles II)
estimer_var <- function(Y, p) {                     # Y : une ligne par date
  k <- ncol(Y); E <- embed(as.matrix(Y), p + 1)
  y <- E[, 1:k]; Z <- cbind(1, E[, -(1:k)])        # la constante, puis les retards 1 a p
  B <- solve(crossprod(Z), crossprod(Z, y)); U <- y - Z %*% B
  colnames(U) <- colnames(Y)
  A <- lapply(1:p, function(l) t(B[1 + (l - 1) * k + 1:k, , drop = FALSE]))
  list(A = A, c = B[1, ], B = B, U = U, S = crossprod(U) / (nrow(y) - ncol(Z)),
       y = y, Z = Z, k = k, p = p) }

reponses <- function(m, H, P = t(chol(m$S))) {     # reponses[i, j, h + 1] : i au choc j
  Psi <- list(diag(m$k))
  for (h in 1:H) Psi[[h + 1]] <-
    Reduce(`+`, lapply(1:min(h, m$p), function(l) m$A[[l]] %*% Psi[[h - l + 1]]))
  R <- sapply(Psi, function(M) M %*% P, simplify = "array")
  dimnames(R) <- list(colnames(m$U), colnames(m$U), 0:H); R }

granger <- function(m, de, vers) {                  # les retards de "de" servent-ils ?
  nom <- colnames(m$U); j <- match(de, nom); y <- m$y[, match(vers, nom)]
  sans <- 1 + (1:m$p - 1) * m$k + j; ddl <- nrow(m$Z) - ncol(m$Z)
  s1 <- sum(lm.fit(m$Z, y)$residuals^2); s0 <- sum(lm.fit(m$Z[, -sans], y)$residuals^2)
  F <- (s0 - s1) / m$p / (s1 / ddl)
  c(F = F, p = pf(F, m$p, ddl, lower.tail = FALSE)) }
