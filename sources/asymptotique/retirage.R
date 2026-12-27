# Retirer dans ses propres donnees (volume Theorie asymptotique)
# marges : f(d) rend une valeur et son erreur type ; trois marges a 95 %
marges <- function(d, f, B = 1999) {
  o <- f(d); n <- nrow(d)
  z <- replicate(B, f(d[sample(n, replace = TRUE), , drop = FALSE]))
  q <- quantile((z[1, ] - o[1]) / z[2, ], c(.975, .025), names = FALSE)
  m <- rbind(normale = o[1] + c(-1.96, 1.96) * o[2],
             percentiles = quantile(z[1, ], c(.025, .975), names = FALSE),
             "retirage de t" = o[1] - q * o[2])
  colnames(m) <- c("bas", "haut"); m }
# sauvage : teste b[j] = 0 quand les donnees sont liees par groupe
sauvage <- function(y, X, j, groupe, B = 999) {
  X <- cbind(1, X); j <- j + 1; g <- as.integer(factor(groupe)); G <- max(g)
  A <- solve(crossprod(X), t(X)); a <- A[j, ]
  t_groupe <- function(y) { e <- y - X %*% (A %*% y)
    sum(a * y) / sqrt(sum(rowsum(a * e, g)^2) * G / (G - 1)) }
  p0 <- X[, -j, drop = FALSE]; f0 <- drop(p0 %*% qr.solve(p0, y)); e0 <- y - f0
  t <- t_groupe(y)                            # sous l'hypothese, on change des signes
  s <- replicate(B, t_groupe(f0 + e0 * sample(c(-1, 1), G, TRUE)[g]))
  c(t = t, p_normale = 2 * pnorm(-abs(t)),
    p_sauvage = mean(c(abs(s), Inf) >= abs(t))) }
