# Marges d'une fonction de coefficients, avec R de base (volume Theorie asymptotique)
pente <- function(g, b) sapply(seq_along(b), function(j) {         # gradient de g en b
  e <- replace(0 * b, j, 1e-5 * max(1, abs(b[j])))
  (g(b + e) - g(b - e)) / (2 * sum(e)) })
delta <- function(g, b, V, z = qnorm(0.975)) {   # b : estimations ; V : leurs covariances
  s <- sqrt(sum(pente(g, b) * (V %*% pente(g, b))))
  c(valeur = g(b), se = s, bas = g(b) - z * s, haut = g(b) + z * s) }
fieller <- function(a, b, V, z = qnorm(0.975)) {   # marge du rapport a / b
  A <- b^2 - z^2 * V[2, 2]; B <- a * b - z^2 * V[1, 2]; C <- a^2 - z^2 * V[1, 1]
  D <- B^2 - A * C                            # les r tels que A r^2 - 2 B r + C <= 0
  if (A > 0) c(bas = (B - sqrt(D)) / A, haut = (B + sqrt(D)) / A)
  else if (D > 0) c("jusqu'a" = (B + sqrt(D)) / A, "puis apres" = (B - sqrt(D)) / A)
  else c(bas = -Inf, haut = Inf) }
