# Trois tests de H0, avec une vraisemblance l(b) (volume Theorie asymptotique)
# H0 s'ecrit de deux facons : b = h(g), ou bien r(b) = 0
pentes <- function(f, b) { f0 <- f(b); G <- sapply(seq_along(b), function(j) {
  e <- replace(0 * b, j, 1e-5 * max(1, abs(b[j])))
  (f(b + e) - f(b - e)) / (2 * sum(e)) }); matrix(G, length(f0)) }
trilogie <- function(l, b, h, g, r) {
  L <- function(b) sum(l(b)); grad <- function(b) colSums(pentes(l, b))
  monter <- function(f, x) { for (k in 1:5) x <- optim(x, function(x) -f(x),
    method = "BFGS", control = list(maxit = 1000, reltol = 1e-14))$par; x }
  b1 <- monter(L, b); b0 <- h(monter(function(g) L(h(g)), g))
  info <- function(b) { H <- -pentes(grad, b); (H + t(H)) / 2 }     # courbure
  R <- pentes(r, b1); V <- solve(info(b1)); s <- grad(b0)
  T <- c(rapport = 2 * (L(b1) - L(b0)),                              # la hauteur
         wald = drop(r(b1) %*% solve(R %*% V %*% t(R)) %*% r(b1)),   # la distance
         score = drop(s %*% solve(info(b0)) %*% s))                  # la pente
  list(libre = b1, contraint = b0, V = V, stat = T,
       p = pchisq(T, length(r(b1)), lower.tail = FALSE)) }
