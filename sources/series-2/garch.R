# Un GARCH(1,1), simple ou asymetrique, avec R de base (volume Series temporelles II)
variance <- function(p, r) {                        # p = omega, alpha, beta (, gamma)
  g <- if (length(p) == 4) p[4] else 0; n <- length(r)
  x <- p[1] + (p[2] + g * (r < 0)) * r^2            # ce que chaque jour apporte
  c(var(r), filter(x[-n], p[3], "recursive", init = var(r))) }

couts <- function(p, r) { s <- variance(p, r); (log(s) + r^2 / s) / 2 }

garch <- function(r, asymetrie = FALSE) {           # r : rendements centres
  cout <- function(q) { p <- exp(q)                 # des coefficients positifs
    if (p[2] + p[3] + sum(p[-(1:3)]) / 2 >= 1) 1e10 else sum(couts(p, r)) }
  o <- list(par = log(c(0.05 * var(r), 0.05, 0.90, if (asymetrie) 0.05)))
  for (k in 1:3) o <- optim(o$par, cout, control = list(maxit = 5000, reltol = 1e-12))
  p <- setNames(exp(o$par), c("omega", "alpha", "beta", "gamma")[seq_along(o$par)])
  G <- sapply(seq_along(p), function(i) { e <- replace(0 * p, i, 1e-4 * p[i])
    (couts(p + e, r) - couts(p - e, r)) / (2e-4 * p[i]) })      # pentes, jour par jour
  H <- solve(optimHess(p, function(p) sum(couts(p, r)),
                       control = list(ndeps = 1e-4 * p)))
  list(coef = p, se = setNames(sqrt(diag(H %*% crossprod(G) %*% H)), names(p)),
       sigma = sqrt(variance(p, r)), vraisemblance = -o$value) }
