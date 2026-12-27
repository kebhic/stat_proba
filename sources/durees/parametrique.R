# Modeles de duree avec une forme (volume Donnees de duree)
# ln T = X b + s W ; la loi de W donne la forme de T
lois <- list(
  weibull   = list(f = function(w) w - exp(w), S = function(w) -exp(w)),
  lognormal = list(f = function(w) dnorm(w, log = TRUE),
                   S = function(w) pnorm(w, lower.tail = FALSE, log.p = TRUE)),
  loglogist = list(f = function(w) dlogis(w, log = TRUE),
                   S = function(w) plogis(w, lower.tail = FALSE, log.p = TRUE)))
# ajuste : y duree, d 1 si finie, X variables ; fixe = 1 impose s = 1 (exponentielle)
ajuste <- function(y, d, X = NULL, loi = "weibull", fixe = NA) {
  X <- cbind(constante = rep(1, length(y)), X); L <- lois[[loi]]; k <- ncol(X)
  perte <- function(p) { s <- if (is.na(fixe)) exp(p[k + 1]) else fixe
    w <- c(log(y) - X %*% p[1:k]) / s
    -sum(d * (L$f(w) - log(s * y)) + (1 - d) * L$S(w)) }
  p0 <- c(qr.coef(qr(X), log(y)), if (is.na(fixe)) 0)
  o <- optim(p0, perte, method = "BFGS", hessian = TRUE,
             control = list(maxit = 1000, reltol = 1e-13, parscale = 1 / c(
               apply(abs(X), 2, max), if (is.na(fixe)) 1)))
  e <- sqrt(diag(solve(o$hessian))); b <- o$par[1:k]
  list(b = b, e = e[1:k], s = if (is.na(fixe)) exp(o$par[k + 1]) else fixe,
       logL = -o$value, aic = 2 * o$value + 2 * length(p0), loi = loi, X = X) }
# survie : part encore en cours a la date t, pour la personne de variables x
survie <- function(m, t, x = 1) exp(lois[[m$loi]]$S((log(t) - sum(x * m$b)) / m$s))
# residus de Cox et Snell : risque cumule de chacun a sa date de fin
residus <- function(m, y) -lois[[m$loi]]$S(c(log(y) - m$X %*% m$b) / m$s)
