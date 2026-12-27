# Durees de Weibull avec une fragilite cachee, de loi gamma (volume Donnees de duree)
# risque de la personne : Z (a/t) (t/b)^a ; moyenne de Z : 1 ; variance : theta
# groupe : ceux qui partagent le meme Z (par defaut, chacun a le sien)
fragile <- function(y, d, X = NULL, groupe = seq_along(y), theta = NA) {
  X <- cbind(constante = rep(1, length(y)), X); k <- ncol(X); g <- factor(groupe)
  D <- c(tapply(d, g, sum)); ech <- 1 / c(apply(abs(X), 2, max), 1)
  valeur <- function(p, q) { a <- exp(p[k + 1]); r <- c(X %*% p[1:k])
    H <- c(tapply(exp(r) * y^a, g, sum))
    l <- sum(d * (r + log(a) + (a - 1) * log(y)))
    if (q < 1e-6) l - sum(H) else
      l + sum(lgamma(1 / q + D) - lgamma(1 / q) + D * log(q) -
                (1 / q + D) * log1p(q * H)) }
  libre <- is.na(theta)
  perte <- function(p) -valeur(p, if (libre) exp(p[k + 2]) else theta)
  p0 <- c(log(sum(d) / sum(y)), rep(0, k - 1), 0, if (libre) 0)
  o <- optim(p0, perte, method = "BFGS", hessian = TRUE, control = list(
    maxit = 2000, reltol = 1e-13, parscale = c(ech, if (libre) 1)))
  e <- sqrt(diag(solve(o$hessian))); b <- o$par[1:k]; names(b) <- colnames(X)
  list(b = b, e = e[1:k], a = exp(o$par[k + 1]), ea = e[k + 1],
       theta = if (libre) exp(o$par[k + 2]) else theta, logL = -o$value,
       H = exp(c(X %*% b)) * y^exp(o$par[k + 1]), D = D, g = g) }
# z_estime : fragilite moyenne de chaque groupe, une fois les durees connues
z_estime <- function(m) (1 / m$theta + m$D) / (1 / m$theta + c(tapply(m$H, m$g, sum)))
