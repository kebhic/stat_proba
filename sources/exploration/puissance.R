# Transformations de Box et Cox (volume Exploration des donnees)
bc <- function(y, l) if (abs(l) < 1e-8) log(y) else (y^l - 1) / l
retour <- function(z, l) if (abs(l) < 1e-8) exp(z) else (l * z + 1)^(1 / l)
# vraisemblance de la puissance l, dans le modele y ~ X
vrais <- function(l, y, X) {
  e <- lm.fit(X, bc(y, l))$residuals
  -length(y) / 2 * log(mean(e^2)) + (l - 1) * sum(log(y)) }
choisir <- function(y, X = matrix(1, length(y))) {
  f <- function(l) vrais(l, y, X); m <- optimize(f, c(-3, 3), maximum = TRUE)
  g <- function(l) f(l) - m$objective + qchisq(.95, 1) / 2
  c(bas = uniroot(g, c(-5, m$maximum))$root, puissance = m$maximum,
    haut = uniroot(g, c(m$maximum, 5))$root) }
