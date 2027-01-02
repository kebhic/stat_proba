# Diviser chacun par sa chance (volume Theorie des sondages)
# chances proportionnelles a x, de somme n ; un geant est pris a coup sur
chances <- function(x, n) { p <- n * x / sum(x)
  while (any(p > 1 + 1e-9)) { g <- p >= 1 - 1e-9; p[g] <- 1
    p[!g] <- (n - sum(g)) * x[!g] / sum(x[!g]) }
  p }
ht <- function(y, p) sum(y / p)                       # total : Horvitz et Thompson
hajek <- function(y, p) sum(y / p) / sum(1 / p)       # moyenne : Hajek
# tirage par chances cumulees : un depart u, puis un pas de 1
tirer_cumul <- function(p, u = runif(1)) {
  a <- ceiling(c(0, cumsum(p)) - u - 1e-9); which(diff(a) > 0) }
# tous les echantillons possibles de ce tirage, avec leurs probabilites
tous <- function(p) { f <- sort(unique(round(c(0, cumsum(p) %% 1, 1), 9)))
  u <- (head(f, -1) + f[-1]) / 2
  list(s = lapply(u, function(v) tirer_cumul(p, v)), q = diff(f)) }
# erreur type quand on compare les y / p entre eux (Hansen et Hurwitz)
erreur_ht <- function(y, p) { n <- length(y); sqrt(n * var(y / p)) }
