# Tirer dans des groupes (volume Theorie des sondages)
# g : groupe de chacun ; nh : nombre tire dans chaque groupe, dans l'ordre de table(g)
arrondir <- function(x, n) { e <- floor(x); r <- n - sum(e)   # la somme reste n
  if (r > 0) { k <- order(e - x)[1:r]; e[k] <- e[k] + 1 }; e }
proportionnelle <- function(N, n) arrondir(n * N / sum(N), n)
neyman <- function(N, S, n) { plein <- N == 1; nh <- N       # au plus N_h
  repeat { l <- !plein; nh[l] <- (n - sum(N[plein])) * (N * S)[l] / sum((N * S)[l])
    trop <- l & nh > N; if (!any(trop)) break
    plein <- plein | trop; nh[trop] <- N[trop] }
  arrondir(nh, n) }
# erreur type exacte de la moyenne
erreur <- function(N, S, nh)
  sqrt(sum(ifelse(nh >= N, 0, (N / sum(N))^2 * (1 - nh / N) * S^2 / nh)))
decrire <- function(y, g) { S <- tapply(y, g, sd); S[is.na(S)] <- 0
  list(N = tapply(y, g, length), moyenne = tapply(y, g, mean), S = S) }
