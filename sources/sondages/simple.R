# Sondage aleatoire simple (volume Theorie des sondages)
tirer <- function(N, n) order(runif(N))[1:n]        # n numeros parmi N, sans remise
# estimation d'une moyenne : y = valeurs de l'echantillon, N = taille de la population
estimer <- function(y, N, z = 1.96) {
  n <- length(y); m <- mean(y); e <- sqrt((1 - n / N) * var(y) / n)
  c(moyenne = m, erreur_type = e, bas = m - z * e, haut = m + z * e) }
# taille pour une marge donnee ; S2 = variance dans la population
taille <- function(marge, S2 = .25, N = Inf, z = 1.96) {
  n0 <- z^2 * S2 / marge^2; ceiling(n0 / (1 + n0 / N)) }
# tirage systematique : un depart au hasard, puis un pas k
systematique <- function(N, k) seq(sample(k, 1), N, by = k)
