# Durees coupees et entrees tardives (volume Donnees de duree)
# sortie : dernier moment observe ; fin : 1 si cela s'est arrete, 0 si coupe
# entree : moment ou l'on commence a observer (0 si l'on suit depuis le debut)
taux <- function(sortie, fin, entree = 0) {
  d <- sum(fin); E <- sum(sortie - entree); r <- d / E
  c(fins = d, temps = E, risque = r, bas = r * exp(-1.96 / sqrt(d)),
    haut = r * exp(1.96 / sqrt(d))) }
# le meme calcul, dans chaque intervalle entre deux bornes
taux_par <- function(sortie, fin, bornes, entree = rep(0, length(sortie))) {
  k <- length(bornes) - 1
  z <- t(sapply(1:k, function(i) { a <- bornes[i]; b <- bornes[i + 1]
    la <- sortie > a & entree < b                      # observes dans l'intervalle
    taux(pmin(sortie, b)[la], (fin == 1 & sortie <= b)[la], pmax(entree, a)[la]) }))
  data.frame(de = bornes[-(k + 1)], a = bornes[-1], z) }
