# Lire un graphique (volume Exploration des donnees)
# hauteur / largeur du cadre pour que la pente ordinaire soit a 45 degres
format45 <- function(x, y) {
  p <- abs(diff(y) / diff(x))
  diff(range(y)) / diff(range(x)) / median(p[p > 0]) }
# angle, en degres, entre deux pentes a et b, dans un dessin etire de k vers le haut
angle <- function(a, b, k) (atan(k * b) - atan(k * a)) * 180 / pi
# planche de m dessins : le vrai est cache parmi m - 1 melanges
planche <- function(y, m = 20) {
  place <- sample(m, 1)
  l <- lapply(1:m, function(j) if (j == place) y else sample(y))
  list(place = place, y = l) }
# chance que k personnes sur K, ou plus, trouvent le vrai dessin par hasard
chance <- function(k, K, m = 20) 1 - pbinom(k - 1, K, 1 / m)
