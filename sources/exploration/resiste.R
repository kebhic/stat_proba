# Resumes qui resistent (volume Exploration des donnees)
# ecart median : la mediane des distances a la mediane, mise a l'echelle normale
ecart_median <- function(x) 1.4826 * median(abs(x - median(x)))
score <- function(x) (x - median(x)) / ecart_median(x)      # le score resistant
rognee <- function(x, a = .1) {                   # sans les a % de chaque bout
  k <- floor(a * length(x)); mean(sort(x)[(k + 1):(length(x) - k)]) }
droite_mediane <- function(x, y) {                          # la mediane des pentes
  p <- outer(y, y, "-") / outer(x, x, "-"); b <- median(p[upper.tri(p)], na.rm = TRUE)
  c(depart = median(y - b * x), pente = b) }
