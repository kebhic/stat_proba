# Le risque, intervalle par intervalle (volume Donnees de duree)
# t : durees completes ; bornes : debut du premier intervalle, puis chaque fin
risque <- function(t, bornes) {
  k <- length(bornes) - 1; a <- bornes[1:k]; b <- bornes[-1]
  presents <- sapply(a, function(s) sum(t > s))
  fins <- presents - sapply(b, function(s) sum(t > s))
  temps <- sapply(1:k, function(i) sum(pmin(t, b[i]) - pmin(t, a[i])))
  r <- fins / temps; m <- exp(1.96 / sqrt(fins))
  data.frame(de = a, a = b, presents, fins, temps, risque = r,
             bas = r / m, haut = r * m) }
# reste : duree moyenne restante, pour ceux qui ont deja tenu s
reste <- function(t, s) sapply(s, function(u) mean(t[t > u] - u))
