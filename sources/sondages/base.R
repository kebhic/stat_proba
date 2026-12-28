# Une population et sa liste (volume Theorie des sondages)
# y : valeur de chacun ; liste : TRUE si la personne est dans la base
couverture <- function(y, liste, poids = rep(1, length(y))) {
  tous <- weighted.mean(y, poids); dans <- weighted.mean(y[liste], poids[liste])
  hors <- weighted.mean(y[!liste], poids[!liste])
  w <- sum(poids[!liste]) / sum(poids)
  c(tous = tous, liste = dans, absents = hors, part = w, biais = w * (dans - hors)) }
# chaque ligne recoit 1/m, m = nombre de lignes de la personne ; 0 si etranger
partage <- function(personne, y, champ = TRUE) {
  m <- ave(rep(1, length(personne)), personne, FUN = sum); z <- champ / m
  c(effectif = sum(z), total = sum(z * y), moyenne = sum(z * y) / sum(z)) }
# deux comptages independants : n1, n2, et n12 vus deux fois
deux_comptages <- function(n1, n2, n12) n1 * n2 / n12
# plan de sondage : liste d'echantillons et leurs probabilites
inclusion <- function(ech, p, N)
  sapply(1:N, function(k) sum(p[sapply(ech, function(s) k %in% s)]))
