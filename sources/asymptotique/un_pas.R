# Un pas de Newton depuis un depart simple (volume Theorie asymptotique)
# depart : un nombre ; score(x, t) : pente de la log-vraisemblance de chaque donnee
# info(t) : information d'une donnee
un_pas <- function(x, depart, score, info) {
  t1 <- depart + mean(score(x, depart)) / info(depart)
  c(depart = depart, un_pas = t1, erreur_type = 1 / sqrt(length(x) * info(t1)))
}
