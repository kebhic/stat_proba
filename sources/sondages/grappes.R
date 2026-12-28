# Tirer des groupes entiers, puis dans les groupes (volume Theorie des sondages)
# ressemblance dans des grappes de meme taille B
ressemblance <- function(y, g) { B <- length(y) / length(unique(g))
  1 - B / (B - 1) * sum((y - ave(y, g))^2) / sum((y - mean(y))^2) }
effet <- function(b, rho) 1 + (b - 1) * rho
# meilleur nombre de personnes par grappe ; voyage et entretien = couts
par_grappe <- function(voyage, entretien, rho)
  sqrt(voyage / entretien * (1 - rho) / rho)
# tirage proportionnel a la taille, avec remise : m numeros de grappes
tirer_taille <- function(taille, m)
  findInterval(runif(m) * sum(taille), cumsum(taille)) + 1
# moyenne de grappes tirees ainsi, et erreur type de Hansen et Hurwitz
estimer_grappes <- function(moyennes)
  c(moyenne = mean(moyennes), erreur_type = sd(moyennes) / sqrt(length(moyennes)))
