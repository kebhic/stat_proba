# Un rapport que l'on peut refaire (volume Exploration des donnees)
# suite pseudo-aleatoire x -> (a x + c) modulo m, a partir d'une graine
suite <- function(graine, n, a = 5, c = 3, m = 16) {
  x <- numeric(n); for (i in 1:n) x[i] <- graine <- (a * graine + c) %% m
  x }
# cle de controle a deux chiffres : le reste de la division par 97
cle97 <- function(x) x %% 97
# empreinte de chaque fichier ; ecrire une fois, puis comparer
empreinte <- function(f) unname(tools::md5sum(f))
memes <- function(f, attendu) all(empreinte(f) == attendu)
# arreter le rapport si une phrase n'est plus vraie
exige <- function(condition, message)
  if (!isTRUE(condition)) stop(message, call. = FALSE) else invisible(TRUE)
