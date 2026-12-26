# Combiner des previsions, avec R de base (volume Series temporelles II)
optimaux <- function(E, retrait = 1e-4) {   # E : une colonne d'erreurs par methode
  S <- crossprod(E) / nrow(E)             # retrait : 0 = donnees seules, 1 = poids egaux
  S <- (1 - retrait) * S + retrait * mean(diag(S)) * diag(ncol(S))
  w <- solve(S, rep(1, ncol(S))); w / sum(w) }
en_ligne <- function(E, eta) {              # poids de chaque date, avec le seul passe
  perte <- rbind(0, apply(E^2, 2, cumsum))[seq_len(nrow(E)), ]
  w <- exp(-eta * (perte - apply(perte, 1, min))); w / rowSums(w) }
dm <- function(e1, e2) {                    # test de Diebold et Mariano, a un pas
  d <- e1^2 - e2^2; t <- mean(d) / sqrt(var(d) / length(d))
  c(t = t, p = 2 * pt(-abs(t), length(d) - 1)) }
englobe <- function(e1, e2)            # part a donner a la methode 2, erreur type, p
  summary(lm(e1 ~ 0 + I(e1 - e2)))$coef[1, c(1, 2, 4)]
