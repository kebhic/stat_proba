# Modele de Cox (volume Donnees de duree)
# y : dernier moment ; d : 1 si fini ; X : variables ; a : entree
# xt(X, u) : valeur des variables a la date u (par defaut, elles ne changent pas)
cox <- function(y, d, X, a = rep(0, length(y)), xt = function(X, u) X) {
  X <- as.matrix(X); dates <- sort(unique(y[d == 1])); b <- 0 * xt(X, dates[1])[1, ]
  for (tour in 0:25) {
    l <- 0; U <- 0 * b; I <- diag(0, length(b)); base <- NULL
    for (u in dates) {                                  # a chaque date de fin
      Z <- xt(X, u); la <- y >= u & a < u; f <- la & y == u & d == 1; m <- sum(f)
      R <- Z[la, , drop = FALSE]; F <- Z[f, , drop = FALSE]
      r <- exp(c(R %*% b)); q <- exp(c(F %*% b))
      h <- 0
      for (j in 0:(m - 1) / m) {                        # ex aequo : methode d'Efron
        s <- sum(r) - j * sum(q); e <- (colSums(r * R) - j * colSums(q * F)) / s
        I <- I + (crossprod(R, r * R) - j * crossprod(F, q * F)) / s - tcrossprod(e)
        U <- U - e; l <- l - log(s); h <- h + 1 / s }
      U <- U + colSums(F); l <- l + sum(F %*% b); base <- c(base, h) }
    if (tour == 0) nul <- c(l = l, score = sum(U * solve(I, U)))
    pas <- solve(I, U); b <- b + pas; if (max(abs(pas)) < 1e-9) break }
  e <- sqrt(diag(solve(I)))
  list(b = b, e = e, l = l, l0 = nul[["l"]], score = nul[["score"]],
       t = dates, H0 = cumsum(base),
       tableau = cbind(coef = b, erreur = e, rapport = exp(b),
                       bas = exp(b - 1.96 * e), haut = exp(b + 1.96 * e))) }
# survie d'une personne de variables x, a la date t
survie_cox <- function(m, t, x) sapply(t, function(u)
  exp(-c(0, m$H0)[1 + sum(m$t <= u)] * exp(sum(x * m$b))))
# concordance : part des paires bien classees par le score s
concordance <- function(y, d, s) { z <- sapply(which(d == 1), function(i) {
  p <- y > y[i]; c(sum(s[p] < s[i]) + sum(s[p] == s[i]) / 2, sum(p)) })
  sum(z[1, ]) / sum(z[2, ]) }
