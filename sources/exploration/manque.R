# Valeurs manquantes (volume Exploration des donnees)
# y : une variable a trous ; X : tableau complet qui sert a la prevoir
prevoir <- function(y, X, tirage = TRUE) {        # une imputation
  M <- model.matrix(~ ., data.frame(X)); v <- !is.na(y)
  S <- crossprod(M[v, ]); b <- solve(S, crossprod(M[v, ], y[v]))
  if (tirage) {                                   # on tire aussi la droite
    ddl <- sum(v) - ncol(M); s2 <- sum((y[v] - M[v, ] %*% b)^2) / rchisq(1, ddl)
    b <- b + sqrt(s2) * backsolve(chol(S), rnorm(ncol(M)))
    b0 <- rnorm(sum(!v), 0, sqrt(s2)) } else b0 <- 0
  y[!v] <- M[!v, , drop = FALSE] %*% b + b0; y }
# regles de Rubin : e, une estimation par table completee ; w, sa variance
rubin <- function(e, w) {
  m <- length(e); B <- var(e); T <- mean(w) + (1 + 1 / m) * B
  c(estimation = mean(e), ecart_type = sqrt(T), part_absence = (1 + 1 / m) * B / T) }
