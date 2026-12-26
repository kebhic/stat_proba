# Deux outils pour les series qui derivent ensemble (volume Series temporelles II)
adf <- function(x, p = 1, constante = TRUE) {       # statistique t de Dickey et Fuller
  d <- diff(x); n <- length(d); i <- (p + 1):n; Z <- cbind(niveau = x[i])
  if (constante) Z <- cbind(Z, 1)
  if (p > 0) Z <- cbind(Z, sapply(1:p, function(l) d[i - l]))
  m <- lm.fit(Z, d[i]); s2 <- sum(m$residuals^2) / (length(i) - ncol(Z))
  unname(m$coefficients[1] / sqrt(s2 * solve(crossprod(Z))[1, 1])) }

johansen <- function(Y, p = 2) {                    # p : retards du VAR en niveaux
  Y <- as.matrix(Y); D <- diff(Y); n <- nrow(D); i <- p:n; k <- ncol(Y)
  Z <- matrix(1, length(i), 1)                      # constante libre
  if (p > 1) for (l in 1:(p - 1)) Z <- cbind(Z, D[i - l, ])
  R0 <- lm.fit(Z, D[i, ])$residuals; R1 <- lm.fit(Z, Y[i, ])$residuals
  N <- length(i); S01 <- crossprod(R0, R1) / N
  S00 <- crossprod(R0) / N; S11 <- crossprod(R1) / N
  C <- solve(chol(S11)); e <- eigen(t(C) %*% t(S01) %*% solve(S00, S01) %*% C)
  b <- C %*% e$vectors; beta <- b[, 1] / b[1, 1]    # premiere serie : coefficient 1
  a <- drop(S01 %*% beta) / drop(t(beta) %*% S11 %*% beta)
  list(lambda = e$values, trace = rev(cumsum(rev(-N * log(1 - e$values)))),
       beta = setNames(beta, colnames(Y)), alpha = setNames(a, colnames(Y))) }
