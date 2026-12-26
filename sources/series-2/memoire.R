# Memoire longue, avec R de base (volume Series temporelles II)
poids <- function(d, n) { k <- seq_len(n - 1)        # coefficients de (1 - L)^d
  cumprod(c(1, (k - 1 - d) / k)) }
integrer <- function(e, d) { n <- length(e)          # fabrique une serie, d = memoire
  convolve(e, rev(poids(-d, n)), type = "open")[1:n] }
rho <- function(d, k) cumprod((seq_len(k) - 1 + d) / (seq_len(k) - d))  # correlations
periodogramme <- function(x) { n <- length(x); j <- seq_len((n - 1) %/% 2)
  list(l = 2 * pi * j / n, I = Mod(fft(x - mean(x))[j + 1])^2 / (2 * pi * n)) }
gph <- function(x, m = floor(sqrt(length(x)))) {     # pente pres de la frequence zero
  p <- periodogramme(x); z <- -2 * log(2 * sin(p$l[1:m] / 2))
  c(d = coef(lm(log(p$I[1:m]) ~ z))[[2]], se = pi / sqrt(24 * m)) }
whittle <- function(x) { p <- periodogramme(x)       # toutes les frequences
  f <- function(d) { g <- (2 * sin(p$l / 2))^(-2 * d)
    log(mean(p$I / g)) + mean(log(g)) }
  c(d = optimize(f, c(-0.49, 0.99))$minimum, se = sqrt(6 / (pi^2 * length(x)))) }
prevoir <- function(x, d, h, m = mean(x)) {
  y <- x - m; w <- -poids(d, length(x) + h)[-1]      # tout le passe compte
  for (i in seq_len(h)) y <- c(y, sum(w[seq_along(y)] * rev(y)))
  m + tail(y, h) }
