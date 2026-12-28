# Correspondances multiples (volume Analyse des donnees) ; il faut afc.R
# d : une ligne par personne, une colonne par question
indicatrices <- function(d) do.call(cbind, lapply(names(d), function(q) {
  f <- factor(d[[q]]); z <- outer(as.character(f), levels(f), "==") * 1
  colnames(z) <- paste(q, levels(f), sep = "."); z }))
acm <- function(d) {
  Z <- indicatrices(d); a <- afc(Z); Q <- a$Q <- ncol(d)
  forts <- a$val[a$val > 1 / Q + 1e-9]                     # correction de Benzecri
  cor <- (Q / (Q - 1) * (forts - 1 / Q))^2; a$corrige <- cor / sum(cor)
  a$eta2 <- t(sapply(names(d), function(q) {               # rapports de correlation
    j <- startsWith(colnames(Z), paste0(q, "."))
    Q * colSums(a$s[j] * a$G[j, 1:2]^2) })); a }
# groupes supplementaires : moyenne de leurs personnes, sur racine de lambda
supplement <- function(a, x, k = 1:2)
  sweep(rowsum(a$F[, k], x) / c(table(x)), 2, sqrt(a$val[k]), "/")
