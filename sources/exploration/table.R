# Structure d'un tableau (volume Exploration des donnees)
# ces colonnes designent-elles une seule ligne ?
cle <- function(d, noms) !anyDuplicated(d[noms])
# un nom sans accent ni majuscule
simple <- function(x) gsub("[^a-z]", "",
  chartr("àâäéèêëîïôöùûüç", "aaaeeeeiioouuuc", tolower(x)))
# large vers long : les colonnes autres que 'fixes' deviennent des lignes
en_long <- function(d, fixes) {
  a <- setdiff(names(d), fixes); n <- nrow(d)
  l <- d[rep(1:n, length(a)), fixes, drop = FALSE]; rownames(l) <- NULL
  l$quoi <- rep(a, each = n); l$valeur <- unlist(d[a], use.names = FALSE); l }
# long vers large : une cle double donnerait deux valeurs pour une case
en_large <- function(l, fixes) {
  stopifnot(cle(l, c(fixes, "quoi"))); d <- unique(l[fixes]); rownames(d) <- NULL
  colle <- function(x) do.call(paste, c(x[fixes], sep = "|"))
  for (k in unique(l$quoi)) {
    m <- l[l$quoi == k, ]; d[[k]] <- m$valeur[match(colle(d), colle(m))] }
  d }
# reunir deux tables, et dire ce qui s'est passe
reunir <- function(a, b, par) {
  m <- merge(a, b, by = par); x <- a[[par]]; y <- b[[par]]
  cat(nrow(a), "et", nrow(b), "lignes ->", nrow(m),
      "| perdues :", sum(!x %in% y), "et", sum(!y %in% x),
      "| cle unique :", !anyDuplicated(x), "et", !anyDuplicated(y), "\n")
  m }
