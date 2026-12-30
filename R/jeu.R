# Plan projectif d'ordre q : k = q + 1 images par carte, q^2 + q + 1 cartes et images.
# Polynômes irréductibles pour les corps GF(4), GF(8), GF(9).
.corps <- list(
  "2" = list(p = 2, m = 1), "3" = list(p = 3, m = 1),
  "4" = list(p = 2, m = 2, poly = c(1, 1)),    # x^2 = x + 1
  "5" = list(p = 5, m = 1), "7" = list(p = 7, m = 1),
  "8" = list(p = 2, m = 3, poly = c(1, 1, 0)), # x^3 = x + 1
  "9" = list(p = 3, m = 2, poly = c(2, 0)),    # x^2 = 2
  "11" = list(p = 11, m = 1)
)

.tables <- function(q) {
  f <- .corps[[as.character(q)]]
  p <- f$p; m <- f$m
  chiffres <- function(a) (a %/% p^(0:(m - 1))) %% p
  nombre <- function(v) sum((v %% p) * p^(0:(m - 1)))
  add <- function(a, b) nombre(chiffres(a) + chiffres(b))
  mul <- function(a, b) {
    if (m == 1) return((a * b) %% p)
    x <- chiffres(a); y <- chiffres(b); r <- numeric(2 * m - 1)
    for (i in 1:m) for (j in 1:m) r[i + j - 1] <- r[i + j - 1] + x[i] * y[j]
    for (d in (2 * m - 1):(m + 1)) {
      i <- (d - m):(d - 1)
      r[i] <- r[i] + r[d] * f$poly
    }
    nombre(r[1:m])
  }
  v <- 0:(q - 1)
  list(add = outer(v, v, Vectorize(add)), mul = outer(v, v, Vectorize(mul)))
}

#' Liste des cartes : chaque élément contient les indices de ses images.
#' @param k Nombre d'images par carte (3, 4, 5, 6, 8, 9, 10 ou 12).
construire_jeu <- function(k) {
  q <- k - 1
  if (length(k) != 1 || !as.character(q) %in% names(.corps))
    stop("k doit valoir ", paste(as.integer(names(.corps)) + 1, collapse = ", "))
  t <- .tables(q)
  v <- 0:(q - 1)
  point <- function(x, y) x * q + y + 1
  infini <- q^2 + seq_len(q + 1)
  cartes <- list()
  for (a in v) for (b in v) {
    y <- t$add[cbind(t$mul[a + 1, v + 1] + 1, b + 1)]
    cartes <- c(cartes, list(c(point(v, y), infini[a + 1])))
  }
  for (x in v) cartes <- c(cartes, list(c(point(x, v), infini[q + 1])))
  c(cartes, list(infini))
}
