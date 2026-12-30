# Toutes les longueurs sont en mm, l'origine est au centre de la carte.
.contour <- function(forme, taille) {
  r <- taille / 2
  if (forme == "carree")
    return(list(x = c(-r, r, r, -r), y = c(-r, -r, r, r)))
  a <- if (forme == "hexagonale") (0:5) * pi / 3 else seq(0, 2 * pi, length.out = 181)
  list(x = r * cos(a), y = r * sin(a))
}

.hauteur <- function(forme, taille) if (forme == "hexagonale") taille * sqrt(3) / 2 else taille

# Cellules utilisables de la carte, à `marge` mm du bord
.interieur <- function(x, y, forme, taille, marge) {
  R <- taille / 2
  switch(forme,
         ronde = sqrt(x^2 + y^2) <= R - marge,
         carree = pmax(abs(x), abs(y)) <= R - marge,
         hexagonale = {
           ok <- TRUE
           for (a in pi / 6 + (0:5) * pi / 3)
             ok <- ok & (x * cos(a) + y * sin(a) <= R * sqrt(3) / 2 - marge)
           ok
         })
}

# Placement selon la forme réelle des images, sur une grille de pas `pas` mm.
# d = diagonale de l'image en mm ; on réduit toutes les images tant que ça ne tient pas.
.placer <- function(images, forme, taille, ecart = 1, marge = 2,
                    tailles = "aleatoire", facteurs = c(1.45, 1, 0.7), pas = 0.5) {
  k <- length(images)
  poids <- switch(tailles,
                  aleatoire = stats::runif(k, 0.7, 1.3),
                  trois = rep_len(facteurs, k),
                  uniforme = rep(1, k))
  poids <- sort(poids, decreasing = TRUE)
  angle <- stats::runif(k, 0, 360)
  
  bord <- ceiling(ecart / pas) + 2
  N <- ceiling(taille / pas) + 2 * bord
  co <- (seq_len(N) - (N + 1) / 2) * pas
  libre <- outer(co, co, .interieur, forme = forme, taille = taille, marge = marge)
  r <- ceiling(ecart / pas)
  disque <- expand.grid(i = -r:r, j = -r:r)
  disque <- disque[disque$i^2 + disque$j^2 <= (ecart / pas)^2, ]
  halo <- disque$i + disque$j * N
  
  base <- 1.6 * taille / sqrt(k)
  repeat {
    if (base < taille / 50) stop("Impossible de placer les images : réduisez les marges.")
    occupe <- !libre
    d <- pmin(poids * base, taille)
    x <- y <- numeric(k)
    for (n in seq_len(k)) {
      a <- angle[n] * pi / 180
      u <- images[[n]]$u * d[n] / pas
      v <- images[[n]]$v * d[n] / pas
      i <- round(u * cos(a) - v * sin(a))
      j <- round(u * sin(a) + v * cos(a))
      cellules <- unique(i + j * N)
      test <- cellules[seq(1, length(cellules), length.out = min(200, length(cellules)))]
      ci <- c(1 - min(i), N - max(i))
      cj <- c(1 - min(j), N - max(j))
      ok <- FALSE
      if (ci[1] <= ci[2] && cj[1] <= cj[2]) for (essai in 1:300) {
        px <- ci[1] + sample.int(ci[2] - ci[1] + 1, 1) - 1
        py <- cj[1] + sample.int(cj[2] - cj[1] + 1, 1) - 1
        centre <- px + (py - 1) * N
        # test rapide sur quelques points, puis test complet
        if (!any(occupe[test + centre]) && !any(occupe[cellules + centre])) {
          occupe[as.vector(outer(cellules + centre, halo, "+"))] <- TRUE
          x[n] <- co[px]; y[n] <- co[py]; ok <- TRUE
          break
        }
      }
      if (!ok) break
    }
    if (ok) return(data.frame(x = x, y = y, d = d, angle = angle))
    base <- base * 0.94
  }
}

.lire <- function(chemin, px = 600) {
  img <- magick::image_orient(magick::image_read(chemin)[1])
  img <- magick::image_trim(img)
  img <- magick::image_resize(img, paste0(px, "x", px, ">"))
  info <- magick::image_info(img)
  # pixels opaques (version réduite), en fraction de la diagonale
  mini <- magick::image_data(magick::image_resize(img, "128x128"), "rgba")
  W <- dim(mini)[2]; H <- dim(mini)[3]
  alpha <- matrix(as.integer(mini[4, , ]), W, H)
  op <- which(alpha > 20, arr.ind = TRUE)
  if (nrow(op) == 0) stop("Une image est entièrement transparente.")
  diagonale <- sqrt(W^2 + H^2)
  list(raster = grDevices::as.raster(img), ratio = info$width / info$height,
       u = unname(op[, 1] - (W + 1) / 2) / diagonale,
       v = -unname(op[, 2] - (H + 1) / 2) / diagonale)
}

# Fenêtre d'une carte, graduée en mm
.fenetre <- function(x, y, largeur, taille, ...) {
  e <- c(-taille / 2, taille / 2)
  grid::viewport(x, y, width = largeur, height = largeur, xscale = e, yscale = e, ...)
}

.recto <- function(images, ids, forme, taille, tailles = "aleatoire",
                   facteurs = c(1.45, 1, 0.7), ecart = 1, marge = 2) {
  ids <- sample(ids)
  pos <- .placer(images[ids], forme, taille, ecart, marge, tailles, facteurs)
  c_ <- .contour(forme, taille)
  grid::grid.polygon(c_$x, c_$y, default.units = "native",
                     gp = grid::gpar(col = "grey40", fill = "white", lwd = 0.7))
  for (i in seq_along(ids)) {
    im <- images[[ids[i]]]
    h <- pos$d[i] / sqrt(1 + im$ratio^2)
    grid::pushViewport(grid::viewport(
      grid::unit(pos$x[i], "native"), grid::unit(pos$y[i], "native"),
      width = grid::unit(h * im$ratio, "native"), height = grid::unit(h, "native"),
      angle = pos$angle[i]))
    grid::grid.raster(im$raster, width = 1, height = 1)
    grid::popViewport()
  }
}

# L'image du dos couvre toute la forme (recadrée, sans déformation), fond perdu compris.
.verso <- function(dos, forme, taille, fond_perdu = 1.5) {
  t2 <- taille + 2 * fond_perdu
  c_ <- .contour(forme, t2)
  masque <- grid::polygonGrob(c_$x, c_$y, default.units = "native")
  e <- c(-taille / 2, taille / 2)
  grid::pushViewport(grid::viewport(clip = masque, xscale = e, yscale = e))
  h <- .hauteur(forme, t2)
  larg <- max(t2, h * dos$ratio)
  grid::grid.raster(dos$raster, width = grid::unit(larg, "native"),
                    height = grid::unit(larg / dos$ratio, "native"))
  grid::popViewport()
}