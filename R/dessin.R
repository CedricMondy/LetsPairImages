# Toutes les longueurs sont en mm, l'origine est au centre de la carte.
.contour <- function(forme, taille) {
  r <- taille / 2
  if (forme == "carree")
    return(list(x = c(-r, r, r, -r), y = c(-r, -r, r, r)))
  a <- if (forme == "hexagonale") (0:5) * pi / 3 else seq(0, 2 * pi, length.out = 181)
  list(x = r * cos(a), y = r * sin(a))
}

.hauteur <- function(forme, taille) if (forme == "hexagonale") taille * sqrt(3) / 2 else taille

# Le disque (x, y, r) tient-il dans la carte ?
.dedans <- function(x, y, r, forme, taille) {
  R <- taille / 2
  switch(forme,
    ronde = sqrt(x^2 + y^2) + r <= R,
    carree = max(abs(x), abs(y)) + r <= R,
    hexagonale = {
      a <- pi / 6 + (0:5) * pi / 3
      all(x * cos(a) + y * sin(a) <= R * sqrt(3) / 2 - r)
    })
}

# Placement aléatoire de k disques sans chevauchement ; on réduit si ça ne tient pas.
.placer <- function(k, forme, taille, marge = 2, tailles = "aleatoire",
                    facteurs = c(1.45, 1, 0.7)) {
  poids <- switch(tailles,
    aleatoire = stats::runif(k, 0.7, 1.3),
    trois = rep_len(facteurs, k),   # grande, moyenne, petite, à parts quasi égales
    uniforme = rep(1, k))
  # les plus grandes sont placées en premier
  poids <- sort(poids, decreasing = TRUE)
  base <- taille / 2 * 0.95 / sqrt(k)
  repeat {
    r <- poids * base
    x <- y <- numeric(k)
    ok <- TRUE
    for (i in seq_len(k)) {
      ok <- FALSE
      for (essai in 1:400) {
        p <- stats::runif(2, -taille / 2, taille / 2)
        j <- seq_len(i - 1)
        if (.dedans(p[1], p[2], r[i] + marge, forme, taille) &&
            all(sqrt((x[j] - p[1])^2 + (y[j] - p[2])^2) >= r[j] + r[i] + 0.8)) {
          x[i] <- p[1]; y[i] <- p[2]; ok <- TRUE
          break
        }
      }
      if (!ok) break
    }
    if (ok) return(data.frame(x = x, y = y, r = r))
    base <- base * 0.96
  }
}

.lire <- function(chemin, px = 600) {
  img <- magick::image_orient(magick::image_read(chemin)[1])
  img <- magick::image_trim(img)
  img <- magick::image_resize(img, paste0(px, "x", px, ">"))
  info <- magick::image_info(img)
  list(raster = grDevices::as.raster(img), ratio = info$width / info$height)
}

# Fenêtre d'une carte, graduée en mm
.fenetre <- function(x, y, largeur, taille, ...) {
  e <- c(-taille / 2, taille / 2)
  grid::viewport(x, y, width = largeur, height = largeur, xscale = e, yscale = e, ...)
}

.recto <- function(images, ids, forme, taille, tailles = "aleatoire",
                   facteurs = c(1.45, 1, 0.7)) {
  pos <- .placer(length(ids), forme, taille, tailles = tailles, facteurs = facteurs)
  ids <- sample(ids)
  c_ <- .contour(forme, taille)
  grid::grid.polygon(c_$x, c_$y, default.units = "native",
                     gp = grid::gpar(col = "grey40", fill = "white", lwd = 0.7))
  for (i in seq_along(ids)) {
    im <- images[[ids[i]]]
    h <- 2 * pos$r[i] / sqrt(1 + im$ratio^2)  # diagonale = diamètre du disque
    grid::pushViewport(grid::viewport(
      grid::unit(pos$x[i], "native"), grid::unit(pos$y[i], "native"),
      width = grid::unit(h * im$ratio, "native"), height = grid::unit(h, "native"),
      angle = stats::runif(1, 0, 360)))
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
