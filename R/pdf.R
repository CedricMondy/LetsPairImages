#' Crée le PDF recto-verso (pages impaires : faces ; pages paires : dos).
#'
#' @param images Chemins des images (au moins k^2 - k + 1).
#' @param dos Chemin de l'image du dos.
#' @param fichier PDF à écrire.
#' @param forme "ronde", "hexagonale" ou "carree".
#' @param k Nombre d'images par carte.
#' @param taille Diamètre, côté, ou largeur pointe à pointe, en mm.
#' @param retournement Réglage recto-verso de l'imprimante : "long" ou "court" bord.
#' @param tailles Tailles des images sur une carte : "aleatoire", "trois" ou "uniforme".
#' @param facteurs Proportions grande, moyenne, petite (si tailles = "trois").
#' @param ecart Espace minimal entre deux images, en mm.
#' @param marge Distance minimale entre les images et le bord, en mm.
#' @param graine Graine pour reproduire la même disposition.
creer_jeu <- function(images, dos, fichier = "jeu.pdf",
                      forme = c("ronde", "hexagonale", "carree"), k = 8,
                      taille = 85, retournement = c("long", "court"), graine = 1,
                      tailles = c("aleatoire", "trois", "uniforme"),
                      facteurs = c(1.45, 1, 0.7), ecart = 1, marge = 2) {
  tailles <- match.arg(tailles)
  stopifnot(length(facteurs) == 3, all(facteurs > 0))
  forme <- match.arg(forme)
  retournement <- match.arg(retournement)
  cartes <- construire_jeu(k)
  n <- length(cartes)
  if (length(images) < n) stop("Il faut ", n, " images, vous en avez ", length(images), ".")
  page <- c(210, 297); bord <- 8; ecart <- 4
  h <- .hauteur(forme, taille)
  nc <- floor((page[1] - 2 * bord + ecart) / (taille + ecart))
  nl <- floor((page[2] - 2 * bord + ecart) / (h + ecart))
  if (nc < 1 || nl < 1) stop("Carte trop grande pour une page A4.")
  
  set.seed(graine)
  imgs <- lapply(images[seq_len(n)], .lire)
  img_dos <- .lire(dos, px = 900)
  
  grDevices::pdf(fichier, width = page[1] / 25.4, height = page[2] / 25.4)
  on.exit(grDevices::dev.off())
  i <- seq_len(n) - 1
  col <- i %% nc
  lig <- (i %/% nc) %% nl
  x <- page[1] / 2 + (col - (nc - 1) / 2) * (taille + ecart)
  y <- page[2] / 2 - (lig - (nl - 1) / 2) * (h + ecart)
  mm <- function(v) grid::unit(v, "mm")
  
  premiere <- TRUE
  for (lot in split(seq_len(n), i %/% (nc * nl))) {
    if (!premiere) grid::grid.newpage()
    premiere <- FALSE
    for (j in lot) {
      grid::pushViewport(.fenetre(mm(x[j]), mm(y[j]), mm(taille), taille))
      .recto(imgs, cartes[[j]], forme, taille, tailles, facteurs, ecart, marge)
      grid::popViewport()
    }
    grid::grid.newpage()
    for (j in lot) {
      # Bord long : miroir horizontal. Bord court : miroir vertical + rotation 180°.
      long <- retournement == "long"
      xv <- if (long) page[1] - x[j] else x[j]
      yv <- if (long) y[j] else page[2] - y[j]
      grid::pushViewport(.fenetre(mm(xv), mm(yv), mm(taille), taille,
                                  angle = if (long) 0 else 180))
      .verso(img_dos, forme, taille)
      grid::popViewport()
    }
  }
  invisible(fichier)
}