.ui <- function() {
  k <- c(3, 4, 5, 6, 8, 9, 10, 12)
  choix <- stats::setNames(k, sprintf("%d par carte (%d images, %d cartes)",
                                      k, k^2 - k + 1, k^2 - k + 1))
  types <- c(".png", ".jpg", ".jpeg")
  shiny::fluidPage(
    shiny::titlePanel("Créez votre jeu de cartes"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::radioButtons("forme", "Forme des cartes",
                            c("Ronde" = "ronde", "Hexagonale" = "hexagonale", "Carrée" = "carree")),
        shiny::selectInput("k", "Images par carte", choix, selected = 8),
        shiny::radioButtons("tailles", "Taille des images",
                            c("Aléatoire" = "aleatoire", "Trois tailles" = "trois", "Identiques" = "uniforme")),
        shiny::sliderInput("ecart", "Espace entre les images (mm)", 0, 5, 1, step = 0.5),
        shiny::sliderInput("marge", "Marge au bord (mm)", 0, 10, 2, step = 0.5),
        shiny::fileInput("images", "Vos images", multiple = TRUE, accept = types,
                         buttonLabel = "Choisir", placeholder = "PNG ou JPG"),
        shiny::textOutput("compte"),
        shiny::fileInput("dos", "Dos des cartes", accept = types,
                         buttonLabel = "Choisir", placeholder = "Une image"),
        shiny::sliderInput("taille", "Taille (mm)", 55, 130, 85),
        shiny::radioButtons("retournement", "Impression recto-verso",
                            c("Retourner sur le bord long" = "long", "Retourner sur le bord court" = "court")),
        shiny::numericInput("graine", "Disposition (changez pour mélanger)", 1),
        shiny::downloadButton("pdf", "Télécharger le PDF")
      ),
      shiny::mainPanel(shiny::plotOutput("apercu", height = "420px"))
    )
  )
}

.serveur <- function(input, output, session) {
  nb <- shiny::reactive({ k <- as.numeric(input$k); k^2 - k + 1 })
  output$compte <- shiny::renderText({
    n <- NROW(input$images)
    if (n < nb()) sprintf("%d image(s) sur %d : ajoutez-en %d (sélection multiple en une fois).", n, nb(), nb() - n)
    else if (n > nb()) sprintf("Seules les %d premières images seront utilisées.", nb())
    else "Toutes les images sont là."
  })
  output$apercu <- shiny::renderPlot({
    shiny::validate(shiny::need(input$images, "Ajoutez des images pour voir un aperçu."))
    k <- as.numeric(input$k)
    set.seed(input$graine)
    ch <- utils::head(input$images$datapath, k)
    imgs <- lapply(ch, .lire, px = 300)
    une <- function(x, f) {
      grid::pushViewport(.fenetre(x, 0.5, grid::unit(0.46, "snpc"), input$taille))
      f()
      grid::popViewport()
    }
    grid::grid.newpage()
    une(0.25, function() .recto(imgs, seq_along(imgs), input$forme, input$taille, input$tailles,
                                ecart = input$ecart, marge = input$marge))
    if (!is.null(input$dos))
      une(0.75, function() .verso(.lire(input$dos$datapath), input$forme, input$taille, 0))
  })
  output$pdf <- shiny::downloadHandler(
    filename = "mon_jeu.pdf",
    content = function(file) {
      if (NROW(input$images) < nb() || is.null(input$dos)) {
        shiny::showNotification("Ajoutez toutes les images et le dos avant de télécharger.", type = "error")
        shiny::req(FALSE)
      }
      shiny::withProgress(message = "Création du PDF...",
                          creer_jeu(input$images$datapath, input$dos$datapath, file, input$forme,
                                    as.numeric(input$k), input$taille, input$retournement, input$graine, input$tailles,
                                    ecart = input$ecart, marge = input$marge))
    })
}

#' Lance l'application (aussi disponible dans le menu Addins de RStudio).
lancer_app <- function() {
  ancien <- options(shiny.maxRequestSize = 200 * 1024^2)
  on.exit(options(ancien))
  serveur <- function(input, output, session) {
    .serveur(input, output, session)
    session$onSessionEnded(function() shiny::stopApp())
  }
  shiny::runGadget(shiny::shinyApp(.ui(), serveur), viewer = shiny::browserViewer())
}