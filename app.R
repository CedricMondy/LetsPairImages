# Point d'entrée pour le déploiement web
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE))
  source(f, local = TRUE, encoding = "UTF-8")

options(shiny.maxRequestSize = 200 * 1024^2)
shiny::shinyApp(.ui(), .serveur)