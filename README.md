# LetsPairImages

Créez, avec vos propres images, des jeux de cartes dans lesquels deux cartes
quelconques partagent exactement une image.

## Installation et utilisation

    install.packages(c("shiny", "magick", "testthat", "devtools"))
    devtools::install("chemin/vers/pairimage")
    pairimage::lancer_app()   # ou menu Addins de RStudio

Impression : A4, échelle 100 %, recto-verso avec le même retournement que celui
choisi dans l'application.

## Contribution d'une IA

La première version du code et des métadonnées a été rédigée par Claude
Sonnet 5.6 (Anthropic), en décembre 2026, à partir du cahier des charges de
l'auteur. Ce code a été livré sans avoir été exécuté. L'auteur assume la
responsabilité du package.

État de la relecture et des tests par l'auteur : à compléter.

## Marques et droits sur les images

LetsPairImages est un projet indépendant, sans lien avec Asmodee ou Zygomatic, et
non approuvé par eux. Dobble et Spot it! sont des marques du groupe Asmodee.
Le package ne contient aucun visuel de ces jeux.

Vous êtes responsable des droits sur les images que vous fournissez, en
particulier avant de diffuser ou de vendre un jeu.

## Licence

GPL-3 (voir LICENSE.md). Elle couvre le code, pas les images des utilisateurs.
