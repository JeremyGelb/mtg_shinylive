# ============================================================
# Planches de cartes MTG : application Shiny (compatible shinylive)
#
# Tout s'execute dans le navigateur (R via WebAssembly) : aucun fichier
# n'est envoye a un serveur. Le navigateur n'ayant pas acces aux dossiers
# locaux par chemin, les "chemins" du script sont remplaces par :
#   - dossier d'images  -> televersement des fichiers images
#   - dossier de sortie -> archive ZIP a telecharger (contenant un dossier
#                          portant le nom choisi, avec page_1.pdf, ...)
# ============================================================

# Les paquets sont listes explicitement pour que shinylive les detecte.
library(shiny)
library(magick)
library(grid)
library(zip)

# Par defaut Shiny refuse les fichiers > 5 Mo : insuffisant pour des
# scans de cartes haute resolution.
options(shiny.maxRequestSize = 200 * 1024^2)

source("cartes_core.R", local = TRUE)

# Contournement du bogue Chromium 468227 : sous shinylive, l'attribut HTML
# `download` que shiny::downloadButton() ajoute fait echouer (ou mal nommer)
# le telechargement dans Chrome/Edge. On le retire. Sans effet sur Firefox.
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

ui <- fluidPage(
  titlePanel("Planches de cartes MTG — grille 3×3, format Letter"),

  sidebarLayout(
    sidebarPanel(
      width = 4,

      fileInput(
        "images",
        "Images des cartes (sélectionnez tous les fichiers du dossier)",
        multiple    = TRUE,
        accept      = c(".png", ".jpg", ".jpeg", ".tif", ".tiff", ".bmp", ".webp"),
        buttonLabel = "Parcourir…",
        placeholder = "Aucun fichier sélectionné"
      ),

      textInput(
        "nom_sortie",
        "Nom du dossier de sortie (livré dans une archive ZIP)",
        value = "cartes_mtg"
      ),

      textInput(
        "pattern_sans_bleed",
        "Motif identifiant les cartes sans bleed",
        value = "no_bleed"
      ),
      helpText(
        "Les images dont le nom contient ce motif (ex. : ",
        tags$code("island_no_bleed.png"),
        ") ne seront pas recadrées."
      ),

      actionButton("generer", "Générer les PDF", class = "btn-primary"),

      tags$hr(),

      actionButton("toggle_avance", "Paramètres avancés"),

      # Le compteur de clics de l'action button sert d'interrupteur :
      # impair = panneau visible, pair (ou 0) = panneau masque.
      conditionalPanel(
        condition = "input.toggle_avance % 2 == 1",
        wellPanel(
          style = "margin-top: 10px;",

          h5("Retrait du bleed"),
          checkboxInput(
            "retirer_bleed",
            "Retirer le bleed (sauf images portant le motif ci-dessus)",
            value = TRUE
          ),
          numericInput("bleed_in", "Épaisseur du bleed (pouces)", value = 0.125, min = 0, step = 0.005),

          h5("Coins"),
          checkboxInput("arrondir_coins", "Arrondir les coins (transparents)", value = TRUE),
          numericInput("rayon_coin_mm", "Rayon des coins (mm)", value = 2.5, min = 0, step = 0.1),

          h5("Ordre des cartes"),
          checkboxInput(
            "optimiser_bordures",
            "Regrouper les bordures de couleur similaire (tranche longue)",
            value = TRUE
          ),
          numericInput(
            "epaisseur_echantillon",
            "Épaisseur d'échantillonnage des bordures (% de la largeur)",
            value = 4, min = 1, max = 20, step = 0.5
          ),
          numericInput("nb_departs", "Points de départ testés (optimisation)", value = 10, min = 1, max = 50, step = 1),

          h5("Mise en page"),
          numericInput("largeur_carte_in", "Largeur d'une carte (po)", value = 2.5, min = 0.5, step = 0.1),
          numericInput("hauteur_carte_in", "Hauteur d'une carte (po)", value = 3.5, min = 0.5, step = 0.1),
          numericInput("colonnes", "Colonnes", value = 3, min = 1, step = 1),
          numericInput("lignes", "Lignes", value = 3, min = 1, step = 1),
          numericInput("page_largeur_in", "Largeur de la page (po)", value = 8.5, min = 1, step = 0.1),
          numericInput("page_hauteur_in", "Hauteur de la page (po)", value = 11, min = 1, step = 0.1),
          textInput("couleur_traits", "Couleur des traits de découpe", value = "grey80"),
          textInput("prefixe_fichier", "Préfixe des fichiers PDF", value = "page")
        )
      )
    ),

    mainPanel(
      width = 8,
      uiOutput("zone_telechargement"),
      uiOutput("bloc_journal"),
      uiOutput("bloc_ordre")
    )
  )
)

server <- function(input, output, session) {

  rv <- reactiveValues(zip = NULL, journal = NULL, ordre = NULL)

  observeEvent(input$generer, {
    rv$zip <- NULL
    rv$ordre <- NULL
    rv$journal <- NULL

    if (is.null(input$images) || nrow(input$images) == 0) {
      showNotification("Sélectionnez d'abord les images des cartes.", type = "error")
      return()
    }

    # ---- Validation des paramètres numériques ----
    dims <- c(
      input$largeur_carte_in, input$hauteur_carte_in, input$colonnes,
      input$lignes, input$page_largeur_in, input$page_hauteur_in
    )
    autres <- c(
      input$bleed_in, input$rayon_coin_mm, input$epaisseur_echantillon, input$nb_departs
    )
    if (anyNA(dims) || any(dims <= 0) || anyNA(autres) || any(autres < 0)) {
      showNotification(
        "Un paramètre avancé est vide ou invalide (les dimensions doivent être > 0).",
        type = "error"
      )
      return()
    }

    # ---- Dossier de sortie (nettoyé pour être un nom de dossier valide) ----
    nom_dossier <- gsub("[^A-Za-z0-9_-]+", "_", trimws(input$nom_sortie))
    if (!nzchar(nom_dossier)) nom_dossier <- "cartes_mtg"

    parent         <- tempfile("sortie_")
    dossier_sortie <- file.path(parent, nom_dossier)

    journal <- character(0)

    resultat <- tryCatch(
      withProgress(message = "Génération des planches…", value = 0, {
        creer_pdf_cartes(
          chemins                 = input$images$datapath,
          noms                    = input$images$name,
          dossier_sortie          = dossier_sortie,
          prefixe_fichier         = if (nzchar(input$prefixe_fichier)) input$prefixe_fichier else "page",
          largeur_carte_in        = input$largeur_carte_in,
          hauteur_carte_in        = input$hauteur_carte_in,
          colonnes                = as.integer(input$colonnes),
          lignes                  = as.integer(input$lignes),
          page_largeur_in         = input$page_largeur_in,
          page_hauteur_in         = input$page_hauteur_in,
          couleur_traits          = input$couleur_traits,
          retirer_bleed           = isTRUE(input$retirer_bleed),
          bleed_in                = input$bleed_in,
          pattern_sans_bleed      = input$pattern_sans_bleed,
          arrondir_coins          = isTRUE(input$arrondir_coins),
          rayon_coin_mm           = input$rayon_coin_mm,
          optimiser_bordures      = isTRUE(input$optimiser_bordures),
          epaisseur_echantillon   = input$epaisseur_echantillon / 100,
          nb_departs_optimisation = as.integer(input$nb_departs),
          progression = function(fraction, detail = "") {
            setProgress(value = min(1, fraction), detail = detail)
          },
          journal = function(texte) {
            journal <<- c(journal, texte)
          }
        )
      }),
      error = function(e) {
        journal <<- c(journal, paste("ERREUR :", conditionMessage(e)))
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      }
    )

    rv$journal <- paste(journal, collapse = "\n")
    if (is.null(resultat)) return()

    # ---- Archive ZIP : <nom_dossier>/page_1.pdf, page_2.pdf, ... ----
    fichier_zip <- file.path(tempdir(), paste0(nom_dossier, ".zip"))
    if (file.exists(fichier_zip)) file.remove(fichier_zip)

    zip::zipr(zipfile = fichier_zip, files = nom_dossier, root = parent)

    rv$zip   <- fichier_zip
    rv$ordre <- resultat$ordre
  })

  output$zone_telechargement <- renderUI({
    req(rv$zip)
    tagList(
      downloadButton("telecharger", paste0("Télécharger ", basename(rv$zip)), class = "btn-success"),
      br(), br()
    )
  })

  output$telecharger <- downloadHandler(
    filename = function() basename(rv$zip),
    content  = function(file) {
      file.copy(rv$zip, file, overwrite = TRUE)
    },
    contentType = "application/zip"
  )

  output$bloc_journal <- renderUI({
    req(rv$journal)
    tagList(h4("Journal"), verbatimTextOutput("journal"))
  })
  output$journal <- renderText(rv$journal)

  output$bloc_ordre <- renderUI({
    req(rv$ordre)
    tagList(h4("Ordre des cartes"), tableOutput("ordre"))
  })
  output$ordre <- renderTable(rv$ordre)
}

shinyApp(ui, server)
