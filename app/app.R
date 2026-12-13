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

# Infobulle affichee au survol de la souris : simple attribut HTML `title`
# pose sur un conteneur (natif au navigateur, aucune dependance).
infobulle <- function(element, texte) {
  tags$div(title = texte, element)
}

# Libelle suivi d'un petit "i" qui signale qu'une infobulle est disponible.
etiquette <- function(texte) {
  tagList(texte, tags$span(" ⓘ", style = "color: #6c757d; cursor: help;"))
}

ui <- fluidPage(
  titlePanel("Planches de cartes MTG — grille 3×3, format Letter"),

  sidebarLayout(
    sidebarPanel(
      width = 4,

      infobulle(
        fileInput(
          "images",
          etiquette("Images des cartes (sélectionnez tous les fichiers du dossier)"),
          multiple    = TRUE,
          accept      = c(".png", ".jpg", ".jpeg", ".tif", ".tiff", ".bmp", ".webp"),
          buttonLabel = "Parcourir…",
          placeholder = "Aucun fichier sélectionné"
        ),
        paste(
          "Sélectionnez toutes les images du dossier d'un coup (Ctrl+A, ou Cmd+A sur Mac,",
          "dans la fenêtre de sélection). Formats acceptés : PNG, JPG, TIFF, BMP, WebP.",
          "Les fichiers restent sur votre ordinateur."
        )
      ),

      infobulle(
        textInput(
          "nom_sortie",
          etiquette("Nom du dossier de sortie (livré dans une archive ZIP)"),
          value = "cartes_mtg"
        ),
        paste(
          "Nom du dossier qui contiendra les PDF (page_1.pdf, page_2.pdf…)",
          "dans l'archive ZIP que vous téléchargerez."
        )
      ),

      infobulle(
        textInput(
          "pattern_sans_bleed",
          etiquette("Motif identifiant les cartes sans bleed"),
          value = "no_bleed"
        ),
        paste(
          "Les images dont le nom de fichier contient ce texte (majuscules ignorées)",
          "ne sont pas recadrées. À utiliser pour les cartes qui n'ont pas de bleed."
        )
      ),
      helpText(
        "Exemple : ",
        tags$code("island_no_bleed.png"),
        " ne sera pas recadrée."
      ),

      infobulle(
        actionButton("generer", "Générer les PDF", class = "btn-primary"),
        "Lance le traitement des images et la création des planches PDF."
      ),

      tags$hr(),

      infobulle(
        actionButton("toggle_avance", "Paramètres avancés"),
        "Affiche ou masque les réglages détaillés. Les valeurs par défaut conviennent aux cartes Magic standard."
      ),

      # Le compteur de clics de l'action button sert d'interrupteur :
      # impair = panneau visible, pair (ou 0) = panneau masque.
      conditionalPanel(
        condition = "input.toggle_avance % 2 == 1",
        wellPanel(
          style = "margin-top: 10px;",

          h5("Retrait du bleed"),
          infobulle(
            checkboxInput(
              "retirer_bleed",
              etiquette("Retirer le bleed (sauf images portant le motif ci-dessus)"),
              value = TRUE
            ),
            paste(
              "Le bleed est une marge d'impression ajoutée autour de la carte (souvent 1/8 po).",
              "Si la case est cochée, elle est retirée de chaque image, sauf de celles dont le nom",
              "contient le motif indiqué plus haut."
            )
          ),
          infobulle(
            numericInput(
              "bleed_in",
              etiquette("Épaisseur du bleed (pouces)"),
              value = 0.125, min = 0, step = 0.005
            ),
            "Épaisseur du bleed à retirer sur chacun des 4 côtés, en pouces. Standard : 0,125 po (1/8 po)."
          ),

          h5("Coins"),
          infobulle(
            checkboxInput(
              "arrondir_coins",
              etiquette("Arrondir les coins (transparents)"),
              value = TRUE
            ),
            paste(
              "Rend les coins transparents pour reproduire la forme d'une vraie carte",
              "et faciliter la découpe, même si l'image d'origine a des coins carrés remplis."
            )
          ),
          infobulle(
            numericInput(
              "rayon_coin_mm",
              etiquette("Rayon des coins (mm)"),
              value = 2.5, min = 0, step = 0.1
            ),
            "Rayon des coins arrondis, en millimètres. Standard d'une carte Magic : 2,5 mm."
          ),

          h5("Ordre des cartes"),
          infobulle(
            checkboxInput(
              "optimiser_bordures",
              etiquette("Regrouper les bordures de couleur similaire (tranche longue)"),
              value = TRUE
            ),
            paste(
              "Réordonne les cartes pour que les voisines de gauche à droite aient des bordures",
              "de couleur proche, ce qui rend la découpe plus facile. Seule la tranche longue",
              "(3,5 po) est optimisée pour l'instant."
            )
          ),
          infobulle(
            numericInput(
              "epaisseur_echantillon",
              etiquette("Épaisseur d'échantillonnage des bordures (% de la largeur)"),
              value = 4, min = 1, max = 20, step = 0.5
            ),
            paste(
              "Largeur de la bande, sur les bords gauche et droit de chaque carte, dont on mesure",
              "la couleur moyenne (en % de la largeur de l'image). Plus la valeur est petite,",
              "plus on mesure près du bord."
            )
          ),
          infobulle(
            numericInput(
              "nb_departs",
              etiquette("Points de départ testés (optimisation)"),
              value = 10, min = 1, max = 50, step = 1
            ),
            paste(
              "Nombre d'essais de l'algorithme d'ordonnancement depuis des cartes de départ différentes ;",
              "le meilleur résultat est conservé. Plus c'est élevé, meilleur est le résultat potentiel,",
              "mais plus le calcul est long."
            )
          ),

          h5("Mise en page"),
          infobulle(
            numericInput(
              "largeur_carte_in",
              etiquette("Largeur d'une carte (po)"),
              value = 2.5, min = 0.5, step = 0.1
            ),
            "Largeur d'une carte imprimée, en pouces. Standard Magic : 2,5 po (63 mm)."
          ),
          infobulle(
            numericInput(
              "hauteur_carte_in",
              etiquette("Hauteur d'une carte (po)"),
              value = 3.5, min = 0.5, step = 0.1
            ),
            "Hauteur d'une carte imprimée, en pouces. Standard Magic : 3,5 po (88 mm)."
          ),
          infobulle(
            numericInput("colonnes", etiquette("Colonnes"), value = 3, min = 1, step = 1),
            "Nombre de cartes par rangée sur chaque page."
          ),
          infobulle(
            numericInput("lignes", etiquette("Lignes"), value = 3, min = 1, step = 1),
            "Nombre de rangées de cartes sur chaque page. Avec 3 colonnes et 3 lignes : 9 cartes par page."
          ),
          infobulle(
            numericInput(
              "page_largeur_in",
              etiquette("Largeur de la page (po)"),
              value = 8.5, min = 1, step = 0.1
            ),
            "Largeur de la page, en pouces. Format Letter : 8,5 po."
          ),
          infobulle(
            numericInput(
              "page_hauteur_in",
              etiquette("Hauteur de la page (po)"),
              value = 11, min = 1, step = 0.1
            ),
            "Hauteur de la page, en pouces. Format Letter : 11 po."
          ),
          infobulle(
            textInput(
              "couleur_traits",
              etiquette("Couleur des traits de découpe"),
              value = "grey80"
            ),
            paste(
              "Couleur des traits pointillés de découpe : un nom de couleur R (ex. grey80, red)",
              "ou un code hexadécimal (ex. #CCCCCC)."
            )
          ),
          infobulle(
            textInput(
              "prefixe_fichier",
              etiquette("Préfixe des fichiers PDF"),
              value = "page"
            ),
            "Début du nom des fichiers générés : « page » donne page_1.pdf, page_2.pdf, etc."
          )
        )
      )
    ),

    mainPanel(
      width = 8,

      div(
        class = "alert alert-info",
        h4(style = "margin-top: 0;", "À quoi sert cette application ?"),
        p(
          "Elle assemble des images de cartes en haute résolution en planches PDF prêtes à",
          "imprimer (grille 3×3, format Letter, traits de découpe, coins arrondis), sans que",
          "vous ayez à vous soucier des bleeding edges : la marge d'impression en trop est",
          "retirée automatiquement."
        ),
        p(
          style = "margin-bottom: 0;",
          tags$em("Astuce : survolez un paramètre avec la souris pour voir son explication.")
        )
      ),

      div(
        class = "alert alert-success",
        strong("Vos images restent sur votre ordinateur. "),
        "Le traitement s'effectue entièrement dans votre navigateur : aucun fichier n'est",
        "envoyé à un serveur. Au chargement, la page télécharge seulement les outils dont elle",
        "a besoin ; vos images et vos PDF, eux, ne sont envoyés nulle part."
      ),

      div(
        class = "alert alert-warning",
        strong("Rappel sur les proxys. "),
        "Un proxy doit toujours rester clairement distinct d'une vraie carte et ne doit",
        "jamais être vendu : il est destiné à un usage personnel (tester un deck, jouer entre",
        "amis). L'application n'ajoute aucune marque particulière, c'est donc à vous de veiller",
        "à ce que vos proxys restent reconnaissables comme tels."
      ),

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
