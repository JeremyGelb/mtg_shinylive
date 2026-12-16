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

# ---- Telechargement par morceaux ----------------------------------------
# shiny::downloadHandler() relit le fichier ENTIER en memoire R avant de
# l'envoyer, puis, sous shinylive, le fait transiter par le service worker du
# navigateur. Sur des archives de plusieurs centaines de Mo, cela sature la
# memoire et la session R s'effondre (d'ou des erreurs 404 sur tous les liens).
#
# A la place : R envoie l'archive par petits morceaux (messages personnalises
# Shiny) et ce code JavaScript les reassemble en Blob puis declenche lui-meme
# le telechargement. R ne garde jamais plus d'un morceau en memoire.
js_telechargement <- "
(function () {
  var transferts = {};

  function statut(texte) {
    var el = document.getElementById('statut_dl');
    if (el) { el.textContent = texte; }
  }

  Shiny.addCustomMessageHandler('dl_debut', function (m) {
    transferts[m.id] = {
      nom: m.nom, n: m.n, parts: new Array(m.n), recus: 0,
      mime: m.mime || 'application/octet-stream'
    };
    statut('Réception de ' + m.nom + ' : 0 / ' + m.n);
  });

  Shiny.addCustomMessageHandler('dl_bloc', function (m) {
    var t = transferts[m.id];
    if (!t) { return; }
    var bin = atob(m.data);
    var octets = new Uint8Array(bin.length);
    for (var j = 0; j < bin.length; j++) { octets[j] = bin.charCodeAt(j); }
    t.parts[m.i - 1] = octets;
    t.recus += 1;
    statut('Réception de ' + t.nom + ' : ' + t.recus + ' / ' + t.n);
  });

  Shiny.addCustomMessageHandler('dl_fin', function (m) {
    var t = transferts[m.id];
    if (!t) { return; }
    if (t.recus !== t.n) {
      statut('Erreur : transfert incomplet (' + t.recus + ' / ' + t.n + ' blocs reçus).');
      delete transferts[m.id];
      return;
    }
    var blob = new Blob(t.parts, { type: t.mime });
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = t.nom;
    document.body.appendChild(a);
    a.click();
    document.body.removeChild(a);
    setTimeout(function () { URL.revokeObjectURL(url); }, 60000);
    statut(t.nom + ' : téléchargement lancé.');
    var id = m.id;
    delete transferts[m.id];

    // Accuse de reception : R envoie alors le fichier suivant de la file
    // d'attente (mode PDF individuels). Le delai espace les telechargements,
    // ce qui reduit le risque de blocage par le navigateur, et evite
    // d'accumuler tous les fichiers en memoire cote navigateur.
    setTimeout(function () {
      Shiny.setInputValue('dl_ack', { id: id, nonce: Math.random() }, { priority: 'event' });
    }, 700);
  });
})();
"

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
  tags$head(tags$script(HTML(js_telechargement))),

  titlePanel("Planches de cartes MTG — grille 3×3"),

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

      div(class = "help-block", style = "margin-top: -10px;", textOutput("resume_images")),

      infobulle(
        textInput(
          "nom_sortie",
          etiquette("Nom du dossier de sortie (archives ZIP)"),
          value = "cartes_mtg"
        ),
        paste(
          "Utilisé seulement avec le format « Archives ZIP » (réglable dans les paramètres avancés) :",
          "nom du dossier contenu dans l'archive, et du fichier ZIP. En mode « PDF par page »,",
          "les fichiers téléchargés s'appellent page_1.pdf, page_2.pdf…"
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
        selectInput(
          "format_page",
          etiquette("Format de la page"),
          # Liste construite depuis le registre FORMATS_PAGE (cartes_core.R) :
          # un format ajoute la-bas apparait ici automatiquement.
          choices = c(
            setNames(
              names(FORMATS_PAGE),
              vapply(FORMATS_PAGE, function(f) f$label, character(1))
            ),
            "Personnalisé (en pouces)" = "personnalise"
          ),
          selected = "letter"
        ),
        paste0(
          "Format du papier d'impression, en portrait. Formats disponibles : ",
          paste(vapply(FORMATS_PAGE, function(f) f$label, character(1)), collapse = " ; "),
          ". Choisissez « Personnalisé » pour saisir vos propres dimensions."
        )
      ),
      conditionalPanel(
        condition = "input.format_page == 'personnalise'",
        infobulle(
          numericInput(
            "page_largeur_in",
            etiquette("Largeur de la page (po)"),
            value = 8.5, min = 1, step = 0.1
          ),
          "Largeur de la page, en pouces (utilisée seulement avec le format personnalisé)."
        ),
        infobulle(
          numericInput(
            "page_hauteur_in",
            etiquette("Hauteur de la page (po)"),
            value = 11, min = 1, step = 0.1
          ),
          "Hauteur de la page, en pouces (utilisée seulement avec le format personnalisé)."
        )
      ),

      infobulle(
        selectInput(
          "resolution_export",
          etiquette("Résolution d'export des images"),
          # Liste construite depuis le registre RESOLUTIONS_EXPORT (cartes_core.R) :
          # une option ajoutee la-bas apparait ici automatiquement.
          choices = setNames(
            names(RESOLUTIONS_EXPORT),
            vapply(RESOLUTIONS_EXPORT, function(r) r$label, character(1))
          ),
          selected = RESOLUTION_PAR_DEFAUT
        ),
        paste(
          "Plafond de résolution des images dans les PDF. Les images plus définies sont réduites",
          "à ce plafond ; une image déjà moins définie n'est jamais agrandie. Plus la résolution",
          "est élevée, plus les PDF sont lourds et plus le traitement consomme de mémoire :",
          "à titre indicatif, une carte pèse environ 6 Mo dans le PDF à 600 dpi, environ 14 Mo",
          "à 900 dpi (d'après des images de 2980 × 4160 px). À 600 dpi, une carte de 2,5 po fait",
          "environ 1500 × 2100 px, déjà au-delà de ce que la plupart des imprimantes restituent.",
          "Pour de gros lots, préférez 600 dpi ou moins."
        )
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

          h5("Livraison"),
          infobulle(
            radioButtons(
              "mode_livraison",
              etiquette("Format de téléchargement"),
              choices = c(
                "Un fichier PDF par page" = "pdf",
                "Archives ZIP" = "zip"
              ),
              selected = "pdf"
            ),
            paste(
              "PDF par page : un seul bouton télécharge chaque page comme un fichier PDF distinct.",
              "Selon le navigateur, une autorisation « télécharger plusieurs fichiers » peut être",
              "demandée : acceptez-la. Si des pages manquent, utilisez plutôt les archives ZIP."
            )
          ),

          h5("Gros volumes (mémoire)"),
          infobulle(
            numericInput(
              "taille_archive_mo",
              etiquette("Taille maximale par archive ZIP (Mo)"),
              value = 150, min = 20, step = 50
            ),
            paste(
              "Si le résultat dépasse cette taille, il est découpé en plusieurs archives",
              "(partie1, partie2…) à télécharger séparément. Des archives plus petites sont",
              "plus fiables à télécharger dans le navigateur. Une page de 9 cartes pèse",
              "environ 55 Mo à 600 dpi : une page ne peut pas être coupée en deux."
            )
          ),
          infobulle(
            checkboxInput(
              "liberer_sources",
              etiquette("Libérer les images sources après traitement"),
              value = FALSE
            ),
            paste(
              "Supprime chaque image de la mémoire du navigateur une fois traitée, ce qui libère",
              "de la place pour les PDF. À activer pour de très gros volumes. Attention : il faudra",
              "resélectionner les images pour relancer un traitement."
            )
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
          "imprimer (grille 3×3, format de page au choix, traits de découpe, coins arrondis), sans que",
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
      div(id = "statut_dl", class = "help-block"),
      uiOutput("bloc_journal"),
      uiOutput("bloc_ordre")
    )
  )
)

server <- function(input, output, session) {

  # Nombre maximal d'archives (un gestionnaire de telechargement par archive
  # doit etre declare a l'avance ; 60 archives de 300 Mo = 18 Go, largement
  # au-dela de ce que le navigateur peut traiter).
  MAX_ARCHIVES <- 60

  rv <- reactiveValues(
    zips = NULL, pdfs = NULL, dossier_pdf = NULL,
    journal = NULL, ordre = NULL
  )

  # File d'attente d'envoi des PDF individuels (un fichier a la fois).
  file_envoi  <- reactiveVal(character(0))
  total_envoi <- reactiveVal(0L)

  # Resume de la selection : utile pour estimer le volume avant de lancer.
  output$resume_images <- renderText({
    req(input$images)
    sprintf(
      "%d fichier(s) sélectionné(s), %.0f Mo au total.",
      nrow(input$images), sum(input$images$size) / 1024^2
    )
  })

  observeEvent(input$generer, {

    # Libere la memoire des resultats d'une generation precedente
    # (archives ZIP et/ou PDF individuels).
    if (!is.null(rv$zips)) unlink(rv$zips)
    if (!is.null(rv$dossier_pdf)) unlink(rv$dossier_pdf, recursive = TRUE)
    file_envoi(character(0))
    rv$zips <- NULL
    rv$pdfs <- NULL
    rv$dossier_pdf <- NULL
    rv$ordre <- NULL
    rv$journal <- NULL

    if (is.null(input$images) || nrow(input$images) == 0) {
      showNotification("Sélectionnez d'abord les images des cartes.", type = "error")
      return()
    }

    # Si "libérer les sources" etait actif, les fichiers ont ete supprimes.
    if (!all(file.exists(input$images$datapath))) {
      showNotification(
        paste(
          "Les images sources ont été libérées après le dernier traitement :",
          "sélectionnez-les à nouveau pour relancer."
        ),
        type = "warning", duration = 10
      )
      return()
    }

    # ---- Dimensions de la page (format predefini ou personnalise) ----
    page <- dimensions_page(
      input$format_page, input$page_largeur_in, input$page_hauteur_in
    )

    # ---- Validation des paramètres numériques ----
    dims <- c(
      input$largeur_carte_in, input$hauteur_carte_in, input$colonnes,
      input$lignes, page, input$taille_archive_mo
    )
    autres <- c(
      input$bleed_in, input$rayon_coin_mm, input$epaisseur_echantillon,
      input$nb_departs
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
          page_largeur_in         = unname(page["largeur"]),
          page_hauteur_in         = unname(page["hauteur"]),
          couleur_traits          = input$couleur_traits,
          retirer_bleed           = isTRUE(input$retirer_bleed),
          bleed_in                = input$bleed_in,
          pattern_sans_bleed      = input$pattern_sans_bleed,
          arrondir_coins          = isTRUE(input$arrondir_coins),
          rayon_coin_mm           = input$rayon_coin_mm,
          optimiser_bordures      = isTRUE(input$optimiser_bordures),
          epaisseur_echantillon   = input$epaisseur_echantillon / 100,
          nb_departs_optimisation = as.integer(input$nb_departs),
          dpi_max                 = dpi_export(input$resolution_export),
          liberer_sources         = isTRUE(input$liberer_sources),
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

    if (is.null(resultat)) {
      unlink(parent, recursive = TRUE)  # ne pas garder des PDF partiels en memoire
      rv$journal <- paste(journal, collapse = "\n")
      return()
    }

    # ---- Mode "PDF par page" : on garde les PDF tels quels, pas de ZIP ----
    # (cela evite aussi la copie supplementaire qu'implique une archive.)
    if (identical(input$mode_livraison, "pdf")) {
      rv$pdfs        <- resultat$fichiers_pdf
      rv$dossier_pdf <- parent   # supprime au prochain "Generer"
      rv$ordre       <- resultat$ordre

      journal <- c(journal, sprintf(
        "%d PDF prêt(s) à télécharger (%.0f Mo au total).",
        length(rv$pdfs), sum(file.size(rv$pdfs)) / 1024^2
      ))
      rv$journal <- paste(journal, collapse = "\n")
      return()
    }

    # ---- Archives ZIP, decoupees par taille ----
    # Une archive unique de plusieurs Go devrait tenir en entier en memoire
    # (PDF + ZIP + copie pour le telechargement). En decoupant, on borne le
    # pic, et chaque PDF est supprime des qu'il est archive.
    pdfs    <- resultat$fichiers_pdf
    tailles <- file.size(pdfs)
    limite  <- input$taille_archive_mo * 1024^2

    groupe <- integer(length(pdfs))
    g <- 1L
    cumul <- 0
    for (k in seq_along(pdfs)) {
      if (cumul > 0 && cumul + tailles[k] > limite) {
        g <- g + 1L
        cumul <- 0
      }
      groupe[k] <- g
      cumul <- cumul + tailles[k]
    }
    n_archives <- max(groupe)

    if (n_archives > MAX_ARCHIVES) {
      journal <- c(journal, paste0(
        "ERREUR : ", n_archives, " archives nécessaires (maximum ", MAX_ARCHIVES,
        "). Augmentez la taille maximale par archive ou réduisez la résolution."
      ))
      showNotification("Trop d'archives : augmentez la taille maximale par archive.", type = "error")
      unlink(parent, recursive = TRUE)
      rv$journal <- paste(journal, collapse = "\n")
      return()
    }

    zips <- character(n_archives)
    for (g in seq_len(n_archives)) {
      pdfs_g <- pdfs[groupe == g]

      nom_zip <- if (n_archives == 1) {
        paste0(nom_dossier, ".zip")
      } else {
        sprintf("%s_partie%d.zip", nom_dossier, g)
      }
      fichier_zip <- file.path(tempdir(), nom_zip)
      if (file.exists(fichier_zip)) file.remove(fichier_zip)

      # Les PDF contiennent deja des images compressees : un niveau de
      # compression eleve ne gagnerait presque rien et coute du temps.
      zip::zipr(
        zipfile = fichier_zip,
        files = file.path(nom_dossier, basename(pdfs_g)),
        root = parent,
        compression_level = 1
      )

      unlink(pdfs_g)          # le PDF est archive : on libere sa place
      zips[g] <- fichier_zip
      invisible(gc())
    }
    unlink(parent, recursive = TRUE)

    journal <- c(journal, paste0(
      n_archives, " archive(s) ZIP prête(s) (",
      sprintf("%.0f", sum(file.size(zips)) / 1024^2), " Mo au total)."
    ))

    rv$journal <- paste(journal, collapse = "\n")
    rv$zips    <- zips
    rv$ordre   <- resultat$ordre
  })

  # Envoie un fichier au navigateur par morceaux de 1,5 Mo (voir le script
  # js_telechargement en haut de ce fichier). Seul un morceau est lu en
  # memoire a la fois, contrairement a downloadHandler().
  envoyer_fichier <- function(chemin, nom, id, mime = "application/zip",
                              avance = function(n) NULL) {
    taille_bloc <- 3 * 512 * 1024   # 1,5 Mo (multiple de 3 : base64 propre)
    n <- ceiling(file.size(chemin) / taille_bloc)

    session$sendCustomMessage("dl_debut", list(id = id, nom = nom, n = n, mime = mime))

    con <- file(chemin, open = "rb")
    on.exit(close(con), add = TRUE)

    for (i in seq_len(n)) {
      brut <- readBin(con, what = "raw", n = taille_bloc)
      session$sendCustomMessage(
        "dl_bloc",
        list(id = id, i = i, data = jsonlite::base64_enc(brut))
      )
      avance(n)
    }

    session$sendCustomMessage("dl_fin", list(id = id))
    invisible(n)
  }

  # Un bouton par archive : le clic declenche l'envoi par morceaux.
  lapply(seq_len(MAX_ARCHIVES), function(k) {
    observeEvent(input[[paste0("telecharger_", k)]], {
      req(rv$zips, k <= length(rv$zips))
      chemin <- rv$zips[k]
      nom    <- basename(chemin)

      withProgress(message = paste0("Envoi de ", nom, " au navigateur…"), value = 0, {
        envoyer_fichier(chemin, nom, k, avance = function(n) incProgress(1 / n))
      })
    })
  })

  # ---- Mode "PDF par page" : un seul bouton, envoi sequentiel ----
  # Le bouton remplit une file d'attente et envoie le premier PDF. A chaque
  # fichier recu et declenche, le navigateur renvoie un accuse de reception
  # (input$dl_ack) qui provoque l'envoi du suivant. Un seul PDF transite donc
  # a la fois, et les telechargements sont espaces.
  envoyer_suivant <- function() {
    restants <- file_envoi()
    if (length(restants) == 0) return(invisible(FALSE))

    chemin <- restants[1]
    file_envoi(restants[-1])

    total <- total_envoi()
    rang  <- total - length(restants) + 1L
    nom   <- basename(chemin)

    withProgress(
      message = sprintf("Envoi de %s (%d/%d)…", nom, rang, total),
      value = 0,
      {
        envoyer_fichier(
          chemin, nom, id = rang, mime = "application/pdf",
          avance = function(n) incProgress(1 / n)
        )
      }
    )
    invisible(TRUE)
  }

  observeEvent(input$telecharger_pdf, {
    req(rv$pdfs, all(file.exists(rv$pdfs)))
    file_envoi(rv$pdfs)
    total_envoi(length(rv$pdfs))
    envoyer_suivant()
  })

  # Accuse de reception du navigateur : envoyer le fichier suivant s'il en reste.
  # (Sans effet en mode ZIP : la file d'attente est alors vide.)
  observeEvent(input$dl_ack, {
    if (length(file_envoi()) > 0) envoyer_suivant()
  })

  output$zone_telechargement <- renderUI({
    if (!is.null(rv$pdfs)) {
      return(tagList(
        actionButton(
          "telecharger_pdf",
          sprintf("Télécharger les %d pages (PDF)", length(rv$pdfs)),
          class = "btn-success"
        ),
        helpText(
          "Chaque page est téléchargée comme un fichier PDF distinct. Si votre",
          "navigateur demande l'autorisation de télécharger plusieurs fichiers,",
          "acceptez. Si des pages manquent, choisissez « Archives ZIP » dans les",
          "paramètres avancés."
        ),
        br()
      ))
    }

    req(rv$zips)
    boutons <- lapply(seq_along(rv$zips), function(k) {
      tags$div(
        style = "margin-bottom: 6px;",
        actionButton(
          paste0("telecharger_", k),
          paste0("Télécharger ", basename(rv$zips[k])),
          class = "btn-success"
        )
      )
    })
    tagList(boutons, br())
  })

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
