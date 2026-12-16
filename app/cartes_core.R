# ============================================================
# cartes_core.R
# Logique de traitement des cartes MTG (sans interface Shiny).
#
# Pipeline par image : retrait du bleed -> coins arrondis -> placement
# sur une grille 3x3 (format de page au choix, voir FORMATS_PAGE) avec traits
# de decoupe, un PDF par page.
# Option : reordonner les cartes pour que les voisins gauche/droite
# (tranche longue) aient des bordures de couleur similaire.
#
# Differences avec la version "script" :
#   - plus de chemin de dossier : la fonction recoit des chemins de
#     fichiers (datapath des fichiers televerses) ET leurs noms d'origine
#     (necessaires pour le motif "no_bleed", car datapath est anonyme) ;
#   - les messages passent par des callbacks (journal, progression) ;
#   - uniquement le peripherique pdf() de base (les peripheriques Cairo
#     plantent sous webR une fois magick charge).
# ============================================================

library(magick)
library(grid)

# ---- Formats de page --------------------------------------------------------
# Pour AJOUTER un format : ajouter une ligne dans FORMATS_PAGE (sans oublier la
# virgule apres l'entree precedente). Il apparait alors automatiquement dans la
# liste deroulante de l'application, avec son libelle dans l'infobulle.
#
#   nouveau_format(libelle, largeur, hauteur, unite)   unite : "mm" ou "in"
#
# Les dimensions sont ensuite converties en pouces, unite utilisee par le moteur.
# Orientation portrait : largeur < hauteur. La grille de cartes doit tenir dans
# la page (le moteur le verifie et signale une erreur claire sinon).
nouveau_format <- function(label, largeur, hauteur, unite = c("mm", "in")) {
  unite <- match.arg(unite)
  facteur <- if (unite == "mm") 1 / 25.4 else 1
  list(label = label, largeur_in = largeur * facteur, hauteur_in = hauteur * facteur)
}

FORMATS_PAGE <- list(
  letter = nouveau_format("Letter (8,5 × 11 po)", 8.5, 11, "in"),
  a4     = nouveau_format("A4 (210 × 297 mm)", 210, 297, "mm")
  # Exemples de formats a ajouter (decommenter, avec une virgule apres a4) :
  # , legal   = nouveau_format("Legal (8,5 × 14 po)", 8.5, 14, "in")
  # , tabloid = nouveau_format("Tabloid (11 × 17 po)", 11, 17, "in")
  # , a3      = nouveau_format("A3 (297 × 420 mm)", 297, 420, "mm")
)

# Dimensions (en pouces) d'un format du registre ; pour tout identifiant
# inconnu (ex. "personnalise"), renvoie les dimensions personnalisees fournies.
dimensions_page <- function(format, largeur_perso = NA_real_, hauteur_perso = NA_real_) {
  if (!is.null(format) && format %in% names(FORMATS_PAGE)) {
    f <- FORMATS_PAGE[[format]]
    c(largeur = f$largeur_in, hauteur = f$hauteur_in)
  } else {
    c(largeur = largeur_perso, hauteur = hauteur_perso)
  }
}

# ---- Resolutions d'export ---------------------------------------------------
# Plafond de resolution (dpi) applique aux images avant integration au PDF.
# Pour AJOUTER une option : ajouter une ligne ci-dessous (cle = texte entre
# guillemets, dpi = plafond ; dpi = 0 signifie "aucune reduction"). Elle apparait
# automatiquement dans la liste deroulante de l'application.
# Une image deja moins definie que le plafond n'est jamais agrandie.
# Les poids indiques sont des estimations tirees d'images de 2980 x 4160 px.
RESOLUTIONS_EXPORT <- list(
  "300"    = list(label = "300 dpi (léger, pour de très gros lots)", dpi = 300),
  "600"    = list(label = "600 dpi (recommandé)",                    dpi = 600),
  "900"    = list(label = "900 dpi (très haute qualité, plus lourd)", dpi = 900),
  original = list(label = "Résolution d'origine (aucune réduction)", dpi = 0)
)

RESOLUTION_PAR_DEFAUT <- "600"

# dpi correspondant a une cle du registre ; retombe sur la valeur par defaut
# si la cle est inconnue ou absente.
dpi_export <- function(cle) {
  if (is.null(cle) || !(cle %in% names(RESOLUTIONS_EXPORT))) cle <- RESOLUTION_PAR_DEFAUT
  RESOLUTIONS_EXPORT[[cle]]$dpi
}

creer_pdf_cartes <- function(
    chemins,
    noms                    = basename(chemins),
    dossier_sortie,
    prefixe_fichier         = "page",
    largeur_carte_in        = 2.5,
    hauteur_carte_in        = 3.5,
    colonnes                = 3,
    lignes                  = 3,
    page_largeur_in         = 8.5,
    page_hauteur_in         = 11,
    couleur_traits          = "grey80",
    retirer_bleed           = FALSE,
    bleed_in                = 1/8,
    pattern_sans_bleed      = "no_bleed",
    arrondir_coins          = TRUE,
    rayon_coin_mm           = 2.5,
    optimiser_bordures      = TRUE,
    epaisseur_echantillon   = 0.04,
    nb_departs_optimisation = 10,
    dpi_max                 = 600,   # plafond de resolution (dpi) ; 0 ou NA = resolution d'origine
    liberer_sources         = FALSE, # supprimer chaque fichier source apres son traitement (libere la memoire)
    progression             = function(fraction, detail = "") invisible(NULL),
    journal                 = function(texte) message(texte)
) {

  # ---- 0. Dossier de sortie ---------------------------------------------
  if (!dir.exists(dossier_sortie)) {
    dir.create(dossier_sortie, recursive = TRUE)
  }

  # ---- 1. Images valides, triees par nom --------------------------------
  extensions <- "\\.(png|jpe?g|tiff?|bmp|webp)$"
  garde <- grepl(extensions, noms, ignore.case = TRUE)
  chemins <- chemins[garde]
  noms    <- noms[garde]

  if (length(chemins) == 0) {
    stop("Aucune image valide (png, jpg, tiff, bmp, webp) parmi les fichiers fournis.")
  }

  # Tri "naturel" approximatif (1, 2, 10 plutot que 1, 10, 2)
  ord <- order(nchar(noms), noms)
  chemins <- chemins[ord]
  noms    <- noms[ord]

  journal(paste0(length(chemins), " image(s) valide(s)."))

  # ---- 2. Mise en page ---------------------------------------------------
  cartes_par_page <- colonnes * lignes
  grille_largeur  <- colonnes * largeur_carte_in
  grille_hauteur  <- lignes * hauteur_carte_in

  if (grille_largeur > page_largeur_in || grille_hauteur > page_hauteur_in) {
    stop(sprintf(
      "La grille de cartes (%.2f x %.2f po) depasse le format de page (%.2f x %.2f po).",
      grille_largeur, grille_hauteur, page_largeur_in, page_hauteur_in
    ))
  }

  marge_x <- (page_largeur_in - grille_largeur) / 2
  marge_y <- (page_hauteur_in - grille_hauteur) / 2

  # ---- 2bis. Bleed : decision par image ----------------------------------
  # Un motif vide ne doit pas exclure toutes les images (grepl("", x) est TRUE).
  est_sans_bleed <- function(nom) {
    nzchar(pattern_sans_bleed) &&
      grepl(pattern_sans_bleed, nom, ignore.case = TRUE, fixed = TRUE)
  }

  doit_retirer_bleed <- function(nom) {
    retirer_bleed && !est_sans_bleed(nom)
  }

  # Plafonne la resolution effective de l'image (en dpi) APRES lecture et
  # AVANT toute autre operation. C'est le levier principal sur la memoire :
  # le cout du decodage, du masque des coins, de as.raster() et la taille du
  # PDF evoluent tous avec le nombre de pixels. Une carte de 2.5 po a 1200 dpi
  # fait ~12 Mpx ; a 600 dpi, ~3 Mpx (4 fois moins). On ne sur-echantillonne
  # jamais : si l'image est deja sous le plafond, elle est laissee telle quelle.
  reduire_resolution <- function(img, avec_bleed) {
    if (is.null(dpi_max) || is.na(dpi_max) || dpi_max <= 0) return(img)

    info <- image_info(img)
    w <- info$width
    h <- info$height

    # Si l'image contient encore son bleed, elle couvre une surface plus grande.
    marge_in <- if (avec_bleed) 2 * bleed_in else 0
    dpi_actuel <- mean(c(w / (largeur_carte_in + marge_in), h / (hauteur_carte_in + marge_in)))

    if (dpi_actuel <= dpi_max) return(img)

    facteur <- dpi_max / dpi_actuel
    nouvelle_largeur <- max(1, round(w * facteur))
    nouvelle_hauteur <- max(1, round(h * facteur))

    image_resize(img, paste0(nouvelle_largeur, "x", nouvelle_hauteur, "!"))
  }

  retirer_bordure_bleed <- function(img, bleed_in) {
    info <- image_info(img)
    w <- info$width
    h <- info$height

    # L'image, bleed inclus, represente ces dimensions physiques :
    largeur_totale_in <- largeur_carte_in + 2 * bleed_in
    hauteur_totale_in <- hauteur_carte_in + 2 * bleed_in

    echelle_px_par_in <- mean(c(w / largeur_totale_in, h / hauteur_totale_in))
    bleed_px <- round(bleed_in * echelle_px_par_in)

    if (bleed_px <= 0) return(img)

    nouvelle_largeur <- w - 2 * bleed_px
    nouvelle_hauteur <- h - 2 * bleed_px

    image_crop(img, geometry_area(nouvelle_largeur, nouvelle_hauteur, bleed_px, bleed_px))
  }

  # ---- 2ter. Coins arrondis (masque alpha) -------------------------------
  construire_masque_alpha <- function(w, h, r) {
    alpha <- matrix(255L, nrow = h, ncol = w)
    r <- min(r, w / 2, h / 2)
    n <- ceiling(r)
    if (n < 1) return(alpha)

    idx <- 0:(n - 1)
    d <- outer(idx, idx, function(i, j) sqrt((r - (i + 0.5))^2 + (r - (j + 0.5))^2))
    transparent <- d > r

    sous <- alpha[1:n, 1:n]
    sous[transparent] <- 0L
    alpha[1:n, 1:n] <- sous

    sous <- alpha[1:n, (w - n + 1):w]
    sous[transparent[, n:1]] <- 0L
    alpha[1:n, (w - n + 1):w] <- sous

    sous <- alpha[(h - n + 1):h, 1:n]
    sous[transparent[n:1, ]] <- 0L
    alpha[(h - n + 1):h, 1:n] <- sous

    sous <- alpha[(h - n + 1):h, (w - n + 1):w]
    sous[transparent[n:1, n:1]] <- 0L
    alpha[(h - n + 1):h, (w - n + 1):w] <- sous

    alpha
  }

  appliquer_coins_arrondis <- function(img, rayon_mm) {
    info <- image_info(img)
    w <- info$width
    h <- info$height

    carte_largeur_mm <- largeur_carte_in * 25.4
    carte_hauteur_mm <- hauteur_carte_in * 25.4

    echelle_px_par_mm <- mean(c(w / carte_largeur_mm, h / carte_hauteur_mm))
    r_px <- rayon_mm * echelle_px_par_mm

    masque <- construire_masque_alpha(w, h, r_px)
    masque_img <- image_read(array(masque / 255, dim = c(h, w, 1)))

    image_composite(
      image_convert(img, "png"),
      masque_img,
      operator = "copyopacity"
    )
  }

  # ---- 3. Reordonnancement par similarite de bordure (tranche longue) ----
  # Couleur moyenne des bandes gauche/droite -> Lab -> chemin le plus court
  # (plus proche voisin + 2-opt, plusieurs departs).
  obtenir_couleur_bordure_longue <- function(img, epaisseur_pct) {
    info <- image_info(img)
    w <- info$width
    h <- info$height
    e_w <- max(1, round(w * epaisseur_pct))

    bande_gauche <- image_crop(img, geometry_area(e_w, h, 0, 0))
    bande_droite <- image_crop(img, geometry_area(e_w, h, w - e_w, 0))

    couleur_bande <- function(b) {
      d <- image_data(b, channels = "rgb")
      c(mean(as.integer(d[1, , ])), mean(as.integer(d[2, , ])), mean(as.integer(d[3, , ])))
    }

    (couleur_bande(bande_gauche) + couleur_bande(bande_droite)) / 2
  }

  calculer_couleur_bordure_fichier <- function(chemin, nom) {
    img <- image_read(chemin)

    # Seule une estimation de couleur est necessaire : on reduit tout de suite
    # (le ">" ne reduit que si l'image est plus large, jamais l'inverse), puis
    # on retire le bleed sur cette version legere (les proportions restent
    # identiques, donc le recadrage est equivalent).
    img <- image_scale(img, "600x>")

    if (doit_retirer_bleed(nom)) {
      img <- retirer_bordure_bleed(img, bleed_in)
    }

    img_petit <- image_scale(img, "200x>")
    couleur <- obtenir_couleur_bordure_longue(img_petit, epaisseur_echantillon)

    rm(img, img_petit)
    couleur
  }

  rgb_vers_lab <- function(rgb) {
    srgb <- rgb / 255
    lin <- ifelse(srgb <= 0.04045, srgb / 12.92, ((srgb + 0.055) / 1.055)^2.4)

    x <- lin[1] * 0.4124 + lin[2] * 0.3576 + lin[3] * 0.1805
    y <- lin[1] * 0.2126 + lin[2] * 0.7152 + lin[3] * 0.0722
    z <- lin[1] * 0.0193 + lin[2] * 0.1192 + lin[3] * 0.9505

    xn <- 0.95047; yn <- 1.0; zn <- 1.08883
    f <- function(t) ifelse(t > 0.008856, t^(1 / 3), (7.787 * t) + (16 / 116))

    fx <- f(x / xn); fy <- f(y / yn); fz <- f(z / zn)

    c(L = 116 * fy - 16, a = 500 * (fx - fy), b = 200 * (fy - fz))
  }

  construire_chemin_nn <- function(dmat, depart) {
    n <- nrow(dmat)
    restant <- setdiff(seq_len(n), depart)
    ordre <- integer(n)

    actuel <- depart
    ordre[1] <- actuel

    for (k in 2:n) {
      suivant <- restant[which.min(dmat[actuel, restant])]
      ordre[k] <- suivant
      restant <- setdiff(restant, suivant)
      actuel <- suivant
    }

    ordre
  }

  longueur_chemin <- function(ordre, dmat) {
    n <- length(ordre)
    sum(dmat[cbind(ordre[-n], ordre[-1])])
  }

  ameliorer_2opt <- function(ordre, dmat, max_iter = 200) {
    n <- length(ordre)
    if (n < 4) return(ordre)

    iter <- 0
    ameliore <- TRUE

    while (ameliore && iter < max_iter) {
      ameliore <- FALSE
      iter <- iter + 1

      for (i in 1:(n - 2)) {
        a <- ordre[i]; b <- ordre[i + 1]
        for (j in (i + 1):(n - 1)) {
          c_ <- ordre[j]; d_ <- ordre[j + 1]

          delta <- (dmat[a, c_] + dmat[b, d_]) - (dmat[a, b] + dmat[c_, d_])

          if (delta < -1e-9) {
            ordre[(i + 1):j] <- rev(ordre[(i + 1):j])
            b <- ordre[i + 1]
            ameliore <- TRUE
          }
        }
      }
    }

    ordre
  }

  ordonner_par_similarite <- function(couleurs_rgb, max_iter_2opt = 200, nb_departs = 10) {
    couleurs_lab <- t(apply(couleurs_rgb, 1, rgb_vers_lab))
    dmat <- as.matrix(dist(couleurs_lab))

    n <- nrow(dmat)
    set.seed(42)  # resultat reproductible d'un lancement a l'autre
    departs <- sample(seq_len(n), min(nb_departs, n))

    meilleur_ordre <- NULL
    meilleure_longueur <- Inf

    for (depart in departs) {
      ordre <- construire_chemin_nn(dmat, depart)
      ordre <- ameliorer_2opt(ordre, dmat, max_iter_2opt)
      longueur <- longueur_chemin(ordre, dmat)

      if (longueur < meilleure_longueur) {
        meilleure_longueur <- longueur
        meilleur_ordre <- ordre
      }
    }

    meilleur_ordre
  }

  n_images <- length(chemins)
  faire_optimisation <- optimiser_bordures && n_images > 2
  poids_analyse <- if (faire_optimisation) 0.3 else 0

  if (faire_optimisation) {
    journal("Analyse des couleurs de bordure...")
    couleurs <- matrix(0, nrow = n_images, ncol = 3)

    for (i in seq_len(n_images)) {
      couleurs[i, ] <- calculer_couleur_bordure_fichier(chemins[i], noms[i])

      # La memoire des images magick est allouee cote C : R ne la voit pas et
      # ne declenche donc pas de nettoyage de lui-meme. Sans gc() explicite,
      # elle s'accumule d'une image a l'autre jusqu'a saturer le navigateur.
      invisible(gc())

      progression(poids_analyse * i / n_images, paste0("Analyse : ", noms[i]))
    }

    ordre_opt <- ordonner_par_similarite(couleurs, nb_departs = nb_departs_optimisation)
    chemins <- chemins[ordre_opt]
    noms    <- noms[ordre_opt]
    journal("Cartes réordonnées (Lab + 2-opt) pour minimiser le contraste sur la tranche longue.")
  }

  # ---- 4. Traits de decoupe (bord a bord, dessines derriere les cartes) --
  dessiner_traits_de_coupe <- function() {
    x_lignes <- marge_x + (0:colonnes) * largeur_carte_in
    y_lignes <- marge_y + (0:lignes) * hauteur_carte_in

    for (x in x_lignes) {
      grid.lines(
        x  = unit(c(x, x), "in"),
        y  = unit(c(0, page_hauteur_in), "in"),
        gp = gpar(col = couleur_traits, lty = "dotted", lwd = 1)
      )
    }
    for (y in y_lignes) {
      grid.lines(
        x  = unit(c(0, page_largeur_in), "in"),
        y  = unit(c(y, y), "in"),
        gp = gpar(col = couleur_traits, lty = "dotted", lwd = 1)
      )
    }
  }

  # ---- 5. Generation d'un PDF par page -----------------------------------
  n_pages <- ceiling(n_images / cartes_par_page)
  chemins_generes <- character(n_pages)
  registre <- vector("list", n_pages)
  fait <- 0

  for (p in seq_len(n_pages)) {

    chemin_page <- file.path(dossier_sortie, paste0(prefixe_fichier, "_", p, ".pdf"))
    chemins_generes[p] <- chemin_page

    debut <- (p - 1) * cartes_par_page + 1
    fin   <- min(p * cartes_par_page, n_images)
    indices <- debut:fin

    pdf(
      chemin_page,
      width   = page_largeur_in,
      height  = page_hauteur_in,
      onefile = FALSE   # un seul fichier = une seule page
    )

    # dev.off() garanti meme en cas d'erreur sur une image
    tryCatch({
      pushViewport(viewport(
        x      = unit(0, "in"), y = unit(0, "in"),
        width  = unit(page_largeur_in, "in"),
        height = unit(page_hauteur_in, "in"),
        just   = c("left", "bottom")
      ))

      # Traits de decoupe dessines en premier => derriere les cartes
      dessiner_traits_de_coupe()

      for (i in indices) {
        pos <- i - debut  # position 0..(cartes_par_page - 1) sur la page
        col <- pos %% colonnes
        row <- pos %/% colonnes

        x_gauche_carte <- marge_x + col * largeur_carte_in
        y_haut_carte   <- page_hauteur_in - marge_y - row * hauteur_carte_in

        img <- image_read(chemins[i])

        # Plafond de resolution en tout premier : tout ce qui suit (bleed,
        # masque des coins, as.raster, PDF) travaille alors sur moins de pixels.
        img <- reduire_resolution(img, avec_bleed = doit_retirer_bleed(noms[i]))

        if (doit_retirer_bleed(noms[i])) {
          img <- retirer_bordure_bleed(img, bleed_in)
        }

        if (arrondir_coins) {
          img <- appliquer_coins_arrondis(img, rayon_coin_mm)
        }

        img_raster <- as.raster(img)

        grid.raster(
          img_raster,
          x           = unit(x_gauche_carte, "in"),
          y           = unit(y_haut_carte, "in"),
          width       = unit(largeur_carte_in, "in"),
          height      = unit(hauteur_carte_in, "in"),
          just        = c("left", "top"),
          interpolate = TRUE
        )

        rm(img, img_raster)

        # Voir la note de la passe d'analyse : gc() explicite indispensable.
        invisible(gc())

        # Gros volumes : le fichier source n'est plus utile, on libere sa place
        # dans la memoire du navigateur (les PDF en sortie prennent le relais).
        if (liberer_sources) unlink(chemins[i])

        fait <- fait + 1
        progression(
          poids_analyse + (1 - poids_analyse) * fait / n_images,
          paste0("Page ", p, "/", n_pages, " : ", noms[i])
        )
      }
    }, finally = dev.off())

    invisible(gc())

    registre[[p]] <- data.frame(
      page    = rep(as.integer(p), length(indices)),
      ligne   = as.integer((seq_along(indices) - 1) %/% colonnes + 1),
      colonne = as.integer((seq_along(indices) - 1) %% colonnes + 1),
      fichier = noms[indices],
      stringsAsFactors = FALSE
    )

    journal(paste0("Page ", p, "/", n_pages, " générée (", length(indices), " carte(s))."))
  }

  journal(paste0(n_pages, " fichier(s) PDF créé(s)."))

  list(
    fichiers_pdf = chemins_generes,
    ordre        = do.call(rbind, registre)
  )
}
