# ============================================================
# Compilation de l'app en page web statique avec {shinylive}
#
# Arborescence attendue (app et site dans des dossiers SEPARES) :
#
#   mtg_shinylive/
#   ├── app/                 <- l'application (app.R + cartes_core.R)
#   ├── site/                <- genere par ce script (a deployer)
#   └── build_shinylive.R    <- ce fichier
#
# Utilisation (depuis le dossier mtg_shinylive/) :
#   install.packages(c("shinylive", "httpuv"))   # une seule fois
#   source("build_shinylive.R")
#
# Deploiement : copier le contenu de site/ sur n'importe quel hebergement
# statique (GitHub Pages, Netlify, etc.). Le site doit etre servi en
# http(s) ; ouvrir index.html directement (file://) ne fonctionne pas.
# ============================================================

library(this.path)
library(dplyr)

here() %>% setwd()

shinylive::export(appdir = "app", destdir = "site")

# Apercu local (http://localhost:8008)
if (interactive()) {
  httpuv::runStaticServer("site", port = 8008)
}
