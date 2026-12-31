# =====================================================================
# Manuel LatentClass — outils communs (chargé au début de chaque chapitre)
# ---------------------------------------------------------------------
# Les nombres du manuel sont calculés avec le MOTEUR DE L'APPLICATION
# (../global.R) et les mêmes réglages que LatentClass. Les résultats
# longs à obtenir sont mis en cache dans des fichiers _*.rds; le cache
# est recalculé automatiquement si global.R, _calculs.R ou la fonction
# de calcul changent.
# =====================================================================

suppressPackageStartupMessages({
  library(poLCA)
  library(ggplot2)
  library(knitr)
})

knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE,
                      fig.align = "center", out.width = "85%")

.moteur <- "../global.R"
if (!file.exists(.moteur)) {
  stop("Le manuel doit se trouver dans le dossier manuel de LatentClass : ",
       "../global.R (moteur de l'application) est introuvable.")
}
source(.moteur, encoding = "UTF-8")
source("_calculs.R", encoding = "UTF-8")
source("_calculs_complements.R", encoding = "UTF-8")

# Cache : la clé combine le contenu du moteur, de _calculs.R et le code
# de la fonction de calcul.
charger <- function(nom, f) {
  fichiers <- c(.moteur, "_calculs.R")
  cle <- paste(c(tools::md5sum(fichiers), paste(deparse(f), collapse = "\n")),
               collapse = "|")
  cle <- digest_simple(cle)
  chemin <- paste0("_", nom, ".rds")
  if (file.exists(chemin)) {
    x <- readRDS(chemin)
    if (identical(attr(x, "cle"), cle)) return(x)
  }
  x <- f()
  attr(x, "cle") <- cle
  saveRDS(x, chemin)
  x
}

# Empreinte d'une chaîne sans dépendance externe
digest_simple <- function(s) {
  f <- tempfile(); on.exit(unlink(f))
  writeLines(s, f, useBytes = TRUE)
  unname(tools::md5sum(f))
}

# ---------------------------------------------------------------------
# Mise en forme des nombres dans le texte (virgule décimale)
# ---------------------------------------------------------------------
v <- function(x, d = 2) {
  out <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = "\u202f")
  sub("^-", "\u2212", out)
}
# Pour l'intérieur des équations : la virgule décimale entre accolades
vm <- function(x, d = 2) gsub(",", "{,}", sub("\u2212", "-", v(x, d)), fixed = TRUE)
pct <- function(x, d = 1) paste0(v(100 * x, d), "\u00a0%")
nb <- function(x) formatC(x, format = "d", big.mark = "\u202f")
vp <- function(p, d = 3) {
  if (is.na(p)) return("—")
  if (p < 10^-d) return(paste0("<\u00a0", v(10^-d, d)))
  v(p, d)
}
