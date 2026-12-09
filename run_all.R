# =============================================================================
# run_all.R : relance toute la chaîne d'analyse, de 00 à 09, dans l'ordre
# -----------------------------------------------------------------------------
# À lancer depuis la racine du projet : Rscript run_all.R
# Chaque script tourne dans une session R séparée (comme s'il était lancé seul),
# et la chaîne s'arrête au premier script en erreur.
#
# 00 télécharge les données brutes (Wikipédia, Yahoo) dans donnees/brut/, qui
# n'est pas publié ; il reprend là où il s'est arrêté si les fichiers existent.
# 01 recalcule les indicateurs (actions.csv) et les rendements journaliers.
# Sur un clone du dépôt, sans donnees/brut/, il faut donc une connexion
# Internet ; les scripts 02 à 07 peuvent aussi être lancés seuls à partir du
# fichier publié donnees/traitees/actions.csv.
#
# En fin de chaîne, versions_R.txt enregistre la version de R et des paquets.
# =============================================================================

scripts <- c("00_telechargement.R", "01_preparation.R", "02_univariee.R",
             "03_quanti_quanti.R", "04_quanti_quali.R", "05_quali_quali.R",
             "06_acp.R", "07_classification.R", "08_diversification.R",
             "09_hors_echantillon.R")
rscript <- file.path(R.home("bin"), "Rscript")

for (s in scripts) {
  cat("\n=====", s, "=====\n")
  debut <- Sys.time()
  statut <- system2(rscript, file.path("scripts", s))
  if (statut != 0) stop("Échec de ", s, " (code ", statut, ") : chaîne interrompue.")
  cat("Terminé en", round(as.numeric(difftime(Sys.time(), debut, units = "secs"))), "s\n")
}

# Versions de R et des paquets utilisés ----
suppressPackageStartupMessages({
  library(FactoMineR); library(quantmod); library(rvest); library(jsonlite)
})
writeLines(capture.output(sessionInfo()), "versions_R.txt")
cat("\nChaîne terminée ; versions enregistrées dans versions_R.txt\n")
