# =============================================================================
# fonctions.R : fonctions communes à plusieurs scripts
# -----------------------------------------------------------------------------
# Chargé par source("scripts/fonctions.R") dans 01, 04, 06, 07, 08 et 09.
# =============================================================================

# Rapport de corrélation eta^2 entre une variable quantitative y et une
# variable qualitative x : somme des carrés « inter » / somme des carrés
# totale, lue dans la table d'analyse de la variance de lm(y ~ x).
eta2 <- function(y, x) {
  a <- anova(lm(y ~ as.factor(x)))
  a[1, "Sum Sq"] / sum(a[, "Sum Sq"])
}

# Écrit un nombre avec une virgule décimale (graduations des graphiques).
virgule <- function(x) sub(".", ",", format(x), fixed = TRUE)
