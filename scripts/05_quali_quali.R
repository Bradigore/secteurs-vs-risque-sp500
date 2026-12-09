# =============================================================================
# 05_quali_quali.R : qualitatif x qualitatif (chapitre 4 du cours)
# -----------------------------------------------------------------------------
# Analyse volontairement courte : le croisement qui répond à la problématique
# est classes x secteurs (script 07). Ici, on vérifie seulement si le secteur
# est lié aux deux autres variables qualitatives (capitalisation, ancienneté).
# Entrée  : donnees/traitees/actions.csv (créé par 01_preparation.R)
# Sortie  : resultats/05_quali_quali.txt
# À lancer depuis la racine du projet : Rscript scripts/05_quali_quali.R
# =============================================================================

rm(list = ls())
dir.create("resultats", showWarnings = FALSE)

# 0. Import et vérification ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
actions$secteur    <- as.factor(actions$secteur)
actions$classe_cap <- factor(actions$classe_cap,
                             levels = c("Capitalisation basse", "Capitalisation moyenne", "Capitalisation haute"))
actions$anciennete <- factor(actions$anciennete,
                             levels = c("Avant 2013", "2013-2022", "Entrée en 2023 ou après"))

sink("resultats/05_quali_quali.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes

# Test du khi-deux et V de Cramér, avec contrôle des effectifs théoriques (>= 5)
khi2 <- function(x, y, titre) {
  cat("\n=====", titre, "=====\n")
  tab <- table(x, y)
  print(addmargins(tab))
  cat("\nProfils lignes (%) :\n"); print(round(100 * prop.table(tab, 1), 1))
  cat("Profil moyen (%) :\n");    print(round(100 * prop.table(table(y)), 1))
  test <- suppressWarnings(chisq.test(tab))
  cat("\nEffectif théorique minimal :", round(min(test$expected), 2),
      "; cases < 5 :", sum(test$expected < 5), "sur", length(test$expected), "\n")
  V <- sqrt(unname(test$statistic) / (sum(tab) * (min(dim(tab)) - 1)))
  # Seuil de la table du khi-deux à 5 % (démarche du cours) : on rejette
  # l'indépendance si la distance dépasse ce seuil
  cat("Seuil de la table à 5 % pour", unname(test$parameter), "ddl :",
      round(qchisq(0.95, test$parameter), 2), "\n")
  cat("Khi-deux =", round(unname(test$statistic), 2), "; ddl =", unname(test$parameter),
      "; p-valeur =", signif(test$p.value, 3), "; V de Cramér =", round(V, 3), "\n")
  invisible(c(khi2 = unname(test$statistic), ddl = unname(test$parameter),
              p = test$p.value, V = V, min_theorique = min(test$expected)))
}

# 1. Secteur x classe de capitalisation ----
r_cap <- khi2(actions$secteur, actions$classe_cap, "Secteur x capitalisation")

# 2. Secteur x ancienneté ----
# Avec 3 classes, la classe « Entrée en 2023 ou après » (40 actions) donne des
# effectifs théoriques < 5 dans les petits secteurs : on vérifie, puis on
# regroupe les deux classes récentes comme le prévoit le cours.
r_anc3 <- khi2(actions$secteur, actions$anciennete, "Secteur x ancienneté (3 classes)")
anciennete2 <- factor(ifelse(actions$anciennete == "Avant 2013", "Avant 2013", "2013 ou après"),
                      levels = c("Avant 2013", "2013 ou après"))
r_anc2 <- khi2(actions$secteur, anciennete2, "Secteur x ancienneté (2 classes, regroupées)")

# 3. Synthèse ----
cat("\n--- Synthèse ----\n")
print(round(rbind(secteur_x_capitalisation = r_cap,
                  secteur_x_anciennete_3_classes = r_anc3,
                  secteur_x_anciennete_2_classes = r_anc2), 4))
sink()
