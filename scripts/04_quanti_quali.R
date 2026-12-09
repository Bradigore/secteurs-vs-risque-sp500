# =============================================================================
# 04_quanti_quali.R : quantitatif x qualitatif (chapitre 3 du cours)
# -----------------------------------------------------------------------------
# Question : le secteur GICS « explique »-t-il les indicateurs de risque ?
# Outil du cours : rapport de corrélation eta^2 = variance inter / variance totale,
# calculé avec anova(lm(Y ~ as.factor(X))), comme dans le corrigé « Salaires ».
# Entrée  : donnees/traitees/actions.csv (créé par 01_preparation.R)
# Sorties : resultats/04_quanti_quali.txt, figures/biv_eta2_secteur.pdf
# Figure des boîtes par secteur : figures/univ_box_secteur.pdf (script 02)
# À lancer depuis la racine du projet : Rscript scripts/04_quanti_quali.R
# =============================================================================

rm(list = ls())
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

col_princ  <- "#1F4E79"
col_clair  <- "#BDD7EE"
col_accent <- "#C55A11"

# 0. Import et vérification ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
actions$secteur    <- as.factor(actions$secteur)
actions$classe_cap <- factor(actions$classe_cap,
                             levels = c("Capitalisation basse", "Capitalisation moyenne", "Capitalisation haute"))
actions$anciennete <- factor(actions$anciennete,
                             levels = c("Avant 2013", "2013-2022", "Entrée en 2023 ou après"))

sink("resultats/04_quanti_quali.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes

actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
supplementaires <- c("rendement", "sharpe", "volatilite", "correlation_marche",
                     "asymetrie", "aplatissement")
libelles <- c(beta = "Bêta", vol_idio = "Volatilité idiosyncratique",
              perte_max = "Perte maximale", sens_taux = "Sensibilité au taux",
              sens_petrole = "Sensibilité au pétrole", sens_dollar = "Sensibilité au dollar",
              rendement = "Rendement annualisé", sharpe = "Ratio de Sharpe",
              volatilite = "Volatilité totale", correlation_marche = "Corrélation au marché",
              asymetrie = "Asymétrie", aplatissement = "Aplatissement")

# Rapport de corrélation eta2(y, x) : défini dans fonctions.R
source("scripts/fonctions.R")   # eta2() et virgule()

# 1. Moyennes par secteur (sous-populations) ----
cat("\n--- Moyennes par secteur (tapply) ----\n")
moyennes <- sapply(c(actives, supplementaires), function(v) tapply(actions[[v]], actions$secteur, mean))
print(round(moyennes, 3))
cat("\nMoyennes de l'ensemble :\n")
print(round(colMeans(actions[, c(actives, supplementaires)]), 3))

# 2. Rapport de corrélation eta^2 avec le secteur ----
cat("\n--- Rapport de corrélation eta^2 avec le secteur (11 modalités) ----\n")
e_sect <- sapply(c(actives, supplementaires), function(v) eta2(actions[[v]], actions$secteur))
e_sect <- sort(e_sect, decreasing = TRUE)
print(round(e_sect, 3))
cat("Moyenne des eta^2 des 6 variables actives :", round(mean(e_sect[actives]), 3), "\n")

# Exemple de calcul détaillé (bêta), pour montrer la décomposition de la variance
cat("\nTable d'analyse de la variance du bêta selon le secteur :\n")
print(anova(lm(beta ~ secteur, data = actions)))

# 3. Mise en garde du cours : les atypiques faussent moyennes et eta^2 ----
# On recalcule eta^2 sans les actions atypiques (moustaches de Tukey globales)
est_atyp <- function(x) {
  q <- quantile(x, c(0.25, 0.75)); e <- q[2] - q[1]
  x < q[1] - 1.5 * e | x > q[2] + 1.5 * e
}
cat("\n--- eta^2 avec le secteur, avec et sans les atypiques de chaque variable ----\n")
robuste <- t(sapply(actives, function(v) {
  garde <- !est_atyp(actions[[v]])
  c(avec = eta2(actions[[v]], actions$secteur),
    sans = eta2(actions[[v]][garde], actions$secteur[garde]),
    n_retires = sum(!garde))
}))
print(round(robuste, 3))

# 4. Les autres variables qualitatives ----
cat("\n--- eta^2 avec la classe de capitalisation et avec l'ancienneté ----\n")
e_autres <- sapply(c(actives, supplementaires), function(v)
  c(secteur = eta2(actions[[v]], actions$secteur),
    capitalisation = eta2(actions[[v]], actions$classe_cap),
    anciennete = eta2(actions[[v]], actions$anciennete)))
print(round(t(e_autres), 3))

# Biais du survivant : les actions entrées récemment ont-elles mieux rapporté ?
cat("\n--- Rendement annualisé (%) selon l'ancienneté dans l'indice ----\n")
print(round(tapply(actions$rendement, actions$anciennete, mean), 2))
print(round(tapply(actions$rendement, actions$anciennete, median), 2))
cat("Effectifs :\n"); print(table(actions$anciennete))
cat("eta^2 (rendement ~ ancienneté) :", round(eta2(actions$rendement, actions$anciennete), 3), "\n")

# Robustesse : les entrées récentes sans leurs 3 plus forts rendements
recentes <- actions[actions$anciennete == "Entrée en 2023 ou après", ]
top3 <- head(recentes[order(recentes$rendement, decreasing = TRUE), c("societe", "rendement")], 3)
cat("\nLes 3 plus forts rendements parmi les entrées de 2023 ou après :\n")
print(round(top3$rendement, 2)); print(top3$societe)
sans3 <- recentes$rendement[!rownames(recentes) %in% rownames(top3)]
cat("Entrées 2023 ou après sans ces 3 actions : n =", length(sans3),
    "; moyenne =", round(mean(sans3), 2), "; médiane =", round(median(sans3), 2), "\n")

# eta^2 et nombre de modalités : même sans aucun lien, eta^2 est en moyenne
# positif et augmente avec le nombre de groupes k : E(eta^2) = (k - 1) / (n - 1)
# sous l'hypothèse d'absence d'effet (loi bêta de l'eta^2 sous H0).
n <- nrow(actions)
cat("\nValeur attendue de eta^2 sans aucun lien, (k - 1) / (n - 1) :\n")
print(round(c(secteur_k11 = 10 / (n - 1), capitalisation_k3 = 2 / (n - 1),
              anciennete_k3 = 2 / (n - 1)), 4))

sink()

# 5b. Figure : boîtes par secteur des deux extrêmes des eta^2 ----
# Sensibilité au pétrole (eta^2 = 0,58) et volatilité idiosyncratique
# (eta^2 = 0,12) : le contraste porte le message de la partie.
court_secteur <- c("Consommation de base" = "Cons. de base",
                   "Consommation discrétionnaire" = "Cons. discrét.",
                   "Énergie" = "Énergie", "Finance" = "Finance", "Immobilier" = "Immobilier",
                   "Industrie" = "Industrie", "Matériaux" = "Matériaux", "Santé" = "Santé",
                   "Services aux collectivités" = "Serv. collectivités",
                   "Services de communication" = "Communication",
                   "Technologies de l'information" = "Tech. information")
ordre <- names(sort(tapply(actions$sens_petrole, actions$secteur, median)))
sec_ord <- factor(actions$secteur, levels = ordre)
pdf("figures/biv_box_secteur.pdf", width = 7, height = 3.3)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4, 8.5, 2.5, 0.8), cex = 0.7)
for (v in c("sens_petrole", "vol_idio")) {
  boxplot(actions[[v]] ~ sec_ord, horizontal = TRUE, las = 1, col = col_clair,
          border = col_princ, names = court_secteur[ordre], cex = 0.4, ylab = "",
          cex.main = 0.95,
          main = paste0(libelles[v], "\n(part expliquée par le secteur : ",
                        sub(".", ",", sprintf("%.2f", e_sect[v]), fixed = TRUE), ")"),
          xlab = c(sens_petrole = "Sensibilité au pétrole",
                   vol_idio = "Volatilité idiosyncratique (%)")[v])
  abline(v = median(actions[[v]]), col = col_accent, lty = 2)
}
invisible(dev.off()); options(OutDec = ".")

# 5. Figure : eta^2 de chaque variable avec le secteur, triés ----
pdf("figures/biv_eta2_secteur.pdf", width = 7, height = 4.2)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mar = c(4, 12, 2.5, 1))
ordre <- rev(e_sect)                           # barplot horizontal : le plus grand en haut
couleurs <- ifelse(names(ordre) %in% actives, col_princ, col_clair)
pos <- barplot(ordre, horiz = TRUE, las = 1, col = couleurs, border = NA,
               names.arg = libelles[names(ordre)], xlim = c(0, 0.7), cex.names = 0.85,
               main = "Part de la variance expliquée par le secteur",
               xlab = "Rapport de corrélation (part de variance expliquée)", axes = FALSE)
axis(1, at = seq(0, 0.7, 0.1), labels = sub(".", ",", format(seq(0, 0.7, 0.1)), fixed = TRUE))
text(ordre, pos, sub(".", ",", sprintf("%.2f", ordre), fixed = TRUE), pos = 4, cex = 0.75)
legend("bottomright", c("variable active", "variable supplémentaire"),
       fill = c(col_princ, col_clair), border = NA, bty = "n", cex = 0.8)
invisible(dev.off()); options(OutDec = ".")
