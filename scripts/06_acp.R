# =============================================================================
# 06_acp.R : analyse en composantes principales (chapitre 5 du cours)
# -----------------------------------------------------------------------------
# Démarche de l'exercice du décathlon : variables actives centrées-réduites,
# variables quantitatives et qualitative supplémentaires, choix des axes par
# les valeurs propres et l'inertie cumulée, cercle des corrélations, cos2 et
# contributions, individus remarquables testés en individus supplémentaires.
# Entrée  : donnees/traitees/actions.csv (créé par 01_preparation.R)
# Sorties : resultats/06_acp.txt, figures/acp_*.pdf,
#           donnees/traitees/acp.rds (objet PCA, pour le clustering)
# À lancer depuis la racine du projet : Rscript scripts/06_acp.R
# =============================================================================

rm(list = ls())
library(FactoMineR)
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

col_princ  <- "#1F4E79"
col_clair  <- "#BDD7EE"
col_accent <- "#C55A11"

# 0. Import et vérification ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
actions$secteur <- as.factor(actions$secteur)

sink("resultats/06_acp.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes

actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
supplementaires <- c("rendement", "sharpe", "volatilite", "correlation_marche",
                     "asymetrie", "aplatissement")
libelles <- c(beta = "Bêta", vol_idio = "Volatilité idiosyncratique",
              perte_max = "Perte maximale", sens_taux = "Sensibilité au taux",
              sens_petrole = "Sensibilité au pétrole", sens_dollar = "Sensibilité au dollar",
              rendement = "Rendement", sharpe = "Sharpe",
              volatilite = "Volatilité totale", correlation_marche = "Corrélation au marché",
              asymetrie = "Asymétrie", aplatissement = "Aplatissement")

# Tableau de l'ACP : 6 actives, puis 6 quantitatives supplémentaires, puis le secteur
X <- actions[, c(actives, supplementaires, "secteur")]
dim(X)   # attendu : 483 13
summary(scale(X[, actives]))   # données centrées-réduites (moyenne 0, écart-type 1)

# 1. ACP normée ----
ACP <- PCA(X, scale.unit = TRUE, ncp = 6,
           quanti.sup = 7:12, quali.sup = 13, graph = FALSE)

# 2. Choix du nombre d'axes ----
cat("\n--- Valeurs propres et inertie ----\n")
print(round(ACP$eig, 3))
cat("Critère de Kaiser (valeur propre > 1) :", sum(ACP$eig[, 1] > 1), "axes\n")

# 3. Variables : corrélations, cos2, contributions ----
cat("\n--- Variables actives : corrélations avec les axes ----\n")
print(round(ACP$var$cor[, 1:4], 3))
cat("\n--- Variables actives : cos2 ----\n")
print(round(ACP$var$cos2[, 1:4], 3))
cat("\n--- Variables actives : contributions (%) ; contribution moyenne = 100/6 =",
    round(100 / 6, 2), "----\n")
print(round(ACP$var$contrib[, 1:4], 2))
cat("\nContribution cumulée de bêta, vol. idio. et perte max à l'axe 1 (%) :",
    round(sum(ACP$var$contrib[c("beta", "vol_idio", "perte_max"), 1]), 1), "\n")
cat("\n--- Qualité de représentation des variables sur les 3 premiers axes (cos2 cumulé) ----\n")
print(round(rowSums(ACP$var$cos2[, 1:3]), 3))
cat("\n--- Variables supplémentaires : corrélations avec les axes ----\n")
print(round(ACP$quanti.sup$cor[, 1:4], 3))

# 4. Secteur en qualitative supplémentaire : barycentres ----
cat("\n--- Barycentres des secteurs (coordonnées) ----\n")
print(round(ACP$quali.sup$coord[, 1:4], 3))
cat("\n--- Valeurs-test des secteurs (|v| > 2 : barycentre significativement loin de 0) ----\n")
print(round(ACP$quali.sup$v.test[, 1:4], 2))
# Rapport de corrélation entre chaque axe et le secteur (cours, chapitre 3)
source("scripts/fonctions.R")   # eta2() et virgule()
cat("\n--- eta^2 entre les coordonnées sur chaque axe et le secteur ----\n")
e_axes <- sapply(1:4, function(k) eta2(ACP$ind$coord[, k], X$secteur))
print(round(e_axes, 3))
cat("Part de la variance des coordonnées à l'intérieur des secteurs (1 - eta^2) :",
    round(1 - e_axes, 3), "\n")

# 5. Individus : cos2 et contributions ----
n <- nrow(X)
cat("\n--- Contributions des individus ; contribution moyenne = 100/n =",
    round(100 / n, 3), "% ----\n")
for (k in 1:4) {
  ct <- sort(ACP$ind$contrib[, k], decreasing = TRUE)
  cat("Axe", k, ": 5 plus fortes contributions (%)\n")
  print(round(head(ct, 5), 2))
  cat("  part cumulée des 5 premières :", round(sum(head(ct, 5)), 1),
      "% ; actions à plus de 10 fois la moyenne :", sum(ct > 10 * 100 / n), "\n")
}

cat("\n--- Qualité de représentation dans le plan 1-2 (cos2 cumulé) ----\n")
cos2_12 <- ACP$ind$cos2[, 1] + ACP$ind$cos2[, 2]
print(round(summary(cos2_12), 3))

# 6. Contrôle des individus influents (pas de transformation logarithmique) ----
# Repère : contribution supérieure à 10 fois la moyenne (100/n) sur un des
# 3 axes retenus. Sur l'axe 3, les fortes contributions sont les pétrolières :
# c'est l'effet du secteur lui-même (comme pour l'eta^2 du pétrole en 4.3),
# on ne les retire donc pas. On teste les actions trop influentes des axes 1 et 2.
nb_axes <- 3
seuil_contrib <- 10 * 100 / n
influents <- unique(unlist(lapply(1:2, function(k)
  rownames(ACP$ind$contrib)[ACP$ind$contrib[, k] > seuil_contrib])))
cat("\n--- Contrôle : ACP refaite avec les actions influentes des axes 1 et 2 en ind.sup ----\n")
cat("Seuil : 10 x 100/n =", round(seuil_contrib, 2), "% ; actions concernées :\n")
print(data.frame(societe = actions[influents, "societe"],
                 round(ACP$ind$contrib[influents, 1:3], 2)))
i_sup <- match(influents, rownames(X))
ACP2 <- PCA(X, scale.unit = TRUE, ncp = 6, ind.sup = i_sup,
            quanti.sup = 7:12, quali.sup = 13, graph = FALSE)
cat("\nValeurs propres et inertie cumulée, avec et sans ces actions :\n")
print(round(cbind(vp_toutes = ACP$eig[, 1], vp_sans = ACP2$eig[, 1],
                  cumul_toutes = ACP$eig[, 3], cumul_sans = ACP2$eig[, 3]), 3))
cat("\nCorrélations des variables actives avec les 3 axes, sans ces actions :\n")
print(round(ACP2$var$cor[, 1:3], 3))
cat("\nCorrélation entre les coordonnées des", n - length(i_sup),
    "autres actions dans les deux ACP (axe par axe, en valeur absolue) :\n")
communs <- rownames(ACP2$ind$coord)
print(round(sapply(1:3, function(k)
  abs(cor(ACP$ind$coord[communs, k], ACP2$ind$coord[communs, k]))), 4))

# 6 bis. Lien entre l'axe 2 et le rendement : quelle part est mécanique ? ----
# Sensibilités et rendement sont mesurés sur la même période. Pour chaque
# action, la régression hebdomadaire (01_preparation.R) décompose EXACTEMENT
# le rendement moyen annualisé : rend_moyen_h = alpha_h + somme des parts
# b_k x moyenne du facteur k. On corrèle l'axe 2 avec chaque morceau.
cat("\n--- Axe 2 et rendement : décomposition du rendement moyen hebdomadaire annualisé (%) ----\n")
parts <- actions[, c("rend_moyen_h", "part_marche", "part_taux", "part_petrole",
                     "part_dollar", "alpha_h")]
parts$part_facteurs <- parts$part_taux + parts$part_petrole + parts$part_dollar
cat("Écart maximal à l'identité rend_moyen = alpha + somme des parts :",
    signif(max(abs(parts$rend_moyen_h - parts$alpha_h - parts$part_marche -
                   parts$part_facteurs)), 3), "\n")
cat("Moyenne (sur les 483 actions) de chaque morceau :\n")
print(round(colMeans(parts), 2))
cat("Écart-type de chaque morceau :\n")
print(round(sapply(parts, sd), 2))
cat("Corrélation entre le rendement annualisé (géométrique) et le rendement moyen hebdomadaire annualisé :",
    round(cor(actions$rendement, parts$rend_moyen_h), 3), "\n")
cat("\nCorrélation des coordonnées sur les axes 1 et 2 avec chaque morceau :\n")
print(round(sapply(parts, function(v) c(axe1 = cor(ACP$ind$coord[, 1], v),
                                         axe2 = cor(ACP$ind$coord[, 2], v))), 3))

# Axe 3 : part des contributions apportée par l'énergie
cat("\nPart de l'inertie de l'axe 3 apportée par les actions de l'énergie (%) :",
    round(sum(ACP$ind$contrib[X$secteur == "Énergie", 3]), 1), "\n")

sink()
saveRDS(ACP, "donnees/traitees/acp.rds")

# 7. Figures ----
court_secteur <- c("Consommation de base" = "Cons. de base",
                   "Consommation discrétionnaire" = "Cons. discrétionnaire",
                   "Énergie" = "Énergie", "Finance" = "Finance", "Immobilier" = "Immobilier",
                   "Industrie" = "Industrie", "Matériaux" = "Matériaux", "Santé" = "Santé",
                   "Services aux collectivités" = "Serv. aux collectivités",
                   "Services de communication" = "Communication",
                   "Technologies de l'information" = "Tech. de l'information")
courts <- c(beta = "Bêta", vol_idio = "Vol. idiosyncratique", perte_max = "Perte maximale",
            sens_taux = "Sens. au taux", sens_petrole = "Sens. au pétrole",
            sens_dollar = "Sens. au dollar", rendement = "Rendement", sharpe = "Sharpe",
            volatilite = "Volatilité totale", correlation_marche = "Corr. au marché",
            asymetrie = "Asymétrie", aplatissement = "Aplatissement")
axes_fr <- function() {                    # graduations avec virgule décimale
  for (s in 1:2) { at <- axTicks(s); axis(s, at = at, labels = virgule(at)) }
  box()
}
pct <- function(k) virgule(round(ACP$eig[k, 2], 1))
nom_axe <- function(k) paste0("Axe ", k, " (", pct(k), " %)")

# Cercle des corrélations ; positions des étiquettes choisies pour éviter
# les chevauchements (1 = dessous, 2 = gauche, 3 = dessus, 4 = droite)
cercle <- function(a, b, sup = TRUE, pos_sup = NULL, pos_act = NULL, xl = 1.05) {
  plot(0, 0, type = "n", xlim = c(-xl, xl), ylim = c(-1.05, 1.05), asp = 1,
       xlab = nom_axe(a), ylab = nom_axe(b), main = "Cercle des corrélations", axes = FALSE)
  axes_fr()
  symbols(0, 0, circles = 1, inches = FALSE, add = TRUE, fg = "grey60")
  abline(h = 0, v = 0, col = "grey80")
  if (sup) {
    cs <- ACP$quanti.sup$cor[, c(a, b)]
    arrows(0, 0, cs[, 1], cs[, 2], length = 0.05, col = col_accent, lty = 2)
    text(cs[, 1], cs[, 2], courts[rownames(cs)], col = col_accent, cex = 0.62,
         pos = pos_sup[rownames(cs)], xpd = TRUE)
  }
  ca <- ACP$var$cor[, c(a, b)]
  arrows(0, 0, ca[, 1], ca[, 2], length = 0.08, col = col_princ, lwd = 2)
  text(ca[, 1], ca[, 2], courts[rownames(ca)], col = col_princ, cex = 0.7, font = 2,
       pos = if (is.null(pos_act)) ifelse(ca[, 1] >= 0.2, 4, 3) else pos_act[rownames(ca)],
       xpd = TRUE)
}

# 7a. Éboulis des valeurs propres et cercle des corrélations (plan 1-2)
pdf("figures/acp_valeurs_propres_cercle.pdf", width = 7, height = 3.6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
layout(matrix(1:2, 1), widths = c(1, 1.45))
par(mar = c(4, 4, 2.5, 1), cex = 0.75)
b <- barplot(ACP$eig[, 2], names.arg = 1:6, border = NA, ylim = c(0, 48), axes = FALSE,
             col = c(rep(col_princ, nb_axes), rep(col_clair, 6 - nb_axes)),
             xlab = "Axe", ylab = "Part de l'inertie (%)", main = "Valeurs propres")
axis(2)
text(b, ACP$eig[, 2], paste0("cumul\n", round(ACP$eig[, 3]), " %"), pos = 3,
     cex = 0.62, col = col_accent)
par(mar = c(4, 4, 2.5, 4))
cercle(1, 2, pos_sup = c(rendement = 2, sharpe = 2, volatilite = 1,
                         correlation_marche = 1, asymetrie = 2, aplatissement = 1))
legend("bottomleft", c("variable active", "variable supplémentaire"),
       col = c(col_princ, col_accent), lty = c(1, 2), lwd = c(2, 1), bty = "n", cex = 0.62)
invisible(dev.off()); options(OutDec = ".")

# 7b. Plan factoriel des actions colorées par secteur : nuage complet à
# gauche, zoom sur les barycentres des secteurs à droite
pal <- c("#1F77B4", "#FF7F0E", "#2CA02C", "#D62728", "#9467BD", "#8C564B",
         "#E377C2", "#7F7F7F", "#BCBD22", "#17BECF", "#393B79")
names(pal) <- levels(X$secteur)
coul <- adjustcolor(pal[as.character(X$secteur)], 0.6)
nuage_ind <- function(a, b, titre, xlim = NULL, ylim = NULL, alpha = 0.6) {
  co <- ACP$ind$coord[, c(a, b)]
  plot(co, type = "n", xlab = nom_axe(a), ylab = nom_axe(b), main = titre,
       xlim = xlim, ylim = ylim, axes = FALSE)
  axes_fr()
  abline(h = 0, v = 0, col = "grey85")
  points(co, pch = 19, cex = 0.5, col = adjustcolor(pal[as.character(X$secteur)], alpha))
}
bary <- ACP$quali.sup$coord
pos_bary <- c("Consommation de base" = 1, "Consommation discrétionnaire" = 4,
              "Énergie" = 1, "Finance" = 3, "Immobilier" = 3, "Industrie" = 2,
              "Matériaux" = 4, "Santé" = 1, "Services aux collectivités" = 4,
              "Services de communication" = 4, "Technologies de l'information" = 3)
pdf("figures/acp_individus_secteur.pdf", width = 7, height = 4.6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(4, 0.9))
par(mar = c(4, 4, 2.5, 1), cex = 0.75)
nuage_ind(1, 2, "Les 483 actions")
rect(-1.8, -1.2, 1.8, 1.1, border = "grey30", lty = 2)
points(bary[, 1:2], pch = 23, cex = 1.3, bg = pal[rownames(bary)])
nuage_ind(1, 2, "Zoom : barycentres des 11 secteurs", xlim = c(-1.8, 1.8),
          ylim = c(-1.2, 1.1), alpha = 0.25)
points(bary[, 1:2], pch = 23, cex = 1.6, bg = pal[rownames(bary)])
text(bary[, 1:2], court_secteur[rownames(bary)], pos = pos_bary[rownames(bary)],
     cex = 0.72, font = 2, offset = 0.55)
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", court_secteur[levels(X$secteur)], pch = 19, col = pal, ncol = 4,
       bty = "n", cex = 0.78)
invisible(dev.off()); options(OutDec = ".")

# 7c. Plan 1-3 (axe 3 : pétrole) : cercle et barycentres
pos_bary13 <- c("Consommation de base" = 1, "Consommation discrétionnaire" = 1,
                "Énergie" = 3, "Finance" = 4, "Immobilier" = 3, "Industrie" = 1,
                "Matériaux" = 4, "Santé" = 1, "Services aux collectivités" = 2,
                "Services de communication" = 4, "Technologies de l'information" = 4)
pdf("figures/acp_plan13.pdf", width = 7, height = 3.6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4, 4, 2.5, 3.5), cex = 0.75)
cercle(1, 3, sup = FALSE, xl = 1.4, pos_act = c(beta = 1, vol_idio = 4, perte_max = 3,
                                      sens_taux = 1, sens_petrole = 4, sens_dollar = 4))
nuage_ind(1, 3, "Actions et barycentres, plan 1-3", alpha = 0.45)
points(bary[, c(1, 3)], pch = 23, cex = 1.3, bg = pal[rownames(bary)])
text(bary["Énergie", 1], bary["Énergie", 3], "Énergie", pos = 3, font = 2, cex = 0.75)
invisible(dev.off()); options(OutDec = ".")
