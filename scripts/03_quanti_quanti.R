# =============================================================================
# 03_quanti_quanti.R : quantitatif x quantitatif (chapitre 2 du cours)
# -----------------------------------------------------------------------------
# Entrée  : donnees/traitees/actions.csv (créé par 01_preparation.R)
# Sorties : resultats/03_quanti_quanti.txt          chiffres cités
#           resultats/03_atypiques_regression.txt    listes complètes des atypiques
#           figures/biv_*.pdf
# À lancer depuis la racine du projet : Rscript scripts/03_quanti_quanti.R
# =============================================================================

rm(list = ls())
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

col_princ  <- "#1F4E79"
col_clair  <- "#BDD7EE"
col_accent <- "#C55A11"

# 0. Import et vérification ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
actions$secteur <- as.factor(actions$secteur)

sink("resultats/03_quanti_quanti.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes

actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
supplementaires <- c("rendement", "sharpe", "volatilite", "correlation_marche",
                     "asymetrie", "aplatissement")
noms_courts <- c(beta = "Bêta", vol_idio = "Vol. idio.", perte_max = "Perte max.",
                 sens_taux = "Sens. taux", sens_petrole = "Sens. pétrole",
                 sens_dollar = "Sens. dollar", rendement = "Rendement",
                 sharpe = "Sharpe", volatilite = "Volatilité",
                 correlation_marche = "Corr. marché", asymetrie = "Asymétrie",
                 aplatissement = "Aplatissement")

# 1. Matrice des corrélations ----
# Corrélation linéaire de Pearson entre toutes les variables quantitatives
cat("\n--- Matrice des corrélations (12 variables) ----\n")
M <- cor(actions[, c(actives, supplementaires)])
print(round(M, 2))

cat("\n--- Paires de variables corrélées à plus de 0,8 en valeur absolue ----\n")
paires <- which(abs(M) > 0.8 & upper.tri(M), arr.ind = TRUE)
print(data.frame(var1 = rownames(M)[paires[, 1]], var2 = colnames(M)[paires[, 2]],
                 r = round(M[paires], 2)), row.names = FALSE)

cat("\nPlus forte corrélation entre deux variables actives :",
    round(max(abs(M[actives, actives][upper.tri(M[actives, actives])])), 2), "\n")

# Carte de chaleur de la matrice des corrélations (R de base : image + text)
# Couleurs divergentes : bleu pour les corrélations positives, orange pour les
# négatives, blanc autour de zéro ; valeur inscrite dans chaque case.
libelles <- c(beta = "Bêta", vol_idio = "Volatilité idiosyncratique",
              perte_max = "Perte maximale", sens_taux = "Sensibilité au taux",
              sens_petrole = "Sensibilité au pétrole", sens_dollar = "Sensibilité au dollar",
              rendement = "Rendement annualisé", sharpe = "Ratio de Sharpe",
              volatilite = "Volatilité totale", correlation_marche = "Corrélation au marché",
              asymetrie = "Asymétrie", aplatissement = "Aplatissement")
palette <- colorRampPalette(c(col_accent, "white", col_princ))(201)   # de -1 à +1
p <- ncol(M)
pdf("figures/biv_correlations.pdf", width = 7.5, height = 6.5)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mar = c(9.5, 10.5, 2.5, 1))
# image() place la 1re ligne en bas : on inverse l'ordre des colonnes pour lire
# la matrice dans le sens habituel (1re variable en haut à gauche)
image(1:p, 1:p, M[, p:1], col = palette, zlim = c(-1, 1), axes = FALSE,
      xlab = "", ylab = "", main = "Matrice des corrélations (483 actions)")
axis(1, at = 1:p, labels = libelles[colnames(M)], las = 2, cex.axis = 0.75, tick = FALSE)
axis(2, at = 1:p, labels = libelles[rev(colnames(M))], las = 1, cex.axis = 0.75, tick = FALSE)
text(rep(1:p, p), rep(1:p, each = p), sub(".", ",", sprintf("%.2f", M[, p:1]), fixed = TRUE),
     cex = 0.6, col = ifelse(abs(M[, p:1]) > 0.6, "white", "black"))
# Séparation entre les 6 variables actives et les 6 supplémentaires
abline(v = 6.5, h = p - 6 + 0.5, lwd = 2, col = "grey30")
box(col = "grey60")
invisible(dev.off()); options(OutDec = ".")

# Nuages de points des six variables actives deux à deux
pdf("figures/biv_pairs.pdf", width = 7, height = 7)
options(OutDec = ",")                 # virgule décimale dans les graphiques
pairs(actions[, actives], labels = noms_courts[actives], pch = 19, cex = 0.3,
      col = col_princ, gap = 0.3, main = "Variables actives deux à deux (483 actions)")
invisible(dev.off()); options(OutDec = ".")

# 2. Méthode du cours en 7 points ----
# Même fonction que dans le projet foot, appliquée aux deux régressions.
# Le point 7 (prévision) est optionnel : il est refusé pour le rendement
# (règle du projet : aucune prédiction de rendement).
regression7 <- function(x, y, newx = NULL) {
  # 2. coefficient de corrélation
  cat("Corrélation r =", round(cor(x, y), 3), "\n")
  # 3. droite de régression
  modele <- lm(y ~ x)
  print(summary(modele))
  # 4. observations atypiques : résidus standardisés hors de [-2 ; 2],
  #    confirmées par le levier (influence de l'observation sur la droite)
  restd  <- rstandard(modele)
  levier <- influence(modele)$hat
  seuil_levier <- 2 * mean(levier)   # 2 fois le levier moyen (= 2 x 2/n)
  cat("Atypiques au-dessus de +2 :", sum(restd > 2),
      "(", round(100 * mean(restd > 2), 1), "% )\n")
  cat("Atypiques au-dessous de -2 :", sum(restd < -2),
      "(", round(100 * mean(restd < -2), 1), "% )\n")
  cat("Levier moyen (2/n) =", round(mean(levier), 4),
      "; seuil retenu (2 x moyen) =", round(seuil_levier, 4),
      "; maximum =", round(max(levier), 4), "\n")
  cat("Atypiques à fort levier (résidu hors bandes ET levier > seuil) :",
      sum(abs(restd) > 2 & levier > seuil_levier), "\n")
  # Réajustement sans les atypiques, pour mesurer leur influence sur la droite
  garde <- abs(restd) <= 2
  modele_sans <- lm(y[garde] ~ x[garde])
  cat("Sans les atypiques : coefficients =", round(coef(modele_sans), 3),
      "; R2 =", round(summary(modele_sans)$r.squared, 3), "\n")
  # 5. hypothèses sur les résidus : moyenne nulle, variance constante
  cat("Moyenne des résidus :", signif(mean(residuals(modele)), 3), "\n")
  tiers <- cut(fitted(modele), quantile(fitted(modele), c(0, 1/3, 2/3, 1)),
               include.lowest = TRUE, labels = c("bas", "moyen", "haut"))
  cat("Écart-type des résidus par tiers de valeurs ajustées :\n")
  print(round(tapply(residuals(modele), tiers, sd), 3))
  # 6. coefficient de détermination
  cat("R2 (Multiple R-squared) =", round(summary(modele)$r.squared, 3), "\n")
  # 7. prévision (seulement si demandée)
  if (!is.null(newx)) {
    prev <- predict(modele, newdata = data.frame(x = newx))
    print(round(data.frame(x = newx, prevision = prev), 3))
  }
  list(modele = modele, restd = restd, levier = levier, seuil = seuil_levier)
}

# Graphique commun : nuage + droite, puis résidus standardisés
graphique7 <- function(fichier, x, y, R, titre, xlab, ylab, borne = NULL) {
  couleur <- ifelse(R$restd > 2, col_accent, ifelse(R$restd < -2, "grey35", col_clair))
  pdf(fichier, width = 7, height = 3.4)
  options(OutDec = ",")                 # virgule décimale dans les graphiques
  par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.8)
  plot(x, y, pch = 19, cex = 0.5, col = couleur, main = titre, xlab = xlab, ylab = ylab)
  abline(R$modele, col = col_princ, lwd = 2)
  leg <- c("droite de régression", "résidu > +2", "résidu < -2")
  if (!is.null(borne)) {
    abline(0, borne, col = "grey40", lty = 3, lwd = 1.5)   # droite passant par l'origine
    leg <- c(leg, "borne : risque propre nul")
  }
  legend(if (is.null(borne)) "topleft" else "bottomright", leg[seq_len(3 + !is.null(borne))],
         col = c(col_princ, col_accent, "grey35", "grey40")[seq_len(3 + !is.null(borne))],
         lty = c(1, NA, NA, 3)[seq_len(3 + !is.null(borne))],
         pch = c(NA, 19, 19, NA)[seq_len(3 + !is.null(borne))],
         lwd = c(2, NA, NA, 1.5)[seq_len(3 + !is.null(borne))], bty = "n", cex = 0.75)
  plot(fitted(R$modele), R$restd, pch = 19, cex = 0.5, col = couleur,
       main = "Résidus standardisés", xlab = "Valeurs ajustées",
       ylab = "Résidu standardisé")
  abline(h = c(-2, 2), col = col_princ, lwd = 1.5, lty = 2)
  abline(h = 0, col = "grey60")
  invisible(dev.off()); options(OutDec = ".")
}

# Liste des atypiques, avec leur secteur, dans un fichier à part
lister <- function(R, titre, y) {
  a <- which(abs(R$restd) > 2)
  d <- data.frame(societe = actions$societe[a], secteur = actions$secteur[a],
                  y = round(y[a], 2), residu_std = round(R$restd[a], 2),
                  levier = round(R$levier[a], 4),
                  fort_levier = R$levier[a] > R$seuil, row.names = rownames(actions)[a])
  d <- d[order(d$residu_std), ]
  cat("\n=====", titre, "=====\n")
  print(d)
}

# 3. Rendement en fonction de la volatilité (couple risque / rendement) ----
# Question : sur 2023-2025, les actions les plus risquées ont-elles rapporté plus ?
cat("\n--- Rendement annualisé (%) en fonction de la volatilité annualisée (%) ----\n")
R1 <- regression7(actions$volatilite, actions$rendement)   # pas de point 7 (règle)
cat("Secteurs des atypiques au-dessus de +2 :\n")
print(table(droplevels(actions$secteur[R1$restd > 2])))
cat("Secteurs des atypiques au-dessous de -2 :\n")
print(table(droplevels(actions$secteur[R1$restd < -2])))

# Point 5 : la variance des résidus augmente-t-elle avec la volatilité ?
# Le rendement peut être négatif : on essaie le rendement logarithmique
# ln(1 + R), défini car R > -100 %, en fonction de ln(volatilité).
cat("\nTransformation logarithmique : ln(1 + R) en fonction de ln(volatilité)\n")
y_log <- log(1 + actions$rendement / 100)
x_log <- log(actions$volatilite)
mod_log <- lm(y_log ~ x_log)
tiers_log <- cut(fitted(mod_log), quantile(fitted(mod_log), c(0, 1/3, 2/3, 1)),
                 include.lowest = TRUE, labels = c("bas", "moyen", "haut"))
cat("Écart-type des résidus par tiers (modèle log) :\n")
print(round(tapply(residuals(mod_log), tiers_log, sd), 3))
cat("R2 (modèle log) =", round(summary(mod_log)$r.squared, 3), "\n")

graphique7("figures/biv_rendement_volatilite.pdf", actions$volatilite, actions$rendement,
           R1, "Rendement en fonction de la volatilité",
           "Volatilité annualisée (%)", "Rendement annualisé (%)")

# 4. Bêta en fonction de la volatilité ----
# Question : le risque total d'une action reflète-t-il son risque de marché ?
# Rappel : sigma^2 = beta^2 sigma_m^2 + sigma_eps^2, la volatilité totale mêle
# le risque de marché (bêta) et le risque propre (volatilité idiosyncratique).
cat("\n--- Bêta en fonction de la volatilité annualisée (%) ----\n")
R2 <- regression7(actions$volatilite, actions$beta, newx = c(20, 30, 40))
cat("Secteurs des atypiques au-dessus de +2 :\n")
print(table(droplevels(actions$secteur[R2$restd > 2])))
cat("Secteurs des atypiques au-dessous de -2 :\n")
print(table(droplevels(actions$secteur[R2$restd < -2])))
cat("Sous-industries GICS des atypiques au-dessous de -2 :\n")
print(sort(table(actions$sous_industrie[R2$restd < -2]), decreasing = TRUE))
cat("Atypiques au-dessous de -2 parmi les assureurs santé (Managed Health Care) :",
    sum(R2$restd < -2 & actions$sous_industrie == "Managed Health Care"), "sur",
    sum(actions$sous_industrie == "Managed Health Care"), "\n")
# Les actions sous la droite ont une volatilité surtout propre : on le vérifie
# en comparant la part du risque de marché (corrélation au marché au carré)
cat("\nPart du risque de marché dans la variance (r^2 avec l'indice), moyenne :\n")
part_marche <- actions$correlation_marche^2
print(round(c(atypiques_bas = mean(part_marche[R2$restd < -2]),
              atypiques_haut = mean(part_marche[R2$restd > 2]),
              ensemble = mean(part_marche)), 3))

# Borne théorique : sigma^2 = beta^2 sigma_m^2 + sigma_eps^2 donne
# beta <= sigma / sigma_m, avec égalité si le risque propre est nul.
# sigma_m (volatilité de l'indice) se retrouve à partir de beta = rho sigma / sigma_m.
sigma_m <- with(actions, correlation_marche * volatilite / beta)
cat("\nVolatilité de l'indice retrouvée (%), min et max sur les actions :",
    round(range(sigma_m), 3), "\n")
sigma_m <- median(sigma_m)
cat("Actions au-dessus de la borne beta = sigma / sigma_m :",
    sum(actions$beta > actions$volatilite / sigma_m + 1e-9), "\n")

graphique7("figures/biv_beta_volatilite.pdf", actions$volatilite, actions$beta,
           R2, "Bêta en fonction de la volatilité",
           "Volatilité annualisée (%)", "Bêta",
           borne = 1 / sigma_m)

# Figure du rapport : les deux nuages côte à côte (les résidus restent dans
# les deux figures ci-dessus, gardées dans figures/)
nuage <- function(x, y, R, titre, ylab, borne = NULL) {
  couleur <- ifelse(R$restd > 2, col_accent, ifelse(R$restd < -2, "grey35", col_clair))
  plot(x, y, pch = 19, cex = 0.5, col = couleur, main = titre,
       xlab = "Volatilité annualisée (%)", ylab = ylab)
  abline(R$modele, col = col_princ, lwd = 2)
  if (!is.null(borne)) abline(0, borne, col = "grey40", lty = 3, lwd = 1.5)
}
pdf("figures/biv_nuages.pdf", width = 7, height = 3.4)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.8)
nuage(actions$volatilite, actions$rendement, R1, "Rendement et volatilité",
      "Rendement annualisé (%)")
legend("topleft", c("droite de régression", "résidu > +2", "résidu < -2"),
       col = c(col_princ, col_accent, "grey35"), lty = c(1, NA, NA),
       pch = c(NA, 19, 19), lwd = c(2, NA, NA), bty = "n", cex = 0.75)
nuage(actions$volatilite, actions$beta, R2, "Bêta et volatilité", "Bêta",
      borne = 1 / sigma_m)
legend("bottomright", "borne : corrélation au marché = 1", col = "grey40",
       lty = 3, lwd = 1.5, bty = "n", cex = 0.75)
invisible(dev.off()); options(OutDec = ".")

# 4 bis. Normalité des résidus : diagramme quantile-quantile ----
# Les résidus standardisés, triés, sont placés en face des quantiles d'une loi
# normale centrée réduite. S'ils suivent cette loi, les points sont alignés
# sur la droite ; des points qui s'en écartent aux extrémités signalent des
# queues plus épaisses (valeurs extrêmes plus fréquentes que prévu).
cat("\n--- Normalité des résidus standardisés ----\n")
for (r in list(list(R1, "rendement ~ volatilité"), list(R2, "bêta ~ volatilité"))) {
  q <- quantile(r[[1]]$restd, c(0.01, 0.99))
  cat(r[[2]], ": part hors de [-2 ; 2] =", round(100 * mean(abs(r[[1]]$restd) > 2), 1),
      "% (4,6 % pour une loi normale) ; quantiles à 1 % et 99 % =", round(q, 2),
      "(loi normale :", round(qnorm(c(0.01, 0.99)), 2), ")\n")
}
pdf("figures/biv_qqplot.pdf", width = 7, height = 3.4)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.8)
for (r in list(list(R1, "Rendement ~ volatilité"), list(R2, "Bêta ~ volatilité"))) {
  qqnorm(r[[1]]$restd, pch = 19, cex = 0.5, col = col_princ, main = r[[2]],
         xlab = "Quantiles de la loi normale", ylab = "Résidus standardisés")
  qqline(r[[1]]$restd, col = col_accent, lwd = 2)
}
invisible(dev.off()); options(OutDec = ".")

sink()

# 5. Listes complètes des atypiques ----
sink("resultats/03_atypiques_regression.txt")
lister(R1, "Rendement ~ volatilité : résidus standardisés hors de [-2 ; 2]", actions$rendement)
lister(R2, "Bêta ~ volatilité : résidus standardisés hors de [-2 ; 2]", actions$beta)
sink()
