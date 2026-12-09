# =============================================================================
# 07_classification.R : classification non supervisée (chapitre 6 du cours)
# -----------------------------------------------------------------------------
# Compromis du cours : CAH (Ward, distance euclidienne) sur les 6 variables
# actives centrées-réduites pour choisir le nombre de classes k, puis k-means
# avec k classes, initialisé aux centres de la CAH, pour consolider.
# On classe sur les 6 variables (et non sur les 3 axes de l'ACP) pour garder
# toute l'information, y compris la sensibilité au taux, représentée à 47 %
# seulement sur les 3 axes retenus.
# Entrée  : donnees/traitees/actions.csv, donnees/traitees/acp.rds
# Sorties : resultats/07_classification.txt, figures/clas_*.pdf
# À lancer depuis la racine du projet : Rscript scripts/07_classification.R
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
ACP <- readRDS("donnees/traitees/acp.rds")

sink("resultats/07_classification.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes

actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
Z <- scale(actions[, actives])      # centrées-réduites : même poids pour chaque variable
n <- nrow(Z)

# Rapport inertie inter / inertie totale d'une partition (R^2 du cours)
r2_partition <- function(cl) {
  totale <- sum(scale(Z, scale = FALSE)^2)
  intra  <- sum(sapply(split(as.data.frame(Z), cl), function(g)
    sum(scale(as.matrix(g), scale = FALSE)^2)))
  1 - intra / totale
}

# 1. CAH : Ward sur distance euclidienne ----
d   <- dist(Z)
cah <- hclust(d, method = "ward.D2")
cat("\n--- Hauteurs des 10 dernières fusions (de la dernière à la 10e avant) ----\n")
print(round(rev(tail(cah$height, 10)), 2))
cat("Sauts de hauteur entre fusions successives :\n")
print(round(-diff(rev(tail(cah$height, 10))), 2))

# 2. Courbe du R^2 en fonction de k ----
ks <- 1:10
r2_cah <- sapply(ks, function(k) r2_partition(cutree(cah, k)))
set.seed(2025)
r2_km <- sapply(ks, function(k) {
  km <- kmeans(Z, centers = k, nstart = 50, iter.max = 100)
  km$betweenss / km$totss
})
cat("\n--- R^2 = inertie inter / inertie totale selon k ----\n")
print(round(data.frame(k = ks, R2_CAH = r2_cah, R2_kmeans = r2_km,
                       gain_CAH = c(NA, diff(r2_cah))), 3), row.names = FALSE)

# 3. Choix de k et consolidation par k-means ----
# Dendrogramme : après la fusion finale (2 -> 1), le plus grand saut de
# hauteur sépare 5 classes de 4 (21,26 contre 13,99). Courbe du R^2 : le
# dernier gain important est le passage à 5 classes (+0,078), les suivants
# sont de l'ordre de 0,03. On retient k = 5.
k <- 5
cl_cah <- cutree(cah, k)
centres_cah <- apply(Z, 2, function(v) tapply(v, cl_cah, mean))
km <- kmeans(Z, centers = centres_cah, iter.max = 100)   # départ : centres de la CAH
cat("\n--- k = 5 : CAH puis k-means initialisé aux centres de la CAH ----\n")
cat("R^2 CAH :", round(r2_partition(cl_cah), 3),
    "; R^2 après consolidation k-means :", round(km$betweenss / km$totss, 3), "\n")
cat("Itérations du k-means :", km$iter, "\n")
cat("Comparaison CAH (lignes) / k-means (colonnes) :\n")
print(table(CAH = cl_cah, kmeans = km$cluster))
cat("Actions qui changent de classe :", sum(cl_cah != km$cluster), "sur", n, "\n")

# Stabilité : k-means avec 50 départs aléatoires, comparé à la solution retenue
set.seed(2025)
km_alea <- kmeans(Z, centers = k, nstart = 50, iter.max = 100)
cat("\nk-means à 50 départs aléatoires : R^2 =", round(km_alea$betweenss / km_alea$totss, 3), "\n")
print(table(retenue = km$cluster, aleatoire = km_alea$cluster))

# 4. Portrait des classes ----
classe <- km$cluster
moy <- aggregate(actions[, c(actives, "rendement", "sharpe", "volatilite")],
                 list(classe = classe), mean)
moy$effectif <- as.vector(table(classe))
cat("\n--- Moyennes par classe (variables actives, puis supplémentaires) ----\n")
print(round(moy, 2), row.names = FALSE)
cat("Moyennes de l'ensemble :\n")
print(round(colMeans(actions[, c(actives, "rendement", "sharpe", "volatilite")]), 2))
cat("\nMoyennes centrées-réduites par classe (écart à la moyenne en écarts-types) :\n")
print(round(aggregate(as.data.frame(Z), list(classe = classe), mean), 2), row.names = FALSE)

source("scripts/fonctions.R")   # eta2() et virgule()
cat("\n--- eta^2 de chaque variable avec la classe ----\n")
print(round(sapply(actions[, c(actives, "rendement", "sharpe", "volatilite")],
                   eta2, x = classe), 3))
# Comparaison équitable avec le secteur : les classes sont optimisées sur
# les 6 variables, le secteur non. Référence : meilleure partition en 11
# groupes (autant que de secteurs) trouvée par k-means, et référence du hasard.
r2_secteur <- r2_partition(as.integer(actions$secteur))
set.seed(2025)
km11 <- kmeans(Z, centers = 11, nstart = 50, iter.max = 100)
r2_11 <- km11$betweenss / km11$totss
cat("\n--- Le secteur face à une partition optimisée en 11 groupes ----\n")
cat("R^2 du secteur (11 modalités) :", round(r2_secteur, 3), "\n")
cat("R^2 du k-means à 11 groupes (50 départs) :", round(r2_11, 3), "\n")
cat("Part captée par le secteur, rapportée au k-means à 11 groupes :",
    round(100 * r2_secteur / r2_11, 1), "%\n")
cat("Référence du hasard, (k - 1)/(n - 1) avec k = 11 :", round(10 / (n - 1), 4),
    "; avec k = 5 :", round(4 / (n - 1), 4), "\n")
cat("R^2 du secteur rapporté à la référence du hasard :",
    round(r2_secteur / (10 / (n - 1)), 1), "fois\n")
cat("Part captée par les 5 classes, rapportée au k-means à 11 groupes :",
    round(100 * (km$betweenss / km$totss) / r2_11, 1), "%\n")

cat("Médiane du rendement par classe :\n")
print(round(tapply(actions$rendement, classe, median), 2))

# Accord entre la solution retenue et le k-means à départs aléatoires,
# après appariement de chaque classe retenue à la classe aléatoire la plus proche
tab_acc <- table(km$cluster, km_alea$cluster)
cat("\nAccord avec le k-means aléatoire (classes appariées au mieux) :",
    round(100 * sum(apply(tab_acc, 1, max)) / n, 1), "% des actions\n")

# Noms des classes, d'après leurs moyennes (voir le rapport)
noms_classes <- c("1" = "Suiveuses du marché", "2" = "Chahutées",
                  "3" = "Calmes", "4" = "Très risquées", "5" = "Pétrolières")
cat("\nNoms des classes :\n"); print(noms_classes)

# Contrôle : chaque nom doit tomber sur la bonne classe. Les numéros des
# classes viennent de la CAH ; si une donnée ou un réglage changeait, ils
# pourraient changer aussi. On vérifie donc par les moyennes (tableau du rapport) :
#  - Pétrolières : la plus forte sensibilité au pétrole ;
#  - Très risquées : le plus fort bêta ; Calmes : le plus faible bêta ;
#  - parmi les deux restantes, Chahutées : la plus forte perte maximale.
stopifnot(k == 5)
m <- moy[order(moy$classe), ]
petro <- which.max(m$sens_petrole); risq <- which.max(m$beta); calme <- which.min(m$beta)
reste <- setdiff(1:5, c(petro, risq, calme))
stopifnot(length(unique(c(petro, risq, calme))) == 3, length(reste) == 2)
chahut <- reste[which.max(m$perte_max[reste])]; suiv <- setdiff(reste, chahut)
attendu <- setNames(c("Pétrolières", "Très risquées", "Calmes", "Chahutées", "Suiveuses du marché"),
                    c(petro, risq, calme, chahut, suiv))
if (!identical(unname(noms_classes[names(attendu)]), unname(attendu)))
  stop("Les noms des classes ne correspondent plus à leurs moyennes : revoir noms_classes.")

# 5. Classes x secteurs ----
cat("\n--- Tableau de contingence secteurs x classes ----\n")
tab <- table(secteur = actions$secteur, classe = classe)
print(addmargins(tab))
cat("\nProfils lignes (% de chaque secteur dans chaque classe) :\n")
print(round(100 * prop.table(tab, 1), 1))
cat("Profil moyen (% de chaque classe) :\n")
print(round(100 * prop.table(table(classe)), 1))

test <- suppressWarnings(chisq.test(tab))
ddl <- unname(test$parameter)
V <- sqrt(unname(test$statistic) / (n * (min(dim(tab)) - 1)))
cat("\nKhi-deux =", round(unname(test$statistic), 2), "; ddl =", ddl,
    "; seuil de la table à 5 % =", round(qchisq(0.95, ddl), 2),
    "; p-valeur =", signif(test$p.value, 3), "; V de Cramér =", round(V, 3), "\n")
cat("Effectif théorique minimal :", round(min(test$expected), 2),
    "; cases sous 5 :", sum(test$expected < 5), "sur", length(test$expected), "\n")
# Condition du cours non remplie (effectifs théoriques < 5) : contrôle par
# une p-valeur obtenue par simulation (permutations), qui n'exige pas cette condition
set.seed(2025)
test_sim <- chisq.test(tab, simulate.p.value = TRUE, B = 10000)
cat("p-valeur par simulation (10 000 tableaux) :", signif(test_sim$p.value, 3), "\n")

# 6. Actions « hors secteur » ----
# Classe majoritaire de chaque secteur ; une action est « hors secteur » si
# sa classe diffère de la classe majoritaire de son secteur.
majo <- apply(tab, 1, function(l) as.integer(names(which.max(l))))
cat("\n--- Classe majoritaire de chaque secteur et part de ses actions dedans ----\n")
print(data.frame(classe_majoritaire = majo,
                 nom = noms_classes[as.character(majo)],
                 part_pct = round(100 * apply(tab, 1, max) / rowSums(tab), 1)))
hors <- classe != majo[as.character(actions$secteur)]
cat("\nActions hors secteur :", sum(hors), "sur", n, "soit",
    round(100 * mean(hors), 1), "%\n")

cat("\nComposition de la classe des pétrolières :\n")
print(table(droplevels(actions$secteur[classe == 5])))
cat("Actions de l'énergie hors de la classe des pétrolières :\n")
en <- actions$secteur == "Énergie" & classe != 5
print(data.frame(societe = actions$societe[en], classe = classe[en],
                 sens_petrole = round(actions$sens_petrole[en], 2),
                 row.names = rownames(actions)[en]))

cat("\nListe complète des actions hors secteur :\n")
liste <- data.frame(societe = actions$societe, secteur = actions$secteur,
                    classe = noms_classes[as.character(classe)],
                    classe_du_secteur = noms_classes[as.character(majo[as.character(actions$secteur)])],
                    round(actions[, actives], 2))[hors, ]
print(liste[order(liste$secteur, liste$classe), ])

# Distance au centre de sa classe et au centre de la classe majoritaire de
# son secteur : les cas les plus nets sont ceux qui sont bien plus proches
# du centre de leur propre classe (exemples pour le rapport).
centres <- km$centers
d_propre <- sqrt(rowSums((Z - centres[classe, ])^2))
d_secteur <- sqrt(rowSums((Z - centres[majo[as.character(actions$secteur)], ])^2))
nets <- data.frame(societe = actions$societe, secteur = actions$secteur,
                   classe = noms_classes[as.character(classe)],
                   d_propre = round(d_propre, 2), d_secteur = round(d_secteur, 2),
                   ecart = round(d_secteur - d_propre, 2))[hors, ]
cat("\nLes 12 actions hors secteur les plus nettes (écart de distance le plus grand) :\n")
print(head(nets[order(-nets$ecart), ], 12))

sink()

saveRDS(data.frame(ticker = rownames(actions), classe = classe,
                   nom_classe = noms_classes[as.character(classe)]),
        "donnees/traitees/classes.rds")

# 7. Figures ----
pal_cl <- c("#1F77B4", "#8C564B", "#2CA02C", "#D62728", "#FF7F0E")

# 7a. Dendrogramme (coupé en 5 classes) et courbe du R^2
pdf("figures/clas_dendro_r2.pdf", width = 7, height = 3.4)
options(OutDec = ",")                 # virgule décimale dans les graphiques
layout(matrix(1:2, 1), widths = c(1.5, 1))
par(mar = c(1, 4, 2.5, 1), cex = 0.75)
plot(cah, labels = FALSE, hang = -1, main = "Dendrogramme (Ward)", xlab = "", sub = "",
     ylab = "Hauteur de fusion", axes = TRUE)
rect.hclust(cah, k = k, border = col_accent)
abline(h = mean(cah$height[n - c(4, 5)]), col = "grey40", lty = 2)
par(mar = c(4, 4, 2.5, 1))
plot(ks, r2_cah, type = "b", pch = 19, col = col_princ, ylim = c(0, 0.7), axes = FALSE,
     xlab = "Nombre de classes k", ylab = "Inertie inter / inertie totale",
     main = "Courbe du R²")
lines(ks, r2_km, type = "b", pch = 17, col = col_accent, lty = 2)
axis(1, at = ks); at <- seq(0, 0.7, 0.1); axis(2, at = at, labels = virgule(at)); box()
abline(v = k, col = "grey60", lty = 3)
legend("bottomright", c("CAH", "k-means"), col = c(col_princ, col_accent),
       pch = c(19, 17), lty = c(1, 2), bty = "n", cex = 0.85)
invisible(dev.off()); options(OutDec = ".")

# 7b. Classes projetées dans le premier plan de l'ACP
pct <- function(a) virgule(round(ACP$eig[a, 2], 1))
co <- ACP$ind$coord
pdf("figures/clas_plan_acp.pdf", width = 7, height = 3.6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4, 4, 2.5, 1), cex = 0.72)
for (ax in list(c(1, 2), c(1, 3))) {
  plot(co[, ax], pch = 19, cex = 0.5, col = adjustcolor(pal_cl[classe], 0.7),
       xlab = paste0("Axe ", ax[1], " (", pct(ax[1]), " %)"),
       ylab = paste0("Axe ", ax[2], " (", pct(ax[2]), " %)"),
       main = paste0("Classes dans le plan ", ax[1], "-", ax[2]))
  abline(h = 0, v = 0, col = "grey85")
  ctr <- apply(co[, ax], 2, function(v) tapply(v, classe, mean))
  points(ctr, pch = 23, cex = 1.5, bg = pal_cl, col = "black")
}
legend("topright", paste(1:k, noms_classes), pch = 19, col = pal_cl, bty = "n", cex = 0.8)
invisible(dev.off()); options(OutDec = ".")
