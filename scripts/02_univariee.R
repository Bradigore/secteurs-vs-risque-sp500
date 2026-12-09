# =============================================================================
# 02_univariee.R : analyse univariée (chapitre 1 du cours)
# -----------------------------------------------------------------------------
# Entrée  : donnees/traitees/actions.csv (créé par 01_preparation.R)
# Sorties : resultats/02_univariee.txt         chiffres cités
#           resultats/02_atypiques_liste.txt   listes complètes des atypiques
#           figures/univ_*.pdf
# À lancer depuis la racine du projet : Rscript scripts/02_univariee.R
# =============================================================================

rm(list = ls())
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

# Couleurs : une couleur principale (bleu), une couleur d'accent (orange)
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

sink("resultats/02_univariee.txt", split = TRUE)
dim(actions)   # attendu : 483 lignes
str(actions)
summary(actions)

# Libellés courts des secteurs pour les graphiques
court_secteur <- c("Consommation de base" = "Cons. de base",
                   "Consommation discrétionnaire" = "Cons. discrét.",
                   "Énergie" = "Énergie", "Finance" = "Finance", "Immobilier" = "Immobilier",
                   "Industrie" = "Industrie", "Matériaux" = "Matériaux", "Santé" = "Santé",
                   "Services aux collectivités" = "Serv. collectivités",
                   "Services de communication" = "Communication",
                   "Technologies de l'information" = "Tech. information")

# Variables étudiées
actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
supplementaires <- c("rendement", "sharpe", "volatilite", "correlation_marche",
                     "asymetrie", "aplatissement")
noms <- c(beta = "Bêta",
          vol_idio = "Volatilité idiosyncratique (%)",
          perte_max = "Perte maximale (%)",
          sens_taux = "Sensibilité au taux 10 ans (% par point)",
          sens_petrole = "Sensibilité au pétrole",
          sens_dollar = "Sensibilité au dollar",
          rendement = "Rendement annualisé (%)",
          sharpe = "Ratio de Sharpe",
          volatilite = "Volatilité totale (%)",
          correlation_marche = "Corrélation au marché",
          asymetrie = "Asymétrie",
          aplatissement = "Aplatissement")

# 1. Résumés numériques des quantitatives ----
# Même fonction que le TP1, complétée par les déciles D1 et D9
resume <- function(x) round(c(moyenne = mean(x), mediane = median(x), ecart_type = sd(x),
                              quantile(x, c(0, 0.1, 0.25, 0.75, 0.9, 1))), 3)
cat("\n--- Résumés des variables actives ----\n")
print(t(sapply(actions[, actives], resume)))
cat("\n--- Résumés des variables supplémentaires ----\n")
print(t(sapply(actions[, supplementaires], resume)))
cat("\nCapitalisation (milliards de $) :\n"); print(resume(actions$capitalisation))
cat("Part des actions au bêta supérieur à 1 :", round(100 * mean(actions$beta > 1), 1), "%\n")
cat("Part des actions au rendement annualisé négatif :", round(100 * mean(actions$rendement < 0), 1), "%\n")
cat("Part des actions au rendement inférieur au taux sans risque (Sharpe < 0) :",
    round(100 * mean(actions$sharpe < 0), 1), "%\n")
cat("Part des actions à sensibilité au taux négative :", round(100 * mean(actions$sens_taux < 0), 1), "%\n")
cat("Part des actions à sensibilité au dollar négative :", round(100 * mean(actions$sens_dollar < 0), 1), "%\n")

# 2. Valeurs atypiques : moustaches de Tukey ----
# m = Q1 - 1,5 (Q3 - Q1) et M = Q3 + 1,5 (Q3 - Q1)
moustaches <- function(x) {
  Q1 <- unname(quantile(x, 0.25)); Q3 <- unname(quantile(x, 0.75))
  c(m = Q1 - 1.5 * (Q3 - Q1), M = Q3 + 1.5 * (Q3 - Q1))
}
est_atyp <- function(x) { b <- moustaches(x); x < b["m"] | x > b["M"] }
quanti <- c(actives, supplementaires)
atyp <- t(sapply(quanti, function(v) {
  x <- actions[[v]]; b <- moustaches(x)
  c(b, n_bas = sum(x < b["m"]), n_haut = sum(x > b["M"]), pct = 100 * mean(est_atyp(x)))
}))
cat("\n--- Moustaches de Tukey et valeurs au-delà ----\n")
print(round(atyp, 3))
toutes <- rowSums(sapply(actives, function(v) est_atyp(actions[[v]]))) > 0
cat("\nActions atypiques sur au moins une variable active :", sum(toutes), "(",
    round(100 * mean(toutes), 1), "% )\n")

# Répartition par secteur des atypiques des variables actives
rep_secteur <- t(sapply(actives, function(v) table(actions$secteur[est_atyp(actions[[v]])])))
colnames(rep_secteur) <- court_secteur[colnames(rep_secteur)]
cat("\nRépartition par secteur des valeurs atypiques (effectifs) :\n"); print(rep_secteur)
cat("\nPoids de chaque secteur dans l'échantillon (%) :\n")
print(round(100 * prop.table(table(actions$secteur)), 1))

# 3. Les atypiques le restent-ils dans leur secteur ? ----
# Moustaches recalculées à l'intérieur de chaque secteur
atyp_secteur <- sapply(actives, function(v) {
  dedans <- ave(actions[[v]], actions$secteur, FUN = est_atyp) == 1
  glob <- est_atyp(actions[[v]])
  c(global = sum(glob), dans_secteur = sum(dedans), global_et_secteur = sum(glob & dedans),
    pct_restent = round(100 * sum(glob & dedans) / max(sum(glob), 1), 1))
})
cat("\n--- Atypiques globaux qui restent atypiques dans leur secteur ----\n")
print(t(atyp_secteur))
cat("\nMédianes par secteur :\n")
med <- sapply(actives, function(v) tapply(actions[[v]], actions$secteur, median))
print(round(med, 3))

# 4. Figures des quantitatives ----
# Boîtes de Tukey des 6 variables actives (trait orange : moustaches m et M)
court <- c(beta = "Bêta", vol_idio = "Volatilité\nidiosyncr. (%)", perte_max = "Perte\nmaximale (%)",
           sens_taux = "Sensibilité\nau taux", sens_petrole = "Sensibilité\nau pétrole",
           sens_dollar = "Sensibilité\nau dollar")
pdf("figures/univ_box.pdf", width = 7, height = 2.5)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 6), mar = c(1, 2.8, 3.2, 0.3), cex = 0.75)
for (v in actives) {
  boxplot(actions[[v]], col = col_clair, border = col_princ, main = court[v],
          cex.main = 0.85, cex = 0.5)
  abline(h = atyp[v, c("m", "M")], col = col_accent, lwd = 1.2, lty = 2)
}
invisible(dev.off()); options(OutDec = ".")

# Histogrammes des 6 variables actives
pdf("figures/univ_hist.pdf", width = 7, height = 4.5)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(2, 3), mar = c(4, 4, 2.5, 1))
for (v in actives) hist(actions[[v]], breaks = 30, col = col_clair, border = col_princ,
                        main = noms[v], xlab = noms[v], ylab = "Effectif", cex.main = 0.85)
invisible(dev.off()); options(OutDec = ".")

# Boîtes par secteur des variables clés (horizontales : 11 secteurs)
ordre <- names(sort(tapply(actions$beta, actions$secteur, median)))
sec_ord <- factor(actions$secteur, levels = ordre)
pdf("figures/univ_box_secteur.pdf", width = 7, height = 6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(2, 2), mar = c(4, 8.5, 2.5, 0.8), cex = 0.7)
for (v in c("beta", "vol_idio", "sens_taux", "sens_petrole")) {
  boxplot(actions[[v]] ~ sec_ord, horizontal = TRUE, las = 1, col = col_clair,
          border = col_princ, names = court_secteur[ordre], main = gsub("\n", " ", court[v]),
          xlab = noms[v], ylab = "", cex = 0.4)
  abline(v = median(actions[[v]]), col = col_accent, lty = 2)
}
invisible(dev.off()); options(OutDec = ".")

# Variables supplémentaires : rendement et Sharpe ; asymétrie et aplatissement
pdf("figures/univ_supplementaires.pdf", width = 7, height = 4.5)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
for (v in c("rendement", "sharpe", "asymetrie", "aplatissement"))
  hist(actions[[v]], breaks = 40, col = col_clair, border = col_princ,
       main = noms[v], xlab = noms[v], ylab = "Effectif", cex.main = 0.9)
invisible(dev.off()); options(OutDec = ".")

# 5. Variables qualitatives ----
for (v in c("secteur", "classe_cap", "anciennete")) {
  tab <- table(actions[[v]])
  cat("\n---", v, "----\n")
  print(addmargins(tab)); print(round(100 * prop.table(tab), 1))
}
# Deux lectures possibles des « seuils » : le min et le max observés dans
# chaque classe (ci-dessous), et les quantiles d'ordre 1/3 et 2/3 calculés par
# quantile() (définition par défaut de R, interpolation entre deux valeurs
# observées), qui sont les bornes réellement utilisées par cut() dans
# 01_preparation.R. Le rapport cite ces quantiles, seule définition retenue.
cat("\nMinimum et maximum observés dans chaque classe de capitalisation (milliards de $) :\n")
print(round(sapply(split(actions$capitalisation, actions$classe_cap), range), 1))
cat("Seuils des terciles = quantiles d'ordre 1/3 et 2/3 (bornes utilisées par cut()) :\n")
print(round(quantile(actions$capitalisation, c(1/3, 2/3)), 1))

pdf("figures/univ_quali.pdf", width = 7, height = 3.6)
options(OutDec = ",")                 # virgule décimale dans les graphiques
layout(matrix(c(1, 1, 2, 3), 1), widths = c(2, 2, 1.5, 1.5))
par(mar = c(4, 8.5, 2.5, 0.5), cex = 0.7)
tab_s <- sort(table(actions$secteur))
barplot(tab_s, horiz = TRUE, las = 1, col = col_clair, border = col_princ,
        names.arg = court_secteur[names(tab_s)], main = "Secteur GICS", xlab = "Effectif")
par(mar = c(7.5, 4, 2.5, 0.5))
barplot(table(actions$classe_cap), col = col_clair, border = col_princ, las = 2,
        names.arg = c("Basse", "Moyenne", "Haute"), main = "Capitalisation", ylab = "Effectif", cex.main = 0.9)
barplot(table(actions$anciennete), col = col_clair, border = col_princ, las = 2,
        names.arg = c("Avant 2013", "2013-2022", "2023 ou après"),
        main = "Entrée\ndans l'indice", ylab = "Effectif", cex.main = 0.9)
invisible(dev.off()); options(OutDec = ".")

# 5b. Exemples chiffrés pour expliquer les notions dans le rapport ----
# Quelques sociétés connues, de secteurs différents, pour illustrer chaque
# indicateur sur un cas concret (lecteur sans formation en finance)
exemples <- c("AAPL", "NVDA", "MSFT", "JPM", "XOM", "KO", "PG", "NEE", "UNH")
cat("\n--- Exemples pour illustrer les indicateurs ----\n")
print(cbind(actions[exemples, c("societe", "secteur")],
            round(actions[exemples, c("rendement", "volatilite", "beta", "vol_idio",
                                      "correlation_marche", "perte_max", "sharpe",
                                      "sens_taux", "sens_petrole", "sens_dollar")], 2)))

sink()

# 6. Listes complètes des atypiques (hors rapport) ----
sink("resultats/02_atypiques_liste.txt")
for (v in actives) {
  cat("\n---", noms[v], ": valeurs au-delà des moustaches ---\n")
  a <- actions[est_atyp(actions[[v]]), c("societe", "secteur", v)]
  print(a[order(a[[v]], decreasing = TRUE), ])
}
sink()
