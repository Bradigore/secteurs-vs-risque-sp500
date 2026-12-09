# =============================================================================
# 08_diversification.R : diversifier par secteur suffit-il ? (angle finance)
# -----------------------------------------------------------------------------
# 1. CAH sur la distance de corrélation d = sqrt(2 (1 - rho)) entre les séries
#    de rendements journaliers : prolongement de la remarque du cours (les
#    k-means n'utilisent que la distance euclidienne). Pour des séries
#    centrées-réduites, d est proportionnelle à la distance euclidienne, donc
#    la méthode de Ward reste applicable.
# 2. Corrélation moyenne entre deux actions selon qu'elles partagent leur
#    secteur, leur classe de risque (07_classification.R), les deux ou aucun ;
#    sur les rendements bruts puis sur les résidus du modèle de marché.
# Étude descriptive : pas de backtest, pas de recommandation d'investissement.
# Entrées : donnees/traitees/actions.csv, rendements_journaliers.rds,
#           classes.rds, donnees/brut/yahoo/_GSPC.csv
# Sorties : resultats/08_diversification.txt, figures/div_correlations.pdf
# À lancer depuis la racine du projet : Rscript scripts/08_diversification.R
# =============================================================================

rm(list = ls())
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)
col_princ <- "#1F4E79"; col_clair <- "#BDD7EE"; col_accent <- "#C55A11"

# 0. Import ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
R <- readRDS("donnees/traitees/rendements_journaliers.rds")   # 751 jours x 483 actions
cl <- readRDS("donnees/traitees/classes.rds")
R <- R[, rownames(actions)]
classe <- cl$classe[match(rownames(actions), cl$ticker)]
secteur <- actions$secteur

sink("resultats/08_diversification.txt", split = TRUE)
dim(R)   # attendu : 751 483
stopifnot(!anyNA(R), !anyNA(classe))

# Rendements journaliers de l'indice, aux mêmes dates
ind <- read.csv("donnees/brut/yahoo/_GSPC.csv")
p <- setNames(ind$cloture_ajustee, ind$date)
p <- p[!is.na(p)]
r_m <- (p[-1] / p[-length(p)] - 1)[rownames(R)]
stopifnot(!anyNA(r_m))

# Résidus du modèle de marché (régression simple de chaque action sur l'indice)
beta <- apply(R, 2, function(r) cov(r, r_m) / var(r_m))
E <- scale(R, scale = FALSE) - outer(r_m - mean(r_m), beta)   # r - alpha - beta r_m
cat("Écart maximal avec les bêtas de actions.csv :",
    signif(max(abs(beta - actions$beta)), 3), "\n")

C_brut <- cor(R)
C_res  <- cor(E)

# 1. Corrélation moyenne par type de paire ----
haut <- upper.tri(C_brut)
meme_s <- outer(secteur, secteur, "==")[haut]
meme_c <- outer(classe, classe, "==")[haut]
type <- ifelse(meme_s & meme_c, "Même secteur et même classe",
        ifelse(meme_s, "Même secteur, autre classe",
        ifelse(meme_c, "Même classe, autre secteur", "Ni l'un ni l'autre")))
ordre <- c("Même secteur et même classe", "Même secteur, autre classe",
           "Même classe, autre secteur", "Ni l'un ni l'autre")
type <- factor(type, levels = ordre)
rb <- C_brut[haut]; re <- C_res[haut]

resume <- function(groupe) data.frame(
  paires = as.vector(table(groupe)[levels(groupe)]),
  brut = round(tapply(rb, groupe, mean), 3),
  residus = round(tapply(re, groupe, mean), 3))
cat("\n--- Corrélation moyenne entre deux actions (rendements journaliers) ----\n")
print(resume(type))
cat("\nRegroupements demandés :\n")
g2 <- factor(ifelse(meme_s, "Même secteur", ifelse(meme_c, "Même classe, autre secteur",
                                                   "Ni l'un ni l'autre")),
             levels = c("Même secteur", "Même classe, autre secteur", "Ni l'un ni l'autre"))
print(resume(g2))
g3 <- factor(ifelse(meme_c, "Même classe", "Autre classe"))
print(resume(g3))
cat("Ensemble des paires :", length(rb), "; corrélation moyenne brute =", round(mean(rb), 3),
    "; résidus =", round(mean(re), 3), "\n")

# Détail par classe (même classe, autre secteur, résidus)
cat("\nRésidus, paires de même classe et de secteurs différents, par classe :\n")
cc <- outer(classe, classe, function(a, b) ifelse(a == b, a, 0))[haut]
sel <- meme_c & !meme_s
print(round(tapply(re[sel], cc[sel], mean), 3))
cat("Résidus, paires de même secteur, par secteur :\n")
ss <- outer(as.character(secteur), as.character(secteur),
            function(a, b) ifelse(a == b, a, ""))[haut]
print(round(sort(tapply(re[meme_s], ss[meme_s], mean), decreasing = TRUE), 3))

# 2. CAH sur la distance de corrélation ----
d <- as.dist(sqrt(2 * (1 - C_brut)))
cah <- hclust(d, method = "ward.D2")
cramer <- function(x, y) {
  t <- table(x, y)
  chi <- suppressWarnings(chisq.test(t))$statistic
  unname(sqrt(chi / (sum(t) * (min(dim(t)) - 1))))
}
g11 <- cutree(cah, 11); g5 <- cutree(cah, 5)
cat("\n--- CAH (Ward) sur la distance de corrélation des rendements bruts ----\n")
cat("Coupée en 11 groupes : V de Cramér avec le secteur =", round(cramer(g11, secteur), 3),
    "; avec les classes de risque =", round(cramer(g11, classe), 3), "\n")
cat("Coupée en 5 groupes : V de Cramér avec le secteur =", round(cramer(g5, secteur), 3),
    "; avec les classes de risque =", round(cramer(g5, classe), 3), "\n")
cat("Rappel : V classes de risque x secteur =", round(cramer(classe, secteur), 3), "\n")
cat("\nTableau groupes de corrélation (11) x secteurs :\n")
print(table(groupe = g11, droplevels(as.factor(secteur))))
maj <- apply(table(g11, secteur), 1, max)
cat("Part des actions dans le secteur majoritaire de leur groupe :",
    round(100 * sum(maj) / length(g11), 1), "%\n")

sink()

# 3. Figure : distribution des corrélations par type de paire ----
lab <- c("Même secteur\net classe", "Même secteur\nseulement",
         "Même classe\nseulement", "Ni l'un\nni l'autre")
source("scripts/fonctions.R")   # eta2() et virgule()
pdf("figures/div_correlations.pdf", width = 7, height = 3.3)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(1, 2), mar = c(4.5, 4, 2.5, 0.8), cex = 0.7)
for (v in list(list(rb, "Rendements bruts"), list(re, "Résidus du modèle de marché"))) {
  boxplot(v[[1]] ~ type, names = lab, col = col_clair, border = col_princ, outline = FALSE,
          main = v[[2]], xlab = "", ylab = "Corrélation entre deux actions",
          axes = FALSE, ylim = c(-0.3, 0.9))
  mtext(lab, side = 1, at = 1:4, line = 1.8, cex = 0.58)
  at <- seq(-0.2, 0.8, 0.2); axis(2, at = at, labels = virgule(at)); box()
  points(1:4, tapply(v[[1]], type, mean), pch = 18, col = col_accent, cex = 1.4)
  abline(h = 0, col = "grey70", lty = 3)
}
invisible(dev.off()); options(OutDec = ".")
