# =============================================================================
# 09_hors_echantillon.R : contrôles de la partie 7 du rapport
# -----------------------------------------------------------------------------
# La comparaison « même secteur / même classe » de 08_diversification.R est en
# partie circulaire : les classes sont construites sur des indicateurs estimés
# avec les MÊMES rendements que ceux dont on mesure ensuite les corrélations.
# Trois contrôles, tous descriptifs (pas de prévision, pas de backtest) :
#  1. Hors échantillon : les 6 variables actives sont réestimées sur 2023-2024
#     seulement, la classification est refaite avec la même règle (CAH Ward,
#     choix de k par le plus grand saut de hauteur hors fusion finale, puis
#     k-means initialisé aux centres de la CAH) ; les corrélations entre
#     actions sont mesurées sur 2025 seulement. Secteur et classes sont alors
#     tous deux fixés AVANT la période où l'on mesure les corrélations.
#  2. Référence du hasard : permutations des étiquettes de classe (effectifs
#     conservés) pour la corrélation résiduelle « même classe, autre secteur »
#     et pour la part d'actions « hors secteur ».
#  3. V de Cramér comparés sur des tableaux de même taille.
# Entrées : donnees/traitees/actions.csv, rendements_journaliers.rds,
#           classes.rds, donnees/brut/yahoo/ (indice, taux, pétrole, dollar)
# Sorties : resultats/09_hors_echantillon.txt, figures/rob_permutations.pdf
# À lancer depuis la racine du projet : Rscript scripts/09_hors_echantillon.R
# =============================================================================

rm(list = ls())
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)
col_princ <- "#1F4E79"; col_clair <- "#BDD7EE"; col_accent <- "#C55A11"
jours_an <- 252
fin_p1 <- as.Date("2024-12-31")    # période 1 : 2023-2024 (construction des classes)
debut_p2 <- as.Date("2025-01-01")  # période 2 : 2025 (mesure des corrélations)

# Fonctions (mêmes définitions que 01_preparation.R et 07_classification.R) ----
lire_prix <- function(t) {
  d <- read.csv(file.path("donnees/brut/yahoo", paste0(gsub("[^A-Za-z0-9-]", "_", t), ".csv")))
  d$date <- as.Date(d$date)
  d[!is.na(d$cloture_ajustee), c("date", "cloture_ajustee")]
}
rendements <- function(p) p[-1] / p[-length(p)] - 1
hebdo <- function(dates, p) {                 # dernier prix de chaque semaine ISO
  sem <- format(dates, "%G-%V")
  derniers <- tapply(seq_along(sem), sem, max)
  setNames(p[derniers], names(derniers))
}
source("scripts/fonctions.R")   # eta2() et virgule()
cramer <- function(x, y) {
  t <- table(x, y)
  chi <- suppressWarnings(chisq.test(t))$statistic
  unname(sqrt(chi / (sum(t) * (min(dim(t)) - 1))))
}

# 0. Import ----
actions <- read.csv("donnees/traitees/actions.csv", row.names = "ticker")
R <- readRDS("donnees/traitees/rendements_journaliers.rds")   # 751 jours x 483 actions
R <- R[, rownames(actions)]
cl <- readRDS("donnees/traitees/classes.rds")
classe_tot <- cl$classe[match(rownames(actions), cl$ticker)]  # classes 2023-2025 (07)
noms_tot <- c("1" = "Suiveuses du marché", "2" = "Chahutées", "3" = "Calmes",
              "4" = "Très risquées", "5" = "Pétrolières")
secteur <- actions$secteur
n <- ncol(R)

sink("resultats/09_hors_echantillon.txt", split = TRUE)
dim(R)   # attendu : 751 483
stopifnot(!anyNA(R), !anyNA(classe_tot))

dates_r <- as.Date(rownames(R))     # date de fin de chaque rendement journalier
indice <- lire_prix("^GSPC")
p_m <- setNames(indice$cloture_ajustee, format(indice$date))
r_m <- rendements(p_m)[rownames(R)]
stopifnot(!anyNA(r_m))
p1 <- dates_r <= fin_p1
p2 <- dates_r >= debut_p2
cat("Rendements journaliers : période 1 (2023-2024) =", sum(p1),
    "; période 2 (2025) =", sum(p2), "\n")

# 1. Variables actives réestimées sur 2023-2024 ----
# Prix reconstitués à partir des rendements (base 1 au 03/01/2023) : même
# perte maximale et mêmes rendements hebdomadaires qu'avec les prix ajustés.
dates_prix <- c(indice$date[1], dates_r)
stopifnot(identical(format(dates_prix), format(indice$date)))
garde_prix <- dates_prix <= fin_p1
macro_h <- function(t) {             # série hebdomadaire d'un facteur, période 1
  d <- lire_prix(t); d <- d[d$date <= fin_p1, ]
  hebdo(d$date, d$cloture_ajustee)
}
h_ind <- hebdo(dates_prix[garde_prix], p_m[garde_prix])
h_tnx <- macro_h("^TNX"); h_oil <- macro_h("CL=F"); h_usd <- macro_h("DX-Y.NYB")
semaines <- sort(Reduce(intersect, list(names(h_ind), names(h_tnx), names(h_oil), names(h_usd))))
d_taux <- diff(h_tnx[semaines]); r_oil <- rendements(h_oil[semaines])
r_usd <- rendements(h_usd[semaines]); r_m_h <- rendements(h_ind[semaines])
cat("Rendements hebdomadaires en période 1 :", length(d_taux), "\n")

indic_p1 <- function(r_all) {
  r <- r_all[p1]
  modele <- lm(r ~ r_m[p1])                         # modèle de marché journalier
  p <- cumprod(c(1, 1 + r_all))[garde_prix]
  r_h <- rendements(hebdo(dates_prix[garde_prix], p)[semaines])
  mf <- coef(lm(r_h ~ r_m_h + d_taux + r_oil + r_usd))  # régression multifactorielle
  c(beta = unname(coef(modele)[2]),
    vol_idio = 100 * sd(residuals(modele)) * sqrt(jours_an),
    perte_max = -100 * min(p / cummax(p) - 1),
    sens_taux = 100 * unname(mf["d_taux"]),
    sens_petrole = unname(mf["r_oil"]),
    sens_dollar = unname(mf["r_usd"]))
}
X1 <- t(apply(R, 2, indic_p1))
actives <- colnames(X1)
cat("\n--- Variables actives sur 2023-2024 : résumé ----\n")
dim(X1); print(summary(X1))
cat("\nCorrélation de chaque variable (2023-2024) avec sa valeur sur 2023-2025 :\n")
print(round(sapply(actives, function(v) cor(X1[, v], actions[[v]])), 2))

# 2. Classification sur 2023-2024, même règle qu'en 07 ----
Z1 <- scale(X1)
r2_partition <- function(Z, g) {
  totale <- sum(scale(Z, scale = FALSE)^2)
  intra <- sum(sapply(split(as.data.frame(Z), g), function(x) sum(scale(as.matrix(x), scale = FALSE)^2)))
  1 - intra / totale
}
cah1 <- hclust(dist(Z1), method = "ward.D2")
h10 <- rev(tail(cah1$height, 10))
sauts <- -diff(h10)            # sauts[j] : saut sous la coupe en j + 1 classes
cat("\n--- CAH sur 2023-2024 : hauteurs des 10 dernières fusions ----\n")
print(round(h10, 2)); cat("Sauts :\n"); print(round(sauts, 2))
r2_k <- sapply(1:10, function(k) r2_partition(Z1, cutree(cah1, k)))
print(round(data.frame(k = 1:10, R2_CAH = r2_k, gain = c(NA, diff(r2_k))), 3), row.names = FALSE)
# Règle de 07 : plus grand saut de hauteur après la fusion finale (2 -> 1)
k1 <- which.max(sauts[-1]) + 2
cat("Nombre de classes retenu par la règle :", k1, "\n")
cl_cah1 <- cutree(cah1, k1)
km1 <- kmeans(Z1, centers = apply(Z1, 2, function(v) tapply(v, cl_cah1, mean)), iter.max = 100)
classe1 <- km1$cluster
cat("R^2 après consolidation k-means :", round(km1$betweenss / km1$totss, 3), "\n")

# Les classes de 2023-2024 ressemblent-elles à celles de 2023-2025 ?
cat("\n--- Classes 2023-2024 (colonnes) contre classes 2023-2025 (lignes) ----\n")
tab12 <- table(complete = noms_tot[as.character(classe_tot)], p1 = classe1)
print(addmargins(tab12))
cat("V de Cramér entre les deux partitions :", round(cramer(classe_tot, classe1), 3), "\n")
# Nom de chaque nouvelle classe : la classe 2023-2025 la plus représentée
noms1 <- setNames(rownames(tab12)[apply(tab12, 2, which.max)], colnames(tab12))
cat("Nom donné à chaque classe 2023-2024 (classe 2023-2025 majoritaire) :\n"); print(noms1)
cat("Actions dans la classe 2023-2025 correspondant au nom de leur classe 2023-2024 :",
    round(100 * mean(noms1[as.character(classe1)] == noms_tot[as.character(classe_tot)]), 1), "%\n")
cat("Moyennes des variables actives (2023-2024) par classe :\n")
moy1 <- aggregate(as.data.frame(X1), list(classe = classe1), mean)
moy1$effectif <- as.vector(table(classe1))
print(round(moy1, 2), row.names = FALSE)
cat("\nV de Cramér classes 2023-2024 x secteur :", round(cramer(classe1, secteur), 3),
    "(classes 2023-2025 x secteur :", round(cramer(classe_tot, secteur), 3), ")\n")

# 3. Corrélations entre actions mesurées sur 2025 ----
residus <- function(Rp, rm) {        # résidus du modèle de marché, colonne par colonne
  b <- apply(Rp, 2, function(r) cov(r, rm) / var(rm))
  scale(Rp, scale = FALSE) - outer(rm - mean(rm), b)
}
haut <- upper.tri(diag(n))
ordre <- c("Même secteur et même classe", "Même secteur, autre classe",
           "Même classe, autre secteur", "Ni l'un ni l'autre")
meme_s <- outer(secteur, secteur, "==")[haut]
ss <- outer(as.character(secteur), as.character(secteur), function(a, b) ifelse(a == b, a, ""))[haut]

tableau_paires <- function(C_brut, C_res, cls, titre) {
  rb <- C_brut[haut]; re <- C_res[haut]
  meme_c <- outer(cls, cls, "==")[haut]
  type <- factor(ifelse(meme_s & meme_c, ordre[1], ifelse(meme_s, ordre[2],
                 ifelse(meme_c, ordre[3], ordre[4]))), levels = ordre)
  cat("\n---", titre, "----\n")
  print(data.frame(paires = as.vector(table(type)), brut = round(tapply(rb, type, mean), 3),
                   residus = round(tapply(re, type, mean), 3)))
  m_s <- mean(re[meme_s]); m_c <- mean(re[meme_c & !meme_s])
  cat("Résidus : même secteur =", round(m_s, 3), "; même classe, autre secteur =", round(m_c, 3),
      "; ni l'un ni l'autre =", round(mean(re[!meme_s & !meme_c]), 3), "\n")
  cc <- outer(cls, cls, function(a, b) ifelse(a == b, a, 0))[haut]
  sel <- meme_c & !meme_s
  par_classe <- tapply(re[sel], cc[sel], mean)
  cat("Détail par classe (même classe, autre secteur) : moyenne et nombre de paires\n")
  print(rbind(moyenne = round(par_classe, 3), paires = table(cc[sel])))
  # Détail symétrique : chaque secteur, sur ses paires de classes différentes
  sel_s <- meme_s & !meme_c
  par_secteur <- tapply(re[sel_s], ss[sel_s], mean)
  cat("Détail par secteur (même secteur, autre classe) : moyenne et nombre de paires\n")
  print(data.frame(moyenne = round(par_secteur, 3), paires = as.vector(table(ss[sel_s])[names(par_secteur)]))[
    order(-par_secteur), ])
  par_secteur_tout <- tapply(re[meme_s], ss[meme_s], mean)
  par_classe_tout <- tapply(re[meme_c], cc[meme_c], mean)
  cat("Moyennes NON pondérées par le nombre de paires (chaque classe ou secteur compte pour un) :\n")
  cat("  même classe, autre secteur =", round(mean(par_classe), 3),
      "; même secteur, autre classe =", round(mean(par_secteur), 3), "\n")
  cat("  même classe (toutes paires) =", round(mean(par_classe_tout), 3),
      "; même secteur (toutes paires) =", round(mean(par_secteur_tout), 3), "\n")
  invisible(c(secteur = m_s, classe = m_c))
}

R2 <- R[p2, ]; rm2 <- r_m[p2]
C2_brut <- cor(R2); C2_res <- cor(residus(R2, rm2))
hors_ech <- tableau_paires(C2_brut, C2_res, classe1,
  "HORS ÉCHANTILLON : classes 2023-2024, corrélations 2025")
tableau_paires(C2_brut, C2_res, classe_tot,
  "Pour comparaison : classes 2023-2025 (incluent 2025), corrélations 2025")
C_brut <- cor(R); C_res <- cor(residus(R, r_m))
tableau_paires(C_brut, C_res, classe_tot,
  "Rappel de 08 : classes 2023-2025, corrélations 2023-2025")

# 4. Références du hasard : permutations [hors cours] ----
# On mélange au hasard les étiquettes (classes, ou secteurs) entre les
# actions, en gardant la taille de chaque groupe, et on recalcule la
# statistique. On obtient ainsi sa distribution « si les étiquettes ne
# voulaient rien dire ». Avec B tirages, si aucun n'atteint la valeur
# observée, la p-valeur n'est pas nulle : elle vaut au plus 1/(B + 1).
B <- 2000
resume_perm <- function(obs, nul, titre, bas = FALSE, k = 1, d = 3) {
  extr <- if (bas) sum(nul <= obs) else sum(nul >= obs)
  cat(titre, ": observé =", round(k * obs, d), "; hasard : moyenne =", round(k * mean(nul), d),
      ", intervalle 95 % = [", round(k * quantile(nul, 0.025), d), ";",
      round(k * quantile(nul, 0.975), d), "],", if (bas) "minimum =" else "maximum =",
      round(k * (if (bas) min(nul) else max(nul)), d),
      "; tirages au moins aussi extrêmes :", extr, "sur", length(nul),
      if (extr == 0) paste0("; p-valeur <= 1/", length(nul) + 1, " = ", signif(1 / (length(nul) + 1), 2))
      else paste("; p-valeur =", signif((1 + extr) / (length(nul) + 1), 2)), "\n")
}
# Corrélation moyenne des résidus sur les paires « même classe, autre
# secteur » (quoi = "classe") ou « même secteur, autre classe » (quoi = "secteur")
moy_paires <- function(C_res, s, c, quoi) {
  ms <- outer(s, s, "==")[haut]; mc <- outer(c, c, "==")[haut]
  mean(C_res[haut][if (quoi == "classe") mc & !ms else ms & !mc])
}
cat("\n--- Permutations (", B, "tirages, effectifs des groupes conservés) ----\n")
cat("Paires « même classe, autre secteur » (on mélange les classes) :\n")
set.seed(2025)
nul_tot <- replicate(B, moy_paires(C_res, secteur, sample(classe_tot), "classe"))
resume_perm(moy_paires(C_res, secteur, classe_tot, "classe"), nul_tot, "  2023-2025, classes 2023-2025")
set.seed(2025)
nul_p2 <- replicate(B, moy_paires(C2_res, secteur, sample(classe1), "classe"))
resume_perm(moy_paires(C2_res, secteur, classe1, "classe"), nul_p2, "  2025, classes 2023-2024")
cat("Paires « même secteur, autre classe » (on mélange les secteurs) :\n")
set.seed(2025)
nul_s_tot <- replicate(B, moy_paires(C_res, sample(secteur), classe_tot, "secteur"))
resume_perm(moy_paires(C_res, secteur, classe_tot, "secteur"), nul_s_tot, "  2023-2025, classes 2023-2025")
set.seed(2025)
nul_s_p2 <- replicate(B, moy_paires(C2_res, sample(secteur), classe1, "secteur"))
resume_perm(moy_paires(C2_res, secteur, classe1, "secteur"), nul_s_p2, "  2025, classes 2023-2024")

# Part des actions hors de la classe majoritaire de leur secteur
part_hors <- function(cls) {
  tab <- table(secteur, cls)
  1 - sum(apply(tab, 1, max)) / length(cls)
}
cat("\nPart des actions hors de la classe majoritaire de leur secteur (en %, on mélange les classes) :\n")
set.seed(2025)
nul_hors <- replicate(B, part_hors(sample(classe_tot)))
obs_hors <- part_hors(classe_tot)
resume_perm(obs_hors, nul_hors, "  classes 2023-2025", bas = TRUE, k = 100, d = 1)
set.seed(2025)
resume_perm(part_hors(classe1), replicate(B, part_hors(sample(classe1))),
            "  classes 2023-2024", bas = TRUE, k = 100, d = 1)

# Moyenne des eta^2 des 6 variables actives avec le secteur (le « 29 % ») :
# eta^2 = variance inter / variance totale (même valeur que anova(lm(y ~ secteur)))
eta2_rapide <- function(y, g) {
  m <- tapply(y, g, mean); nk <- tapply(y, g, length)
  sum(nk * (m - mean(y))^2) / sum((y - mean(y))^2)
}
Y <- actions[, actives]
moy_eta2 <- function(g) mean(sapply(Y, eta2_rapide, g = g))
obs_eta <- moy_eta2(secteur)
stopifnot(abs(eta2_rapide(Y$beta, secteur) - eta2(Y$beta, secteur)) < 1e-12)
cat("\nMoyenne des eta^2 des 6 variables actives avec le secteur (en %, on mélange les secteurs) :\n")
set.seed(2025)
nul_eta <- replicate(B, moy_eta2(sample(secteur)))
resume_perm(obs_eta, nul_eta, "  secteur", k = 100, d = 1)
cat("  Référence théorique (k - 1)/(n - 1) =", round(100 * 10 / (n - 1), 1), "%\n")

# 4 bis. Le 0,13 sans la classe des calmes ----
cat("\n--- Paires « même classe, autre secteur » : avec et sans la classe des calmes ----\n")
sans_calmes <- function(C_res, cls, noms, titre) {
  ms <- meme_s; mc <- outer(cls, cls, "==")[haut]
  cc <- outer(cls, cls, function(a, b) ifelse(a == b, a, 0))[haut]
  sel <- mc & !ms
  calme <- sel & noms[as.character(cc)] %in% "Calmes"
  cat(titre, ": toutes classes =", round(mean(C_res[haut][sel]), 3),
      "; sans les calmes =", round(mean(C_res[haut][sel & !calme]), 3),
      "; calmes seules =", round(mean(C_res[haut][calme]), 3),
      "; part des paires venant des calmes =", round(100 * mean(calme[sel]), 1), "%\n")
}
sans_calmes(C_res, classe_tot, noms_tot, "2023-2025, classes 2023-2025")
sans_calmes(C2_res, classe1, noms1, "2025, classes 2023-2024 (hors échantillon)")
cat("Sensibilité moyenne au taux 10 ans par classe (% par point de taux) :\n")
print(round(tapply(actions$sens_taux, noms_tot[as.character(classe_tot)], mean), 2))
cat("Idem, classes et sensibilités 2023-2024 :\n")
print(round(tapply(X1[, "sens_taux"], noms1[as.character(classe1)], mean), 2))

# 4 ter. Le lien commun des calmes vient-il du taux ? ----
# Rendements HEBDOMADAIRES 2023-2025 (fréquence des sensibilités). Deux
# régressions pour chaque action : (A) sur le marché seul ; (B) sur le marché
# et la variation du taux 10 ans. Si la corrélation des résidus entre calmes
# de secteurs différents baisse nettement de (A) à (B), c'est que ce lien
# commun passe par le taux.
cat("\n--- Corrélation des résidus hebdomadaires : marché seul (A) contre marché + taux (B) ----\n")
h_ind_t <- hebdo(dates_prix, p_m)
fac_t <- lapply(c(tnx = "^TNX", oil = "CL=F", usd = "DX-Y.NYB"),
                function(t) { d <- lire_prix(t); hebdo(d$date, d$cloture_ajustee) })
sem_t <- sort(Reduce(intersect, c(list(names(h_ind_t)), lapply(fac_t, names))))
prix_r <- apply(R, 2, function(r) cumprod(c(1, 1 + r)))
W <- apply(prix_r, 2, function(p) rendements(hebdo(dates_prix, p)[sem_t]))
rmw <- rendements(h_ind_t[sem_t]); dtw <- diff(fac_t$tnx[sem_t])
cat("Rendements hebdomadaires :", nrow(W), "semaines x", ncol(W), "actions\n")
CA <- cor(residuals(lm(W ~ rmw)))
CB <- cor(residuals(lm(W ~ rmw + dtw)))
mc_t <- outer(classe_tot, classe_tot, "==")[haut]
cc_t <- outer(classe_tot, classe_tot, function(a, b) ifelse(a == b, a, 0))[haut]
types <- list("Calmes, même classe, autre secteur" = mc_t & !meme_s & cc_t == 3,
              "Autres classes, même classe, autre secteur" = mc_t & !meme_s & cc_t != 3,
              "Même secteur" = meme_s,
              "Ni l'un ni l'autre" = !mc_t & !meme_s)
stopifnot(noms_tot["3"] == "Calmes")
print(round(t(sapply(types, function(sel) c(paires = sum(sel), A_marche = mean(CA[haut][sel]),
                                         B_marche_taux = mean(CB[haut][sel])))), 3))

# 5. V de Cramér sur des tableaux de même taille ----
# V = sqrt(khi2 / (n (min(lignes, colonnes) - 1))). Pour comparer le secteur
# (11 modalités) et les classes (k modalités) à des groupes de corrélation,
# on coupe la CAH en k groupes : les deux tableaux (k x 11 et k x k) ont alors
# le même min(lignes, colonnes) - 1 = k - 1.
cat("\n--- V de Cramér à tableaux de même taille ----\n")
cah_c <- hclust(as.dist(sqrt(2 * (1 - C_brut))), method = "ward.D2")
for (g in c(11, 5)) {
  gr <- cutree(cah_c, g)
  cat("2023-2025, CAH coupée en", g, "groupes : V avec le secteur =", round(cramer(gr, secteur), 3),
      "(tableau", g, "x 11) ; V avec les classes =", round(cramer(gr, classe_tot), 3),
      "(tableau", g, "x 5)", if (g == 5) "-> comparables" else "-> NON comparables", "\n")
}
cah_c2 <- hclust(as.dist(sqrt(2 * (1 - C2_brut))), method = "ward.D2")
gr2 <- cutree(cah_c2, k1)
cat("HORS ÉCHANTILLON : CAH sur les corrélations 2025 coupée en", k1,
    "groupes : V avec le secteur =", round(cramer(gr2, secteur), 3),
    "; V avec les classes 2023-2024 =", round(cramer(gr2, classe1), 3), "\n")
gr2_11 <- cutree(cah_c2, 11)
cat("(Même CAH coupée en 11 groupes, non comparable : secteur =", round(cramer(gr2_11, secteur), 3),
    "; classes 2023-2024 =", round(cramer(gr2_11, classe1), 3), ")\n")

sink()

saveRDS(data.frame(ticker = rownames(actions), classe_p1 = classe1,
                   nom_classe_p1 = noms1[as.character(classe1)]),
        "donnees/traitees/classes_2023_2024.rds")

# 6. Figure : valeurs observées face au hasard ----
pdf("figures/rob_permutations.pdf", width = 7, height = 5.4)
options(OutDec = ",")                 # virgule décimale dans les graphiques
par(mfrow = c(2, 2), mar = c(4.2, 3.8, 3, 0.6), cex = 0.62)
trace <- function(nul, obs, titre, xlab, d = 3, unite = "") {   # d : décimales, comme dans le rapport
  hist(nul, breaks = 30, col = col_clair, border = col_princ, main = titre, xlab = xlab,
       ylab = "Nombre de tirages", xlim = range(c(nul, obs)) + c(-0.01, 0.01) * diff(range(c(nul, obs))),
       axes = FALSE)
  at <- pretty(range(c(nul, obs))); axis(1, at = at, labels = virgule(at)); axis(2)
  abline(v = obs, col = col_accent, lwd = 2)
  mtext(paste0("observé : ", formatC(obs, format = "f", digits = d, decimal.mark = ","), unite), side = 3, line = 0.1, cex = 0.6, col = col_accent)
}
trace(nul_tot, moy_paires(C_res, secteur, classe_tot, "classe"),
      "Même classe, autre secteur (2023-2025)", "Corrélation moyenne des résidus")
trace(nul_p2, moy_paires(C2_res, secteur, classe1, "classe"),
      "Même classe, autre secteur (hors échantillon, 2025)", "Corrélation moyenne des résidus")
trace(100 * nul_hors, 100 * obs_hors, "Hors de la classe majoritaire du secteur",
      "Part des actions (%)", d = 1, unite = " %")
trace(100 * nul_eta, 100 * obs_eta, "Part des écarts expliquée par le secteur",
      "Moyenne des eta² des 6 variables (%)", d = 1, unite = " %")
invisible(dev.off()); options(OutDec = ".")
