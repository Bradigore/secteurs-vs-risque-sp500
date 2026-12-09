# =============================================================================
# 01_preparation.R : indicateurs de risque et de rendement, règles d'exclusion
# -----------------------------------------------------------------------------
# Entrées  : donnees/brut/ (créé par 00_telechargement.R)
# Sorties  : donnees/traitees/actions.csv           une ligne par action
#            donnees/traitees/rendements_journaliers.rds  (pour 08 et 09)
#            resultats/01_preparation.txt            tous les chiffres cités
# À lancer depuis la racine du projet : Rscript scripts/01_preparation.R
# =============================================================================

rm(list = ls())
dir.create("donnees/traitees", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)
sink("resultats/01_preparation.txt", split = TRUE)

debut <- as.Date("2023-01-01")
jours_an <- 252            # nombre conventionnel de séances par an

# Fonctions utiles ----
lire_prix <- function(t) {
  f <- file.path("donnees/brut/yahoo", paste0(gsub("[^A-Za-z0-9-]", "_", t), ".csv"))
  if (!file.exists(f)) return(NULL)
  d <- read.csv(f)
  d$date <- as.Date(d$date)
  d[!is.na(d$cloture_ajustee), c("date", "cloture_ajustee", "volume")]
}
rendements <- function(p) p[-1] / p[-length(p)] - 1           # rendements simples
asymetrie  <- function(x) { m <- mean(x); s <- sqrt(mean((x - m)^2)); mean((x - m)^3) / s^3 }
aplatissement <- function(x) { m <- mean(x); s <- sqrt(mean((x - m)^2)); mean((x - m)^4) / s^4 - 3 }
# Dernier prix de chaque semaine (semaine ISO) : sert aux sensibilités
hebdo <- function(d) {
  sem <- format(d$date, "%G-%V")
  derniers <- tapply(seq_along(sem), sem, max)
  setNames(d$cloture_ajustee[derniers], names(derniers))
}

# 1. Liste des composants ----
comp <- read.csv("donnees/brut/composants_sp500.csv", check.names = FALSE)
dim(comp)   # attendu : 501 8
names(comp) <- c("symbole", "societe", "secteur_gics", "sous_industrie",
                 "siege", "date_entree", "cik", "fondation")
comp$ticker <- gsub(".", "-", comp$symbole, fixed = TRUE)
comp$date_entree <- as.Date(comp$date_entree)
str(comp)
cat("\nNombre de composants sur la page Wikipédia :", nrow(comp), "\n")

# 2. Séries de marché ----
indice <- lire_prix("^GSPC")
dates_indice <- indice$date
cat("Séances de l'indice :", length(dates_indice), "du", format(min(dates_indice)),
    "au", format(max(dates_indice)), "\n")   # attendu : 752
r_marche <- rendements(indice$cloture_ajustee)

irx <- lire_prix("^IRX")
taux_sans_risque <- mean(irx$cloture_ajustee) / 100   # ^IRX est coté en %
cat("Taux sans risque moyen (^IRX) :", round(100 * taux_sans_risque, 2), "% par an\n")

# Séries hebdomadaires : indice, variation du taux 10 ans, pétrole, dollar
h_tnx  <- hebdo(lire_prix("^TNX"))
h_oil  <- hebdo(lire_prix("CL=F"))
h_usd  <- hebdo(lire_prix("DX-Y.NYB"))
semaines <- Reduce(intersect, list(names(hebdo(indice)), names(h_tnx), names(h_oil), names(h_usd)))
semaines <- sort(semaines)
d_taux  <- diff(h_tnx[semaines])                       # variation du taux (en points)
r_oil   <- rendements(h_oil[semaines])
r_usd   <- rendements(h_usd[semaines])
r_m_h   <- rendements(hebdo(indice)[semaines])             # rendement hebdomadaire de l'indice
cat("Semaines communes :", length(semaines), "\n")
cat("Corrélations entre facteurs hebdomadaires :\n")
print(round(cor(cbind(marche = r_m_h, d_taux, petrole = r_oil, dollar = r_usd)), 2))

# 3. Règles d'exclusion ----
exclusions <- data.frame(ticker = character(0), motif = character(0))

# 3a. Prix indisponibles : sociétés retirées de la cote en 2026 (rachat,
# fusion). Elles étaient cotées sur 2023-2025, mais Yahoo ne fournit plus leur
# historique, et l'API FMP correspondante est payante (test du 08/12/2026).
prix <- lapply(setNames(comp$ticker, comp$ticker), lire_prix)
absents <- names(prix)[vapply(prix, is.null, logical(1))]
exclusions <- rbind(exclusions, data.frame(ticker = absents,
                    motif = rep("prix indisponibles (retirée de la cote en 2026, historique supprimé par Yahoo)", length(absents))))

# 3b. Historique incomplet : il manque au moins une séance de l'indice
incomplet <- names(prix)[vapply(prix, function(d)
  !is.null(d) && any(!dates_indice %in% d$date), logical(1))]
exclusions <- rbind(exclusions, data.frame(ticker = incomplet,
                    motif = rep("historique incomplet (entrée en bourse ou scission après le 03/01/2023)", length(incomplet))))

# 3c. Double cotation : même société (même CIK), plusieurs catégories d'actions.
# On garde la catégorie la plus échangée (volume moyen le plus élevé).
doubles <- comp$cik[duplicated(comp$cik)]
for (k in unique(doubles)) {
  t <- setdiff(comp$ticker[comp$cik == k], c(absents, incomplet))
  if (length(t) < 2) next   # une seule cotation restante (ou aucune) : rien à écarter
  vol <- vapply(t, function(x) mean(prix[[x]]$volume), numeric(1))
  ecart <- setdiff(t, t[which.max(vol)])
  exclusions <- rbind(exclusions, data.frame(ticker = ecart,
                      motif = paste0("double cotation (même société que ", t[which.max(vol)], ", moins échangée)")))
}

cat("\n--- Exclusions ----\n")
print(exclusions, row.names = FALSE)
print(table(sub(" \\(.*", "", exclusions$motif)))
gardes <- setdiff(comp$ticker, exclusions$ticker)
cat("Actions conservées :", length(gardes), "sur", nrow(comp), "\n")

# 4. Calcul des indicateurs ----
indicateurs <- function(t) {
  d <- prix[[t]]
  d <- d[d$date %in% dates_indice, ]
  p <- d$cloture_ajustee
  r <- rendements(p)
  n <- length(p)
  rend_annuel <- (p[n] / p[1])^(jours_an / (n - 1)) - 1          # rendement géométrique annualisé
  vol <- sd(r) * sqrt(jours_an)
  # Modèle de marché SIMPLE, sur rendements JOURNALIERS (même fréquence que la
  # volatilité ci-dessus et que sigma_m) : c'est lui qui donne le bêta et la
  # volatilité idiosyncratique, et la relation sigma^2 = beta^2 sigma_m^2 + sigma_eps^2
  modele <- lm(r ~ r_marche)                                     # modèle de marché
  beta <- unname(coef(modele)[2])
  vol_idio <- sd(residuals(modele)) * sqrt(jours_an)
  drawdown <- min(p / cummax(p) - 1)                             # perte maximale depuis un sommet
  # Sensibilités hebdomadaires : régression multifactorielle
  #   r_i = alpha + b_m r_m + b_taux d_taux + b_petrole r_petrole + b_dollar r_dollar + e
  # Chaque coefficient mesure l'effet d'un facteur À MARCHÉ ET AUTRES FACTEURS
  # CONSTANTS (effet « net »). Unités : b_taux en % de rendement par point de
  # hausse du taux 10 ans ; b_petrole et b_dollar en % de rendement pour 1 %
  # de hausse du pétrole ou du dollar.
  r_h <- rendements(hebdo(d)[semaines])
  mf <- coef(lm(r_h ~ r_m_h + d_taux + r_oil + r_usd))
  # Le coefficient de r_m_h (bêta hebdomadaire) ne sert qu'à « neutraliser » le
  # marché dans le calcul des sensibilités : il n'est pas conservé.
  # Asymétrie et aplatissement, avec et sans le jour le plus extrême
  extreme <- which.max(abs(r - mean(r)))
  data.frame(ticker = t,
             rendement = 100 * rend_annuel,
             volatilite = 100 * vol,
             beta = beta,
             vol_idio = 100 * vol_idio,
             correlation_marche = cor(r, r_marche),
             perte_max = -100 * drawdown,
             asymetrie = asymetrie(r),
             aplatissement = aplatissement(r),
             sens_taux = 100 * unname(mf["d_taux"]),
             sens_petrole = unname(mf["r_oil"]),
             sens_dollar = unname(mf["r_usd"]),
             # anciennes sensibilités (corrélations simples), gardées pour comparaison
             corr_taux = cor(r_h, d_taux),
             corr_petrole = cor(r_h, r_oil),
             corr_dollar = cor(r_h, r_usd),
             # Décomposition EXACTE du rendement hebdomadaire moyen (propriété des
             # moindres carrés avec constante : moyenne(r) = alpha + somme b_k moyenne(f_k)),
             # annualisée par 52 et en % : part de chaque facteur + alpha (le reste)
             rend_moyen_h = 100 * 52 * mean(r_h),
             part_marche  = 100 * 52 * unname(mf["r_m_h"]) * mean(r_m_h),
             part_taux    = 100 * 52 * unname(mf["d_taux"]) * mean(d_taux),
             part_petrole = 100 * 52 * unname(mf["r_oil"]) * mean(r_oil),
             part_dollar  = 100 * 52 * unname(mf["r_usd"]) * mean(r_usd),
             alpha_h      = 100 * 52 * unname(mf["(Intercept)"]),
             sharpe = (rend_annuel - taux_sans_risque) / vol,
             asym_sans_jour_max = asymetrie(r[-extreme]),
             aplat_sans_jour_max = aplatissement(r[-extreme]),
             jour_max = format(d$date[extreme + 1]),
             rend_jour_max = 100 * r[extreme])
}
actions <- do.call(rbind, lapply(gardes, indicateurs))

# 5. Variables qualitatives ----
fr <- c("Communication Services" = "Services de communication",
        "Consumer Discretionary" = "Consommation discrétionnaire",
        "Consumer Staples" = "Consommation de base",
        "Energy" = "Énergie",
        "Financials" = "Finance",
        "Health Care" = "Santé",
        "Industrials" = "Industrie",
        "Information Technology" = "Technologies de l'information",
        "Materials" = "Matériaux",
        "Real Estate" = "Immobilier",
        "Utilities" = "Services aux collectivités")
m <- match(actions$ticker, comp$ticker)
actions$societe <- comp$societe[m]
actions$secteur <- as.factor(unname(fr[comp$secteur_gics[m]]))
actions$sous_industrie <- comp$sous_industrie[m]
actions$date_entree <- comp$date_entree[m]
actions$anciennete <- cut(as.numeric(format(actions$date_entree, "%Y")),
                          breaks = c(-Inf, 2012, 2022, Inf),
                          labels = c("Avant 2013", "2013-2022", "Entrée en 2023 ou après"))

cap <- read.csv("donnees/brut/capitalisation_yahoo.csv")
# Sociétés renommées en 2026 (00_telechargement.R enregistre chaque symbole
# sous lui-même) : on prend la capitalisation sous le symbole de 2025 quand
# Yahoo en donne encore une, sinon sous le nouveau symbole.
# - EQR et PSKY : l'ancien symbole répond (24,6 et 11,0 Md$). Le nouveau
#   désigne une société fusionnée en 2026, différente de celle étudiée :
#   VMRK = Equity Residential + AvalonBay (août 2026) ; SKYD = Paramount
#   Skydance + Warner Bros. Discovery (octobre 2026).
# - BK -> BNY et MMC -> MRSH : simple changement de nom, l'ancien symbole ne
#   répond plus (NA), on prend le nouveau.
renommes <- read.csv("donnees/brut/symboles_renommes.csv")
cap_sous <- function(s) cap$capitalisation[match(s, cap$ticker)]
actions$capitalisation <- cap_sous(actions$ticker)
i_ren <- match(actions$ticker, renommes$symbole_2025)
a_completer <- !is.na(i_ren) & is.na(actions$capitalisation)
actions$capitalisation[a_completer] <- cap_sous(renommes$symbole_actuel[i_ren[a_completer]])
actions$capitalisation <- actions$capitalisation / 1e9   # en milliards de $
cat("\nCapitalisation des sociétés renommées (milliards de $) :\n")
print(data.frame(symbole_2025 = renommes$symbole_2025, symbole_actuel = renommes$symbole_actuel,
                 sous_symbole_2025 = round(cap_sous(renommes$symbole_2025) / 1e9, 1),
                 sous_symbole_actuel = round(cap_sous(renommes$symbole_actuel) / 1e9, 1),
                 retenue = round(actions$capitalisation[match(renommes$symbole_2025, actions$ticker)], 1)),
      row.names = FALSE)
actions$classe_cap <- cut(actions$capitalisation,
                          breaks = quantile(actions$capitalisation, c(0, 1/3, 2/3, 1), na.rm = TRUE),
                          include.lowest = TRUE,
                          labels = c("Capitalisation basse", "Capitalisation moyenne", "Capitalisation haute"))
rownames(actions) <- actions$ticker

# 6. Contrôles ----
cat("\n--- Jeu de données final ----\n")
dim(actions)   # attendu : 483 lignes
str(actions)
summary(actions)
cat("\nValeurs manquantes par variable :\n")
print(colSums(is.na(actions))[colSums(is.na(actions)) > 0])
cat("\nEffectifs par secteur :\n"); print(table(actions$secteur))
cat("\nEffectifs par ancienneté :\n"); print(table(actions$anciennete))
cat("\nEffectifs par classe de capitalisation :\n"); print(table(actions$classe_cap))
cat("\nSeuils des terciles de capitalisation (milliards de $) :\n")
print(round(quantile(actions$capitalisation, c(1/3, 2/3), na.rm = TRUE), 1))

# 6 bis. Biais du survivant : entrées et sorties de l'indice sur 2023-2025 ----
# Tableau « Selected changes » de la page Wikipédia (non exhaustif).
ch <- read.csv("donnees/brut/changements_sp500.csv")[-(1:2), ]
names(ch) <- c("date", "ajout", "ajout_societe", "retrait", "retrait_societe", "motif")
# Dates en anglais (« December 22, 2025 ») : conversion indépendante de la
# langue de R, par la table des mois
mois <- setNames(1:12, month.name)
morceaux <- regmatches(ch$date, regexec("^([A-Za-z]+) ([0-9]+), ([0-9]{4})", ch$date))
ch$date <- as.Date(vapply(morceaux, function(m)
  if (length(m) == 4 && m[2] %in% month.name)
    sprintf("%s-%02d-%02d", m[4], mois[[m[2]]], as.integer(m[3])) else NA_character_,
  character(1)))
ch_periode <- ch[!is.na(ch$date) & ch$date >= as.Date("2023-01-01") & ch$date <= as.Date("2025-12-31"), ]
cat("\n--- Changements de composition du 01/01/2023 au 31/12/2025 (tableau Wikipédia) ----\n")
cat("Lignes de changement :", nrow(ch_periode), "\n")
cat("Entrées :", sum(ch_periode$ajout != ""), " ; sorties :", sum(ch_periode$retrait != ""), "\n")
cat("Dates non lues dans le tableau complet :", sum(is.na(ch$date)), "\n")
# Entrées de la période absentes de la liste figée (ajouts postérieurs à la révision)
ajouts <- ch_periode[ch_periode$ajout != "", c("date", "ajout", "ajout_societe")]
cat("\nEntrées de la période absentes de la liste figée :\n")
print(ajouts[!gsub(".", "-", ajouts$ajout, fixed = TRUE) %in% comp$ticker, ], row.names = FALSE)

cat("\n--- Sociétés renommées depuis 2025 (rapprochement par le CIK) ----\n")
print(renommes, row.names = FALSE)

# 7. Rendements journaliers extrêmes (|r| > 40 %) : erreur ou événement réel ? ----
cat("\n--- Rendements journaliers supérieurs à 40 % en valeur absolue ----\n")
for (t in gardes) {
  d <- prix[[t]]; d <- d[d$date %in% dates_indice, ]
  r <- rendements(d$cloture_ajustee)
  i <- which(abs(r) > 0.40)
  for (j in i) cat(t, format(d$date[j + 1]), "rendement :", round(100 * r[j], 1),
                   "% ; séance suivante :", round(100 * r[j + 1], 1), "%\n")
}

# 8. Asymétrie et aplatissement portés par un seul jour ----
# Règle : l'aplatissement est « porté par un seul jour » si le retrait du jour
# le plus extrême le divise au moins par deux ; l'asymétrie l'est si elle
# dépasse 0,5 en valeur absolue et que ce retrait la divise au moins par deux
# ou change son signe.
actions$aplat_un_jour <- actions$aplat_sans_jour_max < 0.5 * actions$aplatissement
actions$asym_un_jour  <- abs(actions$asymetrie) > 0.5 &
  (abs(actions$asym_sans_jour_max) < 0.5 * abs(actions$asymetrie) |
     sign(actions$asym_sans_jour_max) != sign(actions$asymetrie))
cat("\n--- Indicateurs portés par un seul jour ----\n")
cat("Aplatissement porté par un seul jour :", sum(actions$aplat_un_jour), "actions (",
    round(100 * mean(actions$aplat_un_jour), 1), "% )\n")
cat("Asymétrie portée par un seul jour :", sum(actions$asym_un_jour), "actions (",
    round(100 * mean(actions$asym_un_jour), 1), "% )\n")
un_jour <- actions[actions$aplat_un_jour | actions$asym_un_jour,
                   c("secteur", "asymetrie", "asym_sans_jour_max", "aplatissement",
                     "aplat_sans_jour_max", "jour_max", "rend_jour_max")]
print(round_df <- within(un_jour[order(-un_jour$aplatissement), ], {
  asymetrie <- round(asymetrie, 2); asym_sans_jour_max <- round(asym_sans_jour_max, 2)
  aplatissement <- round(aplatissement, 1); aplat_sans_jour_max <- round(aplat_sans_jour_max, 1)
  rend_jour_max <- round(rend_jour_max, 1) }))
cat("\nRépartition par secteur des actions à aplatissement porté par un seul jour :\n")
print(table(actions$secteur[actions$aplat_un_jour]))
un_des_deux <- actions$aplat_un_jour | actions$asym_un_jour
cat("\nActions dont l'asymétrie OU l'aplatissement est porté par un seul jour :",
    sum(un_des_deux), "(", round(100 * mean(un_des_deux), 1), "% ) ; les deux à la fois :",
    sum(actions$aplat_un_jour & actions$asym_un_jour), "\n")
cat("Répartition par secteur (asymétrie ou aplatissement) :\n")
print(table(actions$secteur[un_des_deux]))

# 9. Matrice des corrélations des variables candidates ----
quanti <- c("rendement", "volatilite", "beta", "vol_idio", "correlation_marche",
            "perte_max", "asymetrie", "aplatissement",
            "sens_taux", "sens_petrole", "sens_dollar", "sharpe")
cat("\n--- Matrice des corrélations (Pearson) ----\n")
mc <- cor(actions[, quanti])
print(round(mc, 2))
cat("\nPaires dont |r| > 0,8 :\n")
idx <- which(abs(mc) > 0.8 & upper.tri(mc), arr.ind = TRUE)
print(data.frame(var1 = rownames(mc)[idx[, 1]], var2 = colnames(mc)[idx[, 2]],
                 r = round(mc[idx], 2)))

# Variables actives retenues
actives <- c("beta", "vol_idio", "perte_max", "sens_taux", "sens_petrole", "sens_dollar")
cat("\n--- Matrice des corrélations des 6 variables actives ----\n")
print(round(cor(actions[, actives]), 2))
ma <- cor(actions[, actives]); diag(ma) <- NA
cat("Plus forte corrélation en valeur absolue :", round(max(abs(ma), na.rm = TRUE), 2), "\n")

# 9b. Sensibilités : corrélations simples (anciennes) contre coefficients de
# la régression multifactorielle (nouvelles) ----
anciennes <- c("beta", "vol_idio", "perte_max", "corr_taux", "corr_petrole", "corr_dollar")
cat("\n--- Matrice avec les ANCIENNES sensibilités (corrélations simples) ----\n")
print(round(cor(actions[, anciennes]), 2))
cat("\n--- Matrice avec les NOUVELLES sensibilités (régression multifactorielle) ----\n")
print(round(cor(actions[, actives]), 2))
cat("\nCorrélation entre ancienne et nouvelle version de chaque sensibilité :\n")
print(round(c(taux = cor(actions$corr_taux, actions$sens_taux),
              petrole = cor(actions$corr_petrole, actions$sens_petrole),
              dollar = cor(actions$corr_dollar, actions$sens_dollar)), 2))

# Les secteurs attendus se distinguent-ils ?
source("scripts/fonctions.R")   # eta2() et virgule()
cat("\nRapport de corrélation eta2 avec le secteur (ancienne / nouvelle version) :\n")
print(round(rbind(ancienne = c(taux = eta2(actions$corr_taux, actions$secteur),
                               petrole = eta2(actions$corr_petrole, actions$secteur),
                               dollar = eta2(actions$corr_dollar, actions$secteur)),
                  nouvelle = c(taux = eta2(actions$sens_taux, actions$secteur),
                               petrole = eta2(actions$sens_petrole, actions$secteur),
                               dollar = eta2(actions$sens_dollar, actions$secteur))), 2))
cat("\nMoyennes des nouvelles sensibilités par secteur :\n")
moy <- aggregate(actions[, c("sens_taux", "sens_petrole", "sens_dollar", "beta")],
                 list(secteur = actions$secteur), mean)
moy[, -1] <- round(moy[, -1], 3)
print(moy[order(moy$sens_taux), ], row.names = FALSE)
banques <- actions$sous_industrie %in% c("Diversified Banks", "Regional Banks")
cat("\nBanques (sous-industries « Diversified Banks » et « Regional Banks ») :",
    sum(banques), "actions\n")
print(round(rbind(banques = colMeans(actions[banques, c("sens_taux", "sens_petrole", "sens_dollar")]),
                  autres_finance = colMeans(actions[!banques & actions$secteur == "Finance",
                                                    c("sens_taux", "sens_petrole", "sens_dollar")]),
                  ensemble = colMeans(actions[, c("sens_taux", "sens_petrole", "sens_dollar")])), 3))

# Vérification de la relation exacte sigma^2 = beta^2 sigma_m^2 + sigma_eps^2
sigma_m <- sd(r_marche) * sqrt(jours_an)
ecart <- (actions$volatilite / 100)^2 - (actions$beta^2 * sigma_m^2 + (actions$vol_idio / 100)^2)
cat("\nVolatilité annualisée de l'indice :", round(100 * sigma_m, 2), "%\n")
cat("Écart maximal à la relation sigma^2 = beta^2 sigma_m^2 + sigma_eps^2 :",
    signif(max(abs(ecart)), 3), "\n")

# 10. Enregistrement ----
write.csv(actions, "donnees/traitees/actions.csv", row.names = FALSE)
r_jour <- sapply(gardes, function(t) {
  d <- prix[[t]]; rendements(d$cloture_ajustee[d$date %in% dates_indice]) })
rownames(r_jour) <- format(dates_indice[-1])
saveRDS(r_jour, "donnees/traitees/rendements_journaliers.rds")
cat("\nFichiers enregistrés : donnees/traitees/actions.csv (", nrow(actions),
    "lignes ), rendements_journaliers.rds (", nrow(r_jour), "x", ncol(r_jour), ")\n")
sink()
