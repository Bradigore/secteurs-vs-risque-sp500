# =============================================================================
# 00_telechargement.R : téléchargement des données brutes
# -----------------------------------------------------------------------------
# 1. Liste du S&P 500 (secteur GICS, date d'entrée) et tableau des changements :
#    page Wikipédia « List of S&P 500 companies », version du 23/12/2025
#    (oldid 1329075976). Les sociétés renommées en 2026 sont retrouvées par le
#    CIK dans une révision figée plus récente (oldid 1390039731).
# 2. Prix journaliers AJUSTÉS (Yahoo, via quantmod) du 01/01/2023 au 31/12/2025
#    pour chaque action, l'indice ^GSPC, le taux 10 ans ^TNX, le pétrole CL=F,
#    le dollar DX-Y.NYB et le taux à 3 mois ^IRX.
# 3. Capitalisation boursière (Yahoo, getQuote).
# Aucune clé d'accès n'est requise.
#
# Reprise : tout fichier déjà présent dans donnees/brut/ n'est pas retéléchargé.
# Relancer le script reprend donc là où il s'est arrêté.
# Les données brutes ne sont jamais publiées (voir .gitignore).
# À lancer depuis la racine du projet : Rscript scripts/00_telechargement.R
# =============================================================================

library(rvest)
library(quantmod)
library(jsonlite)

debut <- as.Date("2023-01-01")
fin   <- as.Date("2025-12-31")
aujourdhui <- format(Sys.Date(), "%Y%m%d")

dir.create("donnees/brut/yahoo", recursive = TRUE, showWarnings = FALSE)

# 1. Wikipédia : composants et changements ----
# Version FIGÉE de la page : la dernière révision de 2025 (oldid 1329075976,
# 23/12/2025, « Removes LKQ and MHK »). Elle donne la composition de l'indice
# à la fin de la période étudiée et contient le tableau « Selected changes ».
# Le contenu Wikipédia est sous licence CC BY-SA (à citer dans le README).
oldid <- 1329075976
fichier_wiki <- file.path("donnees/brut", paste0("wikipedia_sp500_oldid", oldid, ".html"))
if (!file.exists(fichier_wiki)) {
  download.file(paste0("https://en.wikipedia.org/w/index.php?title=List_of_S%26P_500_companies&oldid=", oldid),
                fichier_wiki, quiet = TRUE, mode = "wb")
}
cat("Page Wikipédia utilisée :", fichier_wiki, "\n")

page <- read_html(fichier_wiki)
composants <- html_table(html_element(page, "table#constituents"))
dim(composants)   # attendu : 501 lignes, 8 colonnes
str(composants)
write.csv(composants, "donnees/brut/composants_sp500.csv", row.names = FALSE)

# Tableau « Selected changes » (entrées et sorties de l'indice)
noeud_changements <- html_element(page, "table#changes")
if (!inherits(noeud_changements, "xml_missing")) {
  changements <- html_table(noeud_changements, header = FALSE)
  write.csv(changements, "donnees/brut/changements_sp500.csv", row.names = FALSE)
} else {
  cat("Tableau des changements absent de cette version de la page.\n")
}

# Yahoo écrit les classes d'actions avec un tiret : BRK.B -> BRK-B
tickers <- gsub(".", "-", composants$Symbol, fixed = TRUE)
# Indice, taux 10 ans, pétrole, dollar, et taux à 3 mois (^IRX, taux sans
# risque du ratio de Sharpe)
macro   <- c("^GSPC", "^TNX", "CL=F", "DX-Y.NYB", "^IRX")

# 2. Prix ajustés Yahoo, un fichier par titre ----
nom_fichier <- function(t) file.path("donnees/brut/yahoo",
                                     paste0(gsub("[^A-Za-z0-9-]", "_", t), ".csv"))

# Changements de symbole : une société renommée en 2026 n'a plus d'historique
# sous son ancien symbole. On retrouve le nouveau symbole par le CIK
# (identifiant de la SEC, qui ne change pas) dans une version plus récente de
# la page, elle aussi FIGÉE : révision du 08/12/2026 (oldid 1390039731), pour
# que la recherche donne le même résultat quel que soit le jour où l'on relance.
oldid_renommages <- 1390039731
page_renommages <- file.path("donnees/brut", paste0("wikipedia_sp500_oldid", oldid_renommages, ".html"))
if (!file.exists(page_renommages)) {
  download.file(paste0("https://en.wikipedia.org/w/index.php?title=List_of_S%26P_500_companies&oldid=",
                       oldid_renommages), page_renommages, quiet = TRUE, mode = "wb")
}
actuels <- html_table(html_element(read_html(page_renommages), "table#constituents"))
symbole_yahoo <- setNames(tickers, tickers)
# On ne cherche un nouveau symbole que si l'ancien a disparu de la liste
# actuelle (sinon GOOG, qui partage le CIK de GOOGL, serait pris pour un renommage).
for (i in seq_along(tickers)) {
  if (composants$Symbol[i] %in% actuels$Symbol) next
  nouveau <- actuels$Symbol[match(composants$CIK[i], actuels$CIK)]
  if (!is.na(nouveau)) symbole_yahoo[i] <- gsub(".", "-", nouveau, fixed = TRUE)
}
renommes <- symbole_yahoo[symbole_yahoo != names(symbole_yahoo)]
cat("Sociétés renommées depuis le 31/12/2025 :\n"); print(renommes)
write.csv(data.frame(symbole_2025 = names(renommes), symbole_actuel = unname(renommes)),
          "donnees/brut/symboles_renommes.csv", row.names = FALSE)

# Le fichier est enregistré sous le symbole de 2025 ; on interroge Yahoo
# avec le symbole actuel.
telecharger_prix <- function(t, symbole = t) {
  f <- nom_fichier(t)
  if (file.exists(f)) return("déjà présent")
  res <- tryCatch({
    x <- getSymbols(symbole, src = "yahoo", from = debut, to = fin + 1,
                    auto.assign = FALSE, warnings = FALSE)
    d <- data.frame(date = index(x), coredata(x))
    names(d) <- c("date", "ouverture", "haut", "bas", "cloture", "volume", "cloture_ajustee")
    write.csv(d, f, row.names = FALSE)
    "téléchargé"
  }, error = function(e) paste("ÉCHEC :", conditionMessage(e)))
  Sys.sleep(0.3)   # pause pour ne pas surcharger Yahoo
  res
}

tous <- c(setNames(macro, macro), symbole_yahoo)
etat <- mapply(telecharger_prix, names(tous), tous)
print(table(sub(" :.*", "", etat)))
echecs <- etat[grepl("^ÉCHEC", etat)]
if (length(echecs) > 0) print(echecs)
write.csv(data.frame(titre = names(tous), symbole_yahoo = tous, etat = etat),
          file.path("donnees/brut", paste0("etat_telechargement_", aujourdhui, ".csv")),
          row.names = FALSE)

# 3. Capitalisation boursière ----
# Un seul fichier cumulatif : on n'interroge que les titres qui n'y sont pas
# encore (reprise). Un titre retiré de la cote (racheté en 2026) n'a plus de
# capitalisation sur Yahoo : il reste à NA.
fichier_cap <- "donnees/brut/capitalisation_yahoo.csv"
cap_existante <- if (file.exists(fichier_cap)) read.csv(fichier_cap) else
  data.frame(ticker = character(0), capitalisation = numeric(0), date = character(0))
# Chaque symbole est interrogé et enregistré SOUS LUI-MÊME. Pour une société
# renommée, on interroge les deux symboles (celui de 2025 et l'actuel) :
# 01_preparation.R choisit ensuite (symbole de 2025 en priorité, car le
# nouveau symbole peut désigner une société issue d'une fusion de 2026).
a_interroger <- unique(c(tickers, unname(symbole_yahoo[symbole_yahoo != names(symbole_yahoo)])))
manquants <- setdiff(a_interroger, cap_existante$ticker)
if (length(manquants) > 0) {
  lots <- split(manquants, ceiling(seq_along(manquants) / 100))   # 100 titres par requête
  cap <- do.call(rbind, lapply(lots, function(l) {
    q <- getQuote(l, what = yahooQF("Market Capitalization"))
    Sys.sleep(1)
    data.frame(ticker = l,
               capitalisation = q[["Market Capitalization"]][match(l, rownames(q))],
               date = format(Sys.Date()))
  }))
  write.csv(rbind(cap_existante, cap), fichier_cap, row.names = FALSE)
  cat("Capitalisation Yahoo ajoutée pour", sum(!is.na(cap$capitalisation)), "titres\n")
}

# Date d'extraction ----
writeLines(c(paste("Extraction du", format(Sys.time())),
             paste("Page Wikipédia :", basename(fichier_wiki))),
           "donnees/brut/date_extraction.txt")
