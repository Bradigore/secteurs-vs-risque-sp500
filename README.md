# Secteurs boursiers et profils de risque

**Le secteur dit surtout avec qui une action bouge, beaucoup moins combien elle risque.**

*R · ACP · CAH et k-means · régression multiple · tests par permutation · validation hors échantillon · Git*

**Question.** Sur 2023-2025, le secteur officiel d'une action (classement GICS en 11 secteurs) résume-t-il son profil de risque, et suffit-il à repérer les actions qui montent et baissent ensemble ?

J'ai étudié 483 actions de l'indice S&P 500 avec les outils de l'analyse exploratoire (ACP, classification, tests par permutation). Le rapport complet, [rapport/rapport.pdf](rapport/rapport.pdf), fait 16 pages plus les annexes.

## Résultats

1. **Le secteur explique une part modeste du profil de risque.** En moyenne sur six indicateurs de risque, il explique 29 % des écarts entre actions, contre 2 % pour un classement tiré au hasard. Il renseigne bien sur la réaction d'une action au pétrole et au marché, à peine sur son risque propre.
2. **Cinq profils de risque se dégagent.** Ils recoupent les secteurs (V de Cramér de 0,57, sur une échelle de 0 à 1) sans s'y confondre : 46,8 % des actions n'ont pas le profil le plus fréquent de leur secteur. Avec des profils distribués au hasard, cette part serait de 61 %.
3. **Le secteur reste le meilleur résumé des actions qui bougent ensemble, mais il ne capte pas tout.** Une fois retiré le mouvement d'ensemble du marché, deux actions de secteurs différents et de même profil restent liées (corrélation de 0,13, contre 0,04 sans rien en commun), en particulier les actions calmes. Le constat tient en 2025 avec des profils calculés sur 2023-2024.

![Les 483 actions dans le premier plan de l'ACP, colorées par secteur](figures/acp_individus_secteur.png)

*Premier plan de l'ACP : l'axe 1 mesure le niveau de risque, l'axe 2 la réaction aux taux et au dollar. Chaque losange marque la position moyenne d'un secteur. Les moyennes s'ordonnent de façon lisible, mais les nuages se recouvrent largement, et c'est tout le sujet.*

## Méthode

1. **Six indicateurs de risque par action**, calculés sur les prix de 2023 à 2025 : bêta (sensibilité au marché), volatilité idiosyncratique (risque propre), perte maximale, et sensibilités au taux à 10 ans, au pétrole et au dollar, estimées par une régression multiple sur des rendements hebdomadaires. Entre deux de ces indicateurs, la corrélation ne dépasse jamais 0,76.
2. **Lien avec le secteur** : rapport de corrélation η², χ² et V de Cramér.
3. **ACP** sur les six indicateurs centrés-réduits. Le rendement, le ratio de Sharpe et le secteur sont projetés en éléments supplémentaires.
4. **Classification** : CAH (méthode de Ward), puis k-means. Le nombre de classes est choisi d'après le dendrogramme et le R², jamais d'après le nombre de secteurs.
5. **Corrélations entre les 116 403 paires d'actions**, sur les résidus du modèle de marché. Les résultats sont contrôlés par des tests par permutation (2 000 tirages) et hors échantillon : profils calculés sur 2023-2024, corrélations mesurées sur 2025.

Le rapport justifie chaque choix de méthode (tableaux C1 à C32).

## Données et sources

- **Composition de l'indice et secteurs GICS** : page Wikipédia « List of S&P 500 companies », version figée au 23/12/2025 ([révision 1329075976](https://en.wikipedia.org/w/index.php?title=List_of_S%26P_500_companies&oldid=1329075976)), sous licence [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/). Les sociétés renommées en 2026 sont retrouvées par leur identifiant SEC dans une autre révision figée (1390039731).
- **Prix journaliers ajustés, indice, taux, pétrole, dollar et capitalisation** : Yahoo Finance, via le paquet `quantmod`. Les prix bruts et les rendements journaliers **ne sont pas redistribués**.
- **`donnees/traitees/actions.csv`** : une ligne par action (483) avec les indicateurs calculés (rendement, volatilité, bêta, risque propre, perte maximale, sensibilités, Sharpe, asymétrie, aplatissement), le nom de la société, le secteur, la sous-industrie et la date d'entrée dans l'indice, plus la capitalisation et sa classe. Les colonnes tirées de Wikipédia (société, secteur, sous-industrie, date d'entrée) restent sous licence CC BY-SA 4.0 : toute réutilisation doit citer Wikipédia et conserver cette licence.

## Reproduire les résultats

- **R 4.6.1** et les paquets **FactoMineR 2.18**, **quantmod 0.4.29**, **rvest 1.0.5** et **jsonlite 2.0.0**. Les versions exactes sont dans [versions_R.txt](versions_R.txt).
- Depuis la racine du dépôt : `Rscript run_all.R`. Ce script lance `scripts/00` à `scripts/09` dans l'ordre, puis met à jour `versions_R.txt`.
- Les scripts **02 à 07** tournent directement à partir de `actions.csv`.
- Les scripts **08 et 09** ont besoin des rendements journaliers, qui ne sont pas publiés. Il faut donc relancer d'abord **00** (téléchargement depuis Wikipédia et Yahoo, connexion Internet nécessaire) et **01**.
- Chaque script écrit ses chiffres dans `resultats/` et ses graphiques dans `figures/`. Le rapport ne cite aucun chiffre qui n'en vienne.

## Organisation du dépôt

```
├── README.md, LICENSE, run_all.R, versions_R.txt
├── scripts/            00_telechargement.R … 09_hors_echantillon.R, fonctions.R
├── donnees/traitees/   actions.csv (indicateurs par action)
├── resultats/          sorties texte de chaque script
├── figures/            graphiques (PDF), figure du README (PNG)
└── rapport/            rapport.tex et rapport.pdf
```

## Limites

- **Biais du survivant** : seules les sociétés présentes dans l'indice au 31/12/2025 sont étudiées. Celles qui en sont sorties pendant la période sont absentes.
- **Une seule période** : 2023-2025, avec des taux d'intérêt élevés et un marché tiré par quelques grandes valeurs technologiques. Le lien entre risque et rendement observé ici ne se généralise pas.
- **Une explication non testée** : le taux 10 ans n'explique pas, pour l'essentiel, le lien entre actions calmes de secteurs différents. Un facteur commun aux actions défensives pourrait en être la cause, mais je ne l'ai pas testé.
- **Source et portée** : Yahoo Finance est une source gratuite mais non officielle. L'étude est descriptive et **ne constitue pas un conseil en investissement**.

## Auteur et outils

Semy El Karra, ING1 Mathématiques appliquées à la finance, CY Tech. Projet personnel.

Analyse en R ; réalisé avec l'assistance de Claude Code (Anthropic) pour le code et la rédaction.

Code sous licence MIT (voir [LICENSE](LICENSE)). Les données tirées de Wikipédia restent sous licence CC BY-SA 4.0.

---

## Summary (English)

**Question.** Over 2023-2025, does a stock's official GICS sector (11 sectors) summarise its risk profile, and is it enough to identify stocks that move together?

**Data and method.** I studied 483 S&P 500 stocks and computed 6 risk measures for each: beta, idiosyncratic volatility, maximum drawdown, and sensitivities to the 10-year rate, oil and the dollar (multiple regression on weekly returns). The analysis uses PCA, hierarchical clustering followed by k-means, and correlations between all 116,403 pairs of stocks after removing the market effect. Results are checked with permutation tests and an out-of-sample split (profiles from 2023-2024, correlations from 2025). Everything is written in R.

**Findings.**
- On average, sector explains 29% of the differences in risk profile (2% for a random grouping).
- The 5 risk profiles overlap with sectors (Cramér's V 0.57), but 46.8% of stocks do not have their sector's most common profile.
- Sector remains the best guide to which stocks move together, but it does not capture everything. Stocks from different sectors with the same profile, especially low-risk ones, are still correlated, and this holds out of sample.

In short, sector tells you *who a stock moves with* much more than *how risky it is*. This is a descriptive study, not investment advice. The full report (in French) is in [rapport/rapport.pdf](rapport/rapport.pdf).
