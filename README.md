# Le Bitcoin protège-t-il un portefeuille en cas de crise boursière ?

Essai de 1re année d'ingénierie statistique, réalisé avec R. Auteure : Rahma Rekik.

![QR code du dépôt](fig/09_qrcode.png)

## Question de recherche

Quand le S&P 500 s'effondre, le Bitcoin se comporte-t-il à part (il pourrait alors protéger un portefeuille) ou bouge-t-il avec lui ?

## Données

- **Source :** Yahoo Finance, téléchargée avec le package `quantmod`.
- **Actifs :** S&P 500 (`^GSPC`) et Bitcoin (`BTC-USD`), cours de clôture.
- **Période :** du 1er janvier 2018 au 29 novembre 2026, soit 2238 jours de bourse communs aux deux actifs.
- **Rendements :** logarithmiques, calculés après l'alignement des dates (le rendement du lundi couvre vendredi → lundi pour les deux actifs).
- **Crise :** le S&P 500 est « en crise » quand il est au moins 10 % sous son plus haut précédent. On obtient **6 épisodes** et **430 jours de crise** sur 2238.

## Méthode

| Section | Contenu |
|---|---|
| 2 | Téléchargement, contrôle qualité, rendements |
| 3 | Définition et numérotation des crises |
| 4 | Statistiques descriptives et graphiques |
| 5 | Corrélation et régression avec interaction (erreurs standards de Newey-West) |
| 6 | Corrélation glissante sur 60 jours |
| 7 | Portefeuilles S&P 500 + Bitcoin (0 %, 5 %, 10 %, 20 %) |
| 8 | Robustesse : autres seuils, sans le COVID, autres retards et fenêtres |
| 9 | Export : QR code, chiffres clés, versions des packages |

## Résultats principaux

**1. Le Bitcoin est beaucoup plus risqué.** Écart-type journalier (rendement logarithmique) : Bitcoin 3,82 % hors crise et 4,70 % en crise ; S&P 500 0,89 % hors crise et 2,08 % en crise.

**2. La corrélation double en crise.**

| | Corrélation | IC à 95 % |
|---|---|---|
| Crise | 0,46 | [0,38 ; 0,53] |
| Hors crise | 0,23 | [0,19 ; 0,28] |
| Ensemble | 0,31 | [0,27 ; 0,34] |

**3. La sensibilité du Bitcoin au S&P 500 ne change pas.** Bêta de 1,01 hors crise et 1,03 en crise (IC à 95 % : [0,61 ; 1,44]). Le terme d'interaction vaut 0,02 (p = 0,93). La corrélation monte parce que le S&P 500 devient plus volatil en crise, pas parce que le lien change.

**4. Le lien est instable dans le temps.** Corrélation glissante de -0,41 (6 août 2019) à 0,67 (25 octobre 2024). Moyenne : 0,44 en crise contre 0,24 hors crise.

**5. Portefeuilles.**

| Portefeuille | Rendement annuel | Pire baisse | Perte cumulée sur les jours de crise |
|---|---|---|---|
| S&P 500 seul | 11,9 % | -33,9 % | -37,8 % |
| 5 % Bitcoin | 13,1 % | -33,7 % | -35,4 % |
| 10 % Bitcoin | 14,2 % | -33,7 % | -32,9 % |
| 20 % Bitcoin | 16,2 % | -36,1 % | -28,2 % |

Avec 5 à 10 % de Bitcoin, la pire baisse reste presque identique. Avec 20 %, elle s'aggrave.

**6. Robustesse.** L'écart de corrélation (crise moins hors crise) reste positif dans les 7 scénarios testés, entre 0,15 (sans le COVID) et 0,28 (seuil -20 %). Il ne dépend pas de la taille de la fenêtre glissante (0,17 à 0,21). En revanche, le petit avantage du portefeuille à 10 % de Bitcoin sur les jours de crise (+4,9 points) est fragile : il tombe à +1,7 point avec un seuil de -5 % et devient négatif (-1,8 point) avec un seuil de -20 %.

## Conclusion

Sur 2018-2026, le Bitcoin ne s'est pas découplé du S&P 500 pendant les crises : leur corrélation est plus forte quand le marché baisse. Ces données ne montrent donc pas que le Bitcoin protège un portefeuille en crise.

## Limites

- Seulement 6 épisodes de crise, et un échantillon de moins de 9 ans.
- Les résultats sont descriptifs : corrélation n'est pas causalité, et l'écart de corrélation n'a pas été testé statistiquement.
- Les portefeuilles sont simulés avec un rééquilibrage quotidien et sans frais.
- Les intervalles de confiance des corrélations supposent des jours indépendants, ce qui n'est qu'approximatif.
- Ce travail n'est pas un conseil d'investissement.

## Reproduire l'analyse

1. Installer R et RStudio.
2. Télécharger ce dépôt et ouvrir le dossier dans RStudio (**Session → Set Working Directory**).
3. Ouvrir `analyse.R`, puis **Session → Restart R → Source**.

Le script installe les packages manquants, télécharge les cours (avec une copie de secours dans `data/` si Yahoo Finance ne répond pas) et recrée tous les fichiers de `data/` et `fig/`.

## Contenu du dépôt

| Élément | Contenu |
|---|---|
| `analyse.R` | Script complet (sections 1 à 9) |
| `data/` | Cours bruts, données propres, tableaux de résultats, chiffres clés, versions des packages |
| `fig/` | Graphiques du poster et QR code |

## Packages R utilisés

`quantmod`, `zoo`, `sandwich`, `lmtest`, `scales`, `patchwork`, `qrcode`, `moments`, `knitr`, `tidyverse`. Les versions exactes sont dans `data/session_info.txt`.

