# Le Bitcoin protège-t-il un portefeuille en cas de crise boursière ?

*Analyse exploratoire de données en R · Projet « EDA & Data Storytelling » · 1re année ingénieur, ESSAI · Rahma Rekik*

## En bref

> **Sur 2018-2026, le Bitcoin ne s'est pas découplé du S&P 500 pendant les crises : leur corrélation double (0,23 hors crise, 0,46 en crise).** Ces données ne montrent donc pas que le Bitcoin protège un portefeuille en crise. Un petit avantage apparaît avec 5 à 10 % de Bitcoin sur les jours de crise, mais il est fragile : il dépend du seuil de crise choisi.

Chiffres clés :

- **6 épisodes de crise** et **430 jours de crise** sur 2238 jours de bourse.
- Le **bêta** du Bitcoin par rapport au S&P 500 reste proche de 1 (1,01 hors crise, 1,03 en crise) : la corrélation monte parce que le S&P 500 devient plus volatil, pas parce que le lien change.
- Avec 20 % de Bitcoin, la pire baisse du portefeuille **s'aggrave** (-36,1 % contre -33,9 % pour le S&P 500 seul).

## Question de recherche

Quand le S&P 500 s'effondre, le Bitcoin se comporte-t-il à part (il pourrait alors protéger un portefeuille) ou bouge-t-il avec lui ?

On ne cherche pas à prédire le prix du Bitcoin : on compare son comportement en période calme et en période de crise, puis on regarde ce que cela change pour un portefeuille.

## Données et hypothèses

| Élément | Choix |
|---|---|
| **Source** | Yahoo Finance, via le package `quantmod` |
| **Actifs** | S&P 500 (`^GSPC`, indice de prix, dividendes non inclus) et Bitcoin (`BTC-USD`), cours de clôture |
| **Période** | du 1er janvier 2018 au **[JJ mois 2026 : dernière date présente dans `data/`]**, soit 2238 jours de bourse communs aux deux actifs |
| **Alignement** | le Bitcoin cote 7 jours sur 7, le S&P 500 seulement les jours de bourse : on garde les dates du S&P 500 **avant** de calculer les rendements (le rendement du lundi couvre vendredi → lundi pour les deux actifs) |
| **Rendements** | logarithmiques pour les statistiques ; rendements simples pour agréger les portefeuilles |
| **Valeurs extrêmes** | repérées mais **conservées** : les jours de crise sont justement les valeurs extrêmes étudiées |
| **Définition de la crise** | le S&P 500 est « en crise » quand il est au moins 10 % sous son plus haut précédent. Un épisode dure tant que cet écart reste supérieur à 10 % : la phase de rebond est donc incluse. Règle fixée avant l'analyse |

## Méthode

| Section du script | Contenu |
|---|---|
| 2 | Téléchargement, contrôle qualité, rendements |
| 3 | Définition et numérotation des crises |
| 4 | Statistiques descriptives et graphiques |
| 5 | Corrélation et régression avec interaction (erreurs standard de Newey-West) |
| 6 | Corrélation glissante sur 60 jours |
| 7 | Portefeuilles S&P 500 + Bitcoin (0 %, 5 %, 10 %, 20 %) |
| 8 | Robustesse : autres seuils de crise, sans le COVID, autres retards et fenêtres |
| 9 | Export : QR code, chiffres clés, versions des packages |

Le modèle de la section 5 est :

r<sub>BTC,t</sub> = α + β<sub>1</sub> r<sub>SPX,t</sub> + β<sub>2</sub> crise<sub>t</sub> + β<sub>3</sub> (r<sub>SPX,t</sub> × crise<sub>t</sub>) + ε<sub>t</sub>

β<sub>1</sub> est la sensibilité du Bitcoin au S&P 500 hors crise, β<sub>1</sub> + β<sub>3</sub> en crise. Les erreurs standard de Newey-West corrigent l'autocorrélation et la variance changeante des rendements.

## Résultats

### 1. Le Bitcoin est beaucoup plus risqué

Écart-type journalier (rendement logarithmique) :

| | Hors crise | En crise |
|---|---|---|
| Bitcoin | 3,82 % | 4,70 % |
| S&P 500 | 0,89 % | 2,08 % |

### 2. La corrélation double en crise

| | Corrélation | IC à 95 % |
|---|---|---|
| Crise | 0,46 | [0,38 ; 0,53] |
| Hors crise | 0,23 | [0,19 ; 0,28] |
| Ensemble | 0,31 | [0,27 ; 0,34] |

<!-- BLOC OPTIONNEL (à décommenter une fois le test calculé dans analyse.R)
Test de Fisher sur l'écart de corrélation (crise contre hors crise) : z = [XX], p = [XX].
Ce test suppose des jours indépendants, ce qui n'est qu'approximatif (autocorrélation, regroupement des crises) : il est plutôt optimiste.
-->

### 3. Aucune différence détectable de sensibilité

Le bêta du Bitcoin est de **1,01 hors crise** et **1,03 en crise** (IC à 95 % en crise : [0,61 ; 1,44]). Le terme d'interaction vaut 0,02 (p = 0,93) : on ne détecte pas de changement de sensibilité. L'intervalle est large (430 jours de crise seulement), donc le test a peu de puissance : on ne peut pas exclure une petite différence.

Pourquoi la corrélation monte-t-elle alors ? Pour une régression simple, la corrélation vaut :

ρ = β × σ<sub>S&P 500</sub> / σ<sub>BTC</sub>

Hors crise : 1,01 × 0,89 / 3,82 ≈ 0,24 (0,23 mesuré). En crise : 1,03 × 2,08 / 4,70 ≈ 0,46. Le bêta est stable, mais le S&P 500 devient bien plus volatil (0,89 % → 2,08 %) alors que le Bitcoin l'est un peu plus (3,82 % → 4,70 %) : le rapport des volatilités change, donc la corrélation aussi.

### 4. Le lien est instable dans le temps

La corrélation glissante sur 60 jours varie de **-0,41** (6 août 2019) à **0,67** (25 octobre 2024). Moyenne : 0,44 en crise contre 0,24 hors crise.

### 5. Portefeuilles S&P 500 + Bitcoin

Hypothèses : rééquilibrage quotidien aux poids cibles, sans frais de transaction, sans taux sans risque.

| Portefeuille | Rendement annuel | Pire baisse | Perte cumulée sur les jours de crise |
|---|---|---|---|
| S&P 500 seul | 11,9 % | -33,9 % | -37,8 % |
| 5 % Bitcoin | 13,1 % | -33,7 % | -35,4 % |
| 10 % Bitcoin | 14,2 % | -33,7 % | -32,9 % |
| 20 % Bitcoin | 16,2 % | -36,1 % | -28,2 % |

- **Pire baisse** : plus forte baisse du portefeuille depuis un plus haut, sur toute la période.
- **Perte cumulée sur les jours de crise** : rendement composé sur les seuls jours classés en crise.

**Lecture :** avec 5 à 10 % de Bitcoin, la pire baisse reste presque identique ; avec 20 %, elle s'aggrave. La perte cumulée en crise diminue quand la part de Bitcoin augmente, mais cette amélioration reflète sans doute surtout la forte hausse moyenne du Bitcoin sur la période (un effet de rendement) plutôt qu'une réduction du risque : la pire baisse, elle, ne diminue pas.

<!-- BLOC OPTIONNEL (à décommenter si la séparation construction / test est faite)
**Construction (2018-2022) contre test (2023-2026).** Les mêmes mesures sont recalculées séparément. [Résultat : l'effet d'une petite part de Bitcoin se retrouve / ne se retrouve pas dans la période test.] La période test contient peu d'épisodes de crise : conclusion prudente.
-->

### 6. Robustesse

- L'écart de corrélation (crise moins hors crise) reste **positif dans les 7 scénarios testés**, entre 0,15 (sans le COVID) et 0,28 (seuil de crise à -20 %).
- Il ne dépend pas de la taille de la fenêtre glissante (0,17 à 0,21).
- En revanche, le petit avantage du portefeuille à 10 % de Bitcoin sur les jours de crise (+4,9 points) est **fragile** : il tombe à +1,7 point avec un seuil de -5 % et devient négatif (-1,8 point) avec un seuil de -20 %.

## Conclusion

Sur 2018-2026, le Bitcoin ne s'est pas découplé du S&P 500 pendant les crises : leur corrélation est plus forte quand le marché baisse, et sa sensibilité au marché reste proche de 1. Ces données ne montrent donc pas que le Bitcoin protège un portefeuille en crise. Pour un investisseur, une petite part (5 à 10 %) ne change presque pas la pire baisse ; une part de 20 % l'aggrave.

## Limites

- Seulement **6 épisodes de crise** et moins de 9 ans de données : les conclusions sont fragiles.
- Les résultats sont **descriptifs** : corrélation n'est pas causalité. [À remplacer par la mention du test de Fisher si le bloc optionnel est utilisé.] L'écart de corrélation n'a pas été testé statistiquement.
- Les intervalles de confiance des corrélations supposent des jours indépendants, ce qui n'est qu'approximatif.
- La **corrélation** mesure une dépendance linéaire moyenne, pas la dépendance dans les queues (les très grosses pertes simultanées).
- Les portefeuilles sont **simulés** (rééquilibrage quotidien, sans frais ni taux sans risque), et le S&P 500 est un indice de prix, sans dividendes.
- Les résultats portent sur une seule période historique : le Bitcoin a connu une hausse exceptionnelle, qui n'a aucune raison de se répéter.
- Ce travail n'est pas un conseil d'investissement.

**Pistes de prolongement :** dépendance de queue (copules), corrélation conditionnelle dynamique (DCC-GARCH), ajout d'autres actifs (or, obligations).

## Reproduire l'analyse

Prérequis : R (version **[x.y.z]**) et RStudio.

1. Télécharger ce dépôt et ouvrir le dossier dans RStudio (**Session → Set Working Directory**).
2. Ouvrir `analyse.R`, puis **Session → Restart R → Source**. En ligne de commande : `Rscript analyse.R`.

Temps d'exécution : environ **[X] minutes**. Le script installe les packages manquants, télécharge les cours (avec une copie de secours dans `data/` si Yahoo Finance ne répond pas) et recrée tous les fichiers de `data/` et `fig/`.

## Contenu du dépôt

| Élément | Contenu |
|---|---|
| `analyse.R` | Script complet (sections 1 à 9) |
| `data/` | Cours bruts, données propres, tableaux de résultats, chiffres clés, versions des packages |
| `fig/` | Graphiques du poster et QR code |

## Packages R utilisés

`tidyverse`, `quantmod`, `zoo`, `sandwich`, `lmtest`, `scales`, `patchwork`, `qrcode`, `moments`, `knitr`. Les versions exactes sont dans `data/session_info.txt`.

## Utilisation de l'IA

**Partielle (≈ [X] %).** Des assistants IA ont servi à déboguer le code R et à résoudre des erreurs de compilation LaTeX ; la démarche, le choix des méthodes et l'interprétation des résultats sont les miens, et je peux expliquer chaque ligne du code.

## Auteure

Rahma Rekik · 1re année ingénieur, ESSAI (École Supérieure de la Statistique et de l'Analyse de l'Information).

![QR code du dépôt](fig/09_qrcode.png)
