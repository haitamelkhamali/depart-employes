# Prédire le départ des employés d'une entreprise

Peut-on repérer les employés à risque à partir des données que l'entreprise possède déjà ? Ce projet compare six familles de modèles, puis regroupe les employés en profils types. Tous les calculs sont faits sous R.

**Groupe :** BINIZI Yousra, CHAKIR Nouhaila, DAHBI Hiba, EL-KHAMALI Haitam

**Professeur :** Abdelaziz BERRADO

**À consulter en premier :**
[Présentation (PDF)](Presentation_Depart_Employes.pdf) |
[Présentation en ligne](https://claude.ai/artifact/DUKEU8rLop91zqvQymJiqu) |
[Poster A0 (PDF)](Poster_Depart_Employes.pdf) |
[Document explicatif](https://claude.ai/artifact/6sLn36vPjMTwQqHaJg1TBp)

## Résultats

| Objectif | Résultat |
| --- | --- |
| Prédire le départ | Le boosting classe le mieux (AUC de 0,846). Il repère 187 départs sur 237, avec 282 fausses alertes. |
| Identifier les facteurs | À profil égal, les heures supplémentaires multiplient par 7,3 la cote de départ. |
| Segmenter les employés | Cinq profils types. Les récents avec heures supplémentaires font 30 % des départs pour 13 % de l'effectif. |
| Comparer les méthodes | La régression logistique est à 0,012 du boosting et s'explique mieux. |

### Comparaison des modèles

| Modèle | AUC | Rappel | Précision | AUC sans âge, sexe, état civil |
| --- | --- | --- | --- | --- |
| Boosting | 0,846 | 78,9 % | 39,9 % | 0,845 |
| Régression logistique | 0,834 | 74,7 % | 38,4 % | 0,827 |
| LDA | 0,832 | 75,1 % | 39,0 % | 0,825 |
| Forêt aléatoire | 0,811 | 78,9 % | 32,1 % | 0,800 |
| KNN (K = 300) | 0,798 | 55,7 % | 44,4 % | 0,791 |
| QDA (24 variables) | 0,735 | 67,1 % | 29,8 % | 0,736 |
| Arbre de décision | 0,706 | 51,5 % | 39,0 % | 0,693 |

Validation croisée à 10 blocs, les mêmes pour tous les modèles. Rappel et précision sont donnés au seuil de 0,161, la part de départs dans les données.

| Courbes ROC | AUC dans les 10 blocs |
| --- | --- |
| ![Courbes ROC du boosting, de la régression logistique et de l'arbre](figures/figure_36.png) | ![AUC des sept modèles dans les 10 blocs](figures/figure_37.png) |

L'écart entre le boosting et la régression logistique (0,012) est plus petit que la variation d'un bloc à l'autre (écart-type de 0,05).

### Analyse en composantes principales

L'ACP résume les 10 variables qui ont une corrélation d'au moins 0,3 avec une autre. Trois composantes dépassent une valeur propre de 1 et gardent 79 % de leur information.

| Valeurs propres | Variance cumulée |
| --- | --- |
| ![Valeurs propres de l'ACP](figures/figure_10.png) | ![Variance cumulée de l'ACP](figures/figure_11.png) |

### Profils types

| Profil | Employés | Taux de départ | Sans heures sup. | Avec heures sup. |
| --- | --- | --- | --- | --- |
| Récents | 670 | 20,9 % | 14,2 % | 37,9 % |
| Installés | 344 | 11,3 % | 7,0 % | 23,9 % |
| Mieux notés | 190 | 19,5 % | 10,6 % | 39,7 % |
| Fidèles | 136 | 8,8 % | 7,0 % | 13,9 % |
| Expérimentés | 130 | 6,9 % | 3,5 % | 13,6 % |

![Taux de départ par profil](figures/figure_21.png)

## Contenu du dépôt

| Dossier ou fichier | Contenu |
| --- | --- |
| [`donnees/`](donnees) | Le fichier CSV de Kaggle et le dictionnaire des 35 variables |
| [`scripts_R/`](scripts_R) | Le code R, un script par étape |
| [`resultats/`](resultats) | 15 tableaux calculés par R (point-virgule, virgule décimale) et les versions des packages |
| [`figures/`](figures) | Les 39 figures de la présentation |
| [`SOURCES.txt`](SOURCES.txt) | Toutes les références et tous les liens |

| Script | Slides |
| --- | --- |
| `0_preparation.R` | Chargement, nettoyage et 10 blocs |
| `1_donnees_et_facteurs.R` | 5 et 6 |
| `2_correlations_et_acp.R` | 7, 8 et 8 suite |
| `3_modeles.R` | 9 à 16 |
| `4_variables_sensibles.R` | 17 |
| `5_segmentation.R` | 18 et 19 |
| `6_resultats_detailles.R` | 9 à 18 et leurs suites : courbes ROC, probabilités prédites, comparaison par bloc |
| `tout_lancer.R` | Lance tout, puis enregistre les figures et les tableaux |
| `figures_attrition.R` | Tout le code en un seul script |

## Refaire les calculs dans RStudio

1. Télécharger le dépôt : bouton **Code**, puis **Download ZIP**.
2. Ouvrir `scripts_R/tout_lancer.R`.
3. Choisir Session > Set Working Directory > To Source File Location.
4. Une seule fois, installer trois packages :

   ```r
   install.packages(c("glmnet", "randomForest", "gbm"))
   ```

5. Tout sélectionner (Ctrl + A), puis lancer (Ctrl + Entrée). Durée : 3 à 5 minutes.

Une autre version de R ou des packages peut changer légèrement la forêt aléatoire et le boosting.

## Limites

- Les données sont **simulées par IBM** : elles ne décrivent pas de vrais employés, et les conclusions sont à confirmer sur de vraies données.
- Les liens trouvés sont des associations, pas des causes.
- Les réglages sont choisis sur les mêmes 10 blocs que l'évaluation, donc les AUC des modèles réglés sont un peu optimistes.
- Les noms des profils sont notre interprétation. Les groupes sont stables, mais moyennement séparés (silhouette de 0,44).

## Données

[IBM HR Analytics Employee Attrition & Performance](https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset), publié sur Kaggle par pavansubhasht. Les droits sur ce fichier restent ceux de sa source. Les autres références sont dans [`SOURCES.txt`](SOURCES.txt).
