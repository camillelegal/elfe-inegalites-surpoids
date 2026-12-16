# Inégalités sociales du surpoids chez les enfants, dans la cohorte de naissance ELFE

L'objectif de cette étude était de décrire les disparités sociales liées au surpoids chez les enfants d'âge préscolaire. Elle visait à estimer les prévalences nationales de surpoids et d'obésité à 3,5 ans dans la cohorte de naissance ELFE et à analyser les associations entre différents indicateurs de la position sociale et le risque de surpoids.

[Chapitre 3 de ma thèse, p. 76 et suivantes](https://theses.hal.science/tel-05585035/) · [Article dans Scientific Reports](https://doi.org/10.1038/s41598-023-48431-8) · [Correction](https://doi.org/10.1038/s41598-024-53416-2)

## Analyses statistiques

J'ai utilisé des **modèles de régression logistique emboîtés**. Le premier modèle incluait le statut migratoire maternel. Les modèles suivants ajoutaient successivement le niveau d'étude de la mère, sa catégorie professionnelle, puis le revenu du ménage. Les covariables étaient le sexe de l'enfant, l'âge maternel à l'accouchement et la parité.

On peut suivre cette progression dans les [quatre modèles sur cas complets](R/04-modeles.R), à partir de `mod3_1_article`.

| Étape | Code |
| --- | --- |
| Préparation des données | [Assemblage des tables SAS](sas/01-table.sas) et [sélection des variables](sas/02-selection.sas) |
| Sélection de l'échantillon | [Construction des indicateurs et sélection des mesures d'IMC par intervalle d'âge](R/01-preparation.R) |
| Statistiques descriptives | [Distributions, pondérations, intervalles de confiance et cartes de prévalence](R/02-distributions.R) |
| Données manquantes | [Matrice des prédicteurs et essais d'imputation](R/03-imputation.R) |
| Modélisation | [Régressions logistiques, interactions et analyses complémentaires](R/04-modeles.R) |

## Périmètre du code

Les scripts R de juin 2023 comprennent également des explorations à d'autres âges. Les objets préfixés par `df3` renvoient à l'intervalle d'âge dont la moyenne est de 3,5 ans. Les analyses de l'article sont décrites aux pages 77 à 80 de la thèse.

Les scripts partagent des objets et se lisent par section. Ils utilisent notamment `haven`, `dplyr`, `survey`, `mice`, `ggplot2` et `sf`. Les fichiers SAS, les formats, les pondérations et les fonds de carte attendus dans `data/` ne sont pas distribués. La clé de jointure a été renommée `id_etude`.

Les fichiers de ce dépôt présentent le code d'analyse sans données individuelles. La syntaxe R a été vérifiée lors de la préparation de cette version. Les analyses n'ont pas été réexécutées et le code SAS n'a pas été testé.

[Autres travaux de recherche](https://github.com/camillelegal) · [Publications et communications](https://camillelegal.fr/contribution-scientifique)
