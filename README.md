# Prédire le prix d'un Airbnb à Paris (R)

Régression sur le prix par nuit, à partir des annonces Inside Airbnb.

**Voir l'analyse complète : [airbnb_paris.md](airbnb_paris.md)**

## Démarche
Nettoyage et exploration (tidyverse, ggplot2), tests statistiques,
création de variables, séparation par hôte, comparaison de modèles.

## Résultats (test)
- Modèle retenu : XGBoost
- R² : 0,75 (sur le log du prix)
- Erreur moyenne : 77 euros, erreur médiane : 40 euros
- Variable la plus importante : le nombre minimum de nuits

## Limites
Les logements à plus de 500 euros la nuit sont sous-estimés.
Le modèle vaut pour les prix entre 30 et 1 500 euros.

## Lancer le projet
1. Télécharger `listings.csv.gz` (Paris, 16 septembre 2026) sur
   https://insideairbnb.com/get-the-data/
2. Le décompresser dans `data/listings.csv`
3. `install.packages(c("tidyverse", "rmarkdown", "jsonlite", "ranger", "xgboost"))`
4. Ouvrir `airbnb_paris.Rmd` et cliquer sur Knit

Données : Inside Airbnb, licence CC BY 4.0.