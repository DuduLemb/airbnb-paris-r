airbnb-paris-r
================
LEMBE ENRIQUE DUHANE
2026-12-29

On veut prédire le **prix par nuit** d’une annonce (en euros). C’est une
**régression**. Données : Inside Airbnb, 16 septembre 2026 (CC BY 4.0).

## 1. Chargement

``` r
library(tidyverse)
```

    ## Warning: le package 'tidyverse' a été compilé avec la version R 4.5.3

    ## Warning: le package 'ggplot2' a été compilé avec la version R 4.5.3

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.6
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.5     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
df <- read_csv("data/listings.csv", guess_max = Inf)
```

    ## Rows: 77149 Columns: 90
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (20): listing_url, source, name, description, picture_url, host_url, ho...
    ## dbl  (47): id, scrape_id, host_id, host_profile_id, hosts_time_as_user_years...
    ## lgl  (17): neighborhood_overview, host_since, host_response_time, host_respo...
    ## date  (6): last_scraped, price_quote_checkin_date, price_quote_checkout_date...
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
dim(df)   # lignes, colonnes
```

    ## [1] 77149    90

## 2. Nettoyage

On enchaîne les opérations avec `|>`, qui se lit « puis » :

- retirer les colonnes vides ou à valeur unique ;
- convertir le prix (texte) en nombre et retirer les prix manquants ;
- retirer les **fuites de données** : des colonnes qui contiennent déjà
  le prix ;
- garder les prix entre 30 et 1 500 euros, puis calculer leur
  logarithme.

``` r
df <- df |>
  select(where(~ n_distinct(.x, na.rm = TRUE) > 1)) |>
  mutate(price = parse_number(price)) |>
  filter(!is.na(price)) |>
  select(-starts_with("price_quote"), -estimated_revenue_l365d) |>
  filter(between(price, 30, 1500)) |>
  mutate(log_price = log(price))

dim(df)
```

    ## [1] 42843    69

``` r
summary(df$price)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   30.04  138.01  215.45  284.28  349.50 1500.00

Il reste **42 843 annonces et 69 colonnes** (dont `log_price`). Le prix
médian est de 215 euros, la moyenne de 284 : quelques logements chers
tirent la moyenne vers le haut.

## 3. Exploration du prix

### 3.1 Distribution

``` r
BLEU <- "#257de0"
theme_set(theme_minimal(base_size = 13))   # style commun à tous les graphiques

ggplot(df, aes(x = price)) +
  geom_histogram(bins = 50, fill = BLEU) +
  labs(title = "Prix par nuit", x = "euros", y = "annonces")
```

![](airbnb-paris-r_files/figure-gfm/distribution-1.png)<!-- -->

``` r
ggplot(df, aes(x = price)) +
  geom_histogram(bins = 50, fill = BLEU) +
  scale_x_log10() +
  labs(title = "Prix par nuit (échelle logarithmique)", x = "euros", y = "annonces")
```

![](airbnb-paris-r_files/figure-gfm/distribution-2.png)<!-- -->

``` r
asymetrie <- function(x) mean((x - mean(x))^3) / sd(x)^3
asymetrie(df$price)
```

    ## [1] 2.079246

``` r
asymetrie(df$log_price)
```

    ## [1] 0.1302811

``` r
set.seed(42)
shapiro.test(sample(df$log_price, 5000))   # limité à 5 000 valeurs
```

    ## 
    ##  Shapiro-Wilk normality test
    ## 
    ## data:  sample(df$log_price, 5000)
    ## W = 0.99678, p-value = 6.653e-09

**Interprétation :** le prix est très étiré vers la droite (asymétrie
2,08). En logarithme, il devient presque symétrique (0,13) : on prédira
donc `log_price`.

**Test de Shapiro-Wilk** (normalité) : p \< 0,001, la normalité stricte
est rejetée. Avec 5 000 valeurs, un petit écart suffit ; W = 0,997,
proche de 1, montre que la forme reste très correcte.

### 3.2 Type de logement

``` r
ggplot(df, aes(x = reorder(room_type, price, median), y = price)) +
  geom_violin(fill = BLEU, alpha = 0.3, colour = NA) +
  geom_boxplot(width = 0.15, outlier.shape = NA) +
  scale_y_log10() +
  coord_flip() +
  labs(title = "Prix selon le type de logement", x = NULL, y = "euros (échelle log)")
```

![](airbnb-paris-r_files/figure-gfm/type_logement-1.png)<!-- -->

``` r
df |>
  group_by(room_type) |>
  summarise(annonces = n(), prix_median = median(price))
```

    ## # A tibble: 4 × 3
    ##   room_type       annonces prix_median
    ##   <chr>              <int>       <dbl>
    ## 1 Entire home/apt    37542        224.
    ## 2 Hotel room           275        334.
    ## 3 Private room        4915        156 
    ## 4 Shared room          111         59

``` r
test <- kruskal.test(price ~ room_type, data = df)
test
```

    ## 
    ##  Kruskal-Wallis rank sum test
    ## 
    ## data:  price by room_type
    ## Kruskal-Wallis chi-squared = 1212.8, df = 3, p-value < 2.2e-16

``` r
(test$statistic - 4 + 1) / (nrow(df) - 4)   # taille d'effet epsilon² (4 groupes)
```

    ## Kruskal-Wallis chi-squared 
    ##                 0.02824079

**Interprétation :** le « violon » montre où se concentrent les prix, la
boîte montre la médiane. Les médianes vont de 59 euros (chambre
partagée) à 334 (hôtel).

**Test de Kruskal-Wallis :** p \< 0,001, au moins un type diffère. Mais
epsilon² = 0,03 : l’effet est **faible**.

### 3.3 Capacité d’accueil

``` r
par_capacite <- df |>
  group_by(accommodates) |>
  summarise(prix_median = median(price), annonces = n())

ggplot(par_capacite, aes(x = accommodates, y = prix_median)) +
  geom_line(colour = BLEU) +
  geom_point(aes(size = annonces), colour = BLEU) +   # gros point = beaucoup d'annonces
  scale_x_continuous(breaks = 1:16) +
  labs(title = "Prix médian selon le nombre de voyageurs",
       x = "voyageurs", y = "euros")
```

![](airbnb-paris-r_files/figure-gfm/capacite-1.png)<!-- -->

``` r
for (v in c("accommodates", "bedrooms", "beds")) {
  test <- cor.test(df[[v]], df$price, method = "spearman", exact = FALSE)
  print(paste(v, round(test$estimate, 2), format.pval(test$p.value)))
}
```

    ## [1] "accommodates 0.58 < 2.22e-16"
    ## [1] "bedrooms 0.51 < 2.22e-16"
    ## [1] "beds 0.51 < 2.22e-16"

**Interprétation :** le prix médian monte d’environ 84 euros (1
voyageur) à 700 (10 voyageurs). Au-delà, les petits points montrent peu
d’annonces : les valeurs sont moins fiables.

**Corrélation de Spearman** (les deux montent-ils ensemble ?) : 0,58
pour la capacité, 0,51 pour les chambres et les lits, p \< 0,001. Le
lien est **assez fort**.

### 3.4 Arrondissement

``` r
par_quartier <- df |>
  group_by(neighbourhood_cleansed) |>
  summarise(prix_median = median(price))

ggplot(par_quartier, aes(x = prix_median,
                         y = reorder(neighbourhood_cleansed, prix_median))) +
  geom_segment(aes(xend = 0, yend = neighbourhood_cleansed), colour = "grey70") +
  geom_point(colour = BLEU, size = 3) +
  labs(title = "Prix médian par arrondissement", x = "euros", y = NULL)
```

![](airbnb-paris-r_files/figure-gfm/arrondissement-1.png)<!-- -->

``` r
test <- kruskal.test(price ~ factor(neighbourhood_cleansed), data = df)
test
```

    ## 
    ##  Kruskal-Wallis rank sum test
    ## 
    ## data:  price by factor(neighbourhood_cleansed)
    ## Kruskal-Wallis chi-squared = 4133.7, df = 19, p-value < 2.2e-16

``` r
(test$statistic - 20 + 1) / (nrow(df) - 20)   # epsilon² (20 arrondissements)
```

    ## Kruskal-Wallis chi-squared 
    ##                 0.09608594

**Interprétation :** ce graphique « sucette » classe les
arrondissements. Le prix médian va de 148 euros (Ménilmontant) à 327
(Élysée), soit plus du double.

**Test de Kruskal-Wallis :** p \< 0,001, au moins un arrondissement
diffère. L’effet (epsilon² = 0,10) est **modéré**, plus fort que celui
du type de logement (0,03).

## 4. Création de variables

### 4.1 Salles de bain

La colonne est un texte (ex. « 1 shared bath »). On en tire un nombre et
une indication « partagée ».

``` r
df <- df |>
  mutate(
    texte_sdb = str_to_lower(bathrooms_text),
    nb_sdb = parse_number(str_extract(texte_sdb, "\\d+\\.?\\d*")),
    nb_sdb = if_else(is.na(nb_sdb) & str_detect(texte_sdb, "half-bath"), 0.5, nb_sdb),
    sdb_partagee = as.integer(coalesce(str_detect(texte_sdb, "shared"), FALSE))
  ) |>
  select(-texte_sdb)

sum(is.na(df$nb_sdb))   # valeurs manquantes, traitées plus tard
```

    ## [1] 43

### 4.2 Équipements

``` r
library(jsonlite)
```

    ## 
    ## Attachement du package : 'jsonlite'

    ## L'objet suivant est masqué depuis 'package:purrr':
    ## 
    ##     flatten

``` r
equipements <- c(clim = "air conditioning|central air", lave_vaisselle = "dishwasher",
                 baignoire = "bathtub", balcon = "balcony", ascenseur = "elevator")
texte <- str_to_lower(df$amenities)

for (nom in names(equipements)) {
  df[[nom]] <- as.integer(str_detect(texte, equipements[[nom]]))   # 1 = présent
}
df$nb_equipements <- map_int(df$amenities, ~ length(fromJSON(.x)))

comparaison <- df |>
  pivot_longer(all_of(names(equipements)), names_to = "equipement", values_to = "present") |>
  group_by(equipement, present) |>
  summarise(prix_median = median(price), .groups = "drop") |>
  mutate(present = if_else(present == 1, "avec", "sans"))

ggplot(comparaison, aes(x = prix_median, y = equipement, fill = present)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c(avec = BLEU, sans = "#8a8f98")) +
  labs(title = "Prix médian avec et sans équipement", x = "euros", y = NULL, fill = NULL)
```

![](airbnb-paris-r_files/figure-gfm/equipements-1.png)<!-- -->

``` r
for (nom in names(equipements)) {
  avec <- df$price[df[[nom]] == 1]
  sans <- df$price[df[[nom]] == 0]
  test <- wilcox.test(avec, sans)
  effet <- 2 * unname(test$statistic) / (length(avec) * length(sans)) - 1
  print(paste(nom, format.pval(test$p.value), round(effet, 2)))
}
```

    ## [1] "clim < 2.22e-16 0.41"
    ## [1] "lave_vaisselle < 2.22e-16 0.37"
    ## [1] "baignoire < 2.22e-16 0.24"
    ## [1] "balcon < 2.22e-16 0.18"
    ## [1] "ascenseur < 2.22e-16 0.17"

**Interprétation :** les logements équipés sont plus chers, surtout avec
la climatisation (322 contre 194 euros).

**Test de Wilcoxon** (appelé aussi Mann-Whitney, compare deux groupes) :
p \< 0,001 partout. Taille d’effet : clim 0,41, lave-vaisselle 0,37,
baignoire 0,24, balcon 0,18, ascenseur 0,17. Ce n’est pas une preuve de
cause : un logement climatisé est peut-être aussi plus haut de gamme.

### 4.3 Distance au centre

Distance à vol d’oiseau jusqu’à Notre-Dame (formule de Haversine).

``` r
rad <- function(x) x * pi / 180   # degrés vers radians

df <- df |>
  mutate(a = sin(rad(latitude - 48.8530) / 2)^2 +
           cos(rad(latitude)) * cos(rad(48.8530)) * sin(rad(longitude - 2.3499) / 2)^2,
         distance_centre = 2 * 6371 * asin(sqrt(a))) |>
  select(-a)

df |>
  mutate(tranche = cut(distance_centre, c(0, 1, 2, 3, 4, 5, 6, Inf))) |>
  group_by(tranche) |>
  summarise(prix_median = median(price)) |>
  ggplot(aes(x = tranche, y = prix_median)) +
  geom_col(fill = BLEU) +
  labs(title = "Prix médian selon la distance au centre", x = "kilomètres", y = "euros")
```

![](airbnb-paris-r_files/figure-gfm/distance-1.png)<!-- -->

``` r
cor.test(df$distance_centre, df$price, method = "spearman", exact = FALSE)
```

    ## 
    ##  Spearman's rank correlation rho
    ## 
    ## data:  df$distance_centre and df$price
    ## S = 1.5306e+13, p-value < 2.2e-16
    ## alternative hypothesis: true rho is not equal to 0
    ## sample estimates:
    ##        rho 
    ## -0.1678371

**Interprétation :** le prix baisse quand on s’éloigne, de 282 euros
(moins de 1 km) à 184 (4 à 5 km), puis remonte un peu.

**Corrélation de Spearman :** -0,17, p \< 0,001. Le lien est **faible**
et pas tout à fait régulier.

## 5. Modélisation

### 5.1 Séparation par hôte

Un hôte peut avoir des dizaines d’annonces presque identiques. On met
donc **tous ses logements** du même côté. Le test (20 % des hôtes) est
gardé pour la fin.

``` r
num <- c("accommodates", "bedrooms", "beds", "nb_sdb", "sdb_partagee", "nb_equipements",
         "clim", "lave_vaisselle", "baignoire", "balcon", "ascenseur", "distance_centre",
         "latitude", "longitude", "minimum_nights", "availability_365", "number_of_reviews",
         "review_scores_rating", "calculated_host_listings_count")
cat_ <- c("room_type", "property_type", "neighbourhood_cleansed", "host_is_superhost")

data <- df |> select(host_id, log_price, price, all_of(c(num, cat_)))

set.seed(42)
hotes <- unique(data$host_id)
hotes_test <- sample(hotes, round(0.2 * length(hotes)))
test  <- data |> filter(host_id %in% hotes_test)
train <- data |> filter(!host_id %in% hotes_test)
c(nrow(train), nrow(test))
```

    ## [1] 34899  7944

``` r
# 5 "plis" pour la validation croisée, là aussi par hôte
hotes_train <- unique(train$host_id)
numero <- sample(rep(1:5, length.out = length(hotes_train)))
train$pli <- numero[match(train$host_id, hotes_train)]
```

### 5.2 Préparation et évaluation

Deux fonctions :

- `preparer` remplace les valeurs manquantes par la médiane et regroupe
  les catégories rares dans « Autre », avec des règles apprises **sur
  les données d’apprentissage seulement** ;
- `evaluer` apprend sur 4 plis, vérifie sur le 5e, et recommence 5 fois.

``` r
preparer <- function(app, nouv) {
  for (v in num) {
    med <- median(app[[v]], na.rm = TRUE)
    app[[v]]  <- coalesce(app[[v]], med)
    nouv[[v]] <- coalesce(nouv[[v]], med)
  }
  for (v in cat_) {
    a <- as.character(app[[v]])
    b <- as.character(nouv[[v]])
    frequentes <- names(which(table(a) >= 50))
    niveaux <- c(frequentes, "Autre")
    app[[v]]  <- factor(if_else(a %in% frequentes, a, "Autre"), levels = niveaux)
    nouv[[v]] <- factor(if_else(b %in% frequentes, b, "Autre"), levels = niveaux)
  }
  list(app = app, nouv = nouv)
}

evaluer <- function(modele) {
  r2 <- c(); mae <- c()
  for (k in 1:5) {
    p <- preparer(filter(train, pli != k), filter(train, pli == k))
    pred <- modele(p$app, p$nouv)
    y <- p$nouv$log_price
    r2[k]  <- 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
    mae[k] <- mean(abs(p$nouv$price - exp(pred)))
  }
  tibble(R2 = mean(r2), ecart_type = sd(r2), MAE = mean(mae))
}
```

### 5.3 Baseline et régression linéaire

``` r
formule <- reformulate(c(num, cat_), response = "log_price")   # log_price ~ toutes les variables

baseline   <- function(app, nouv) rep(median(app$log_price), nrow(nouv))
regression <- function(app, nouv) predict(lm(formule, data = app), nouv)

evaluer(baseline)
```

    ## # A tibble: 1 × 3
    ##         R2 ecart_type   MAE
    ##      <dbl>      <dbl> <dbl>
    ## 1 -0.00503    0.00604  149.

``` r
evaluer(regression)
```

    ## # A tibble: 1 × 3
    ##      R2 ecart_type   MAE
    ##   <dbl>      <dbl> <dbl>
    ## 1 0.536     0.0172  101.

**Interprétation :**

| Modèle                 | R²   | MAE       |
|------------------------|------|-----------|
| Baseline (prix médian) | 0,00 | 149 euros |
| Régression linéaire    | 0,54 | 101 euros |

Le **R²** est la part des variations du log-prix expliquée, la **MAE**
l’erreur moyenne en euros. La régression réduit l’erreur d’environ un
tiers et reste stable d’un pli à l’autre (+/- 0,02).

### 5.4 Modèles à arbres

- **Random Forest** : moyenne de nombreux arbres indépendants.
- **XGBoost** : des arbres ajoutés un par un, chacun corrigeant les
  erreurs des précédents.

``` r
library(ranger)
```

    ## Warning: le package 'ranger' a été compilé avec la version R 4.5.3

``` r
library(xgboost)
```

    ## Warning: le package 'xgboost' a été compilé avec la version R 4.5.3

``` r
foret <- function(app, nouv) {
  m <- ranger(formule, data = app, num.trees = 200, mtry = 9, min.node.size = 5, seed = 42)
  predict(m, data = nouv)$predictions
}

boosting <- function(app, nouv, eta = 0.03, profondeur = 6) {
  X_app  <- model.matrix(formule, app)[, -1]    # catégories transformées en colonnes 0/1
  X_nouv <- model.matrix(formule, nouv)[, -1]
  set.seed(42)
  d <- xgb.DMatrix(X_app, label = app$log_price)
  m <- xgb.train(params = list(objective = "reg:squarederror", eta = eta, max_depth = profondeur,
                               min_child_weight = 10, subsample = 0.8),
                 data = d, nrounds = 800)
  predict(m, xgb.DMatrix(X_nouv))
}

evaluer(foret)
```

    ## # A tibble: 1 × 3
    ##      R2 ecart_type   MAE
    ##   <dbl>      <dbl> <dbl>
    ## 1 0.728     0.0151  80.4

``` r
evaluer(boosting)
```

    ## # A tibble: 1 × 3
    ##      R2 ecart_type   MAE
    ##   <dbl>      <dbl> <dbl>
    ## 1 0.759     0.0128  75.7

### 5.5 Réglage de XGBoost

On teste 6 combinaisons : `eta` (vitesse d’apprentissage) et la
profondeur des arbres.

``` r
grille <- expand.grid(eta = c(0.03, 0.1), profondeur = c(4, 6, 8))

resultats <- map_dfr(1:nrow(grille), function(i) {
  evaluer(function(a, n) boosting(a, n, grille$eta[i], grille$profondeur[i]))
})
bind_cols(grille, resultats) |> arrange(MAE)
```

    ##    eta profondeur        R2 ecart_type      MAE
    ## 1 0.03          6 0.7594118 0.01276351 75.67999
    ## 2 0.03          8 0.7565923 0.01387439 75.92734
    ## 3 0.10          4 0.7553221 0.01051418 76.19001
    ## 4 0.03          4 0.7551060 0.01081042 76.54741
    ## 5 0.10          6 0.7458957 0.01253466 77.70406
    ## 6 0.10          8 0.7378504 0.01551874 78.85282

### 5.6 Comparaison

``` r
erreurs <- function(modele) {          # erreur en euros, annonce par annonce
  unlist(lapply(1:5, function(k) {
    p <- preparer(filter(train, pli != k), filter(train, pli == k))
    abs(p$nouv$price - exp(modele(p$app, p$nouv)))
  }))
}

e <- list(Baseline = erreurs(baseline), "Régression" = erreurs(regression),
          "Random Forest" = erreurs(foret), XGBoost = erreurs(boosting))

tibble(modele = names(e), MAE = map_dbl(e, mean)) |>
  ggplot(aes(x = MAE, y = reorder(modele, -MAE))) +
  geom_col(fill = BLEU) +
  geom_text(aes(label = round(MAE)), hjust = -0.2) +
  expand_limits(x = 165) +
  labs(title = "Erreur moyenne par modèle (plus bas = mieux)", x = "euros", y = NULL)
```

![](airbnb-paris-r_files/figure-gfm/comparaison-1.png)<!-- -->

``` r
wilcox.test(e$XGBoost, e$`Random Forest`, paired = TRUE)
```

    ## 
    ##  Wilcoxon signed rank test with continuity correction
    ## 
    ## data:  e$XGBoost and e$`Random Forest`
    ## V = 255950339, p-value < 2.2e-16
    ## alternative hypothesis: true location shift is not equal to 0

**Interprétation :**

| Modèle                           | R²   | MAE       |
|----------------------------------|------|-----------|
| Baseline                         | 0,00 | 149 euros |
| Régression linéaire              | 0,54 | 101 euros |
| Random Forest                    | 0,73 | 81 euros  |
| XGBoost (eta 0,03, profondeur 6) | 0,76 | 76 euros  |

Les arbres font nettement mieux que la droite : les relations ne sont
pas linéaires.

**Test de Wilcoxon apparié** (mêmes annonces, deux modèles) : p \<
0,001, XGBoost et Random Forest diffèrent réellement. L’écart reste
modeste (environ 5 euros). On retient **XGBoost**.

## 6. Évaluation finale

On apprend sur tout l’entraînement, puis on utilise le test **une seule
fois**.

``` r
p <- preparer(train, test)
set.seed(42)
final <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.03, max_depth = 6,
                                 min_child_weight = 10, subsample = 0.8),
                   data = xgb.DMatrix(model.matrix(formule, p$app)[, -1], label = p$app$log_price),
                   nrounds = 800)

predire <- function(d) predict(final, xgb.DMatrix(model.matrix(formule, d)[, -1]))
r2 <- function(y, pred) 1 - sum((y - pred)^2) / sum((y - mean(y))^2)

res <- p$nouv |>
  mutate(pred_log = predire(p$nouv), pred = exp(pred_log), residu = log_price - pred_log)

r2(res$log_price, res$pred_log)
```

    ## [1] 0.7438641

``` r
mean(abs(res$price - res$pred))     # erreur moyenne
```

    ## [1] 76.95788

``` r
median(abs(res$price - res$pred))   # erreur médiane
```

    ## [1] 39.98361

``` r
ggplot(res, aes(x = log_price, y = pred_log)) +
  geom_point(alpha = 0.2, size = 0.8, colour = BLEU) +
  geom_abline(slope = 1, intercept = 0) +     # prédiction parfaite
  labs(title = "Prédit contre réel", x = "log(prix réel)", y = "log(prix prédit)")
```

![](airbnb-paris-r_files/figure-gfm/test_final-1.png)<!-- -->

``` r
mean(res$residu)
```

    ## [1] -0.009155243

``` r
cor.test(res$pred_log, abs(res$residu), method = "spearman", exact = FALSE)
```

    ## 
    ##  Spearman's rank correlation rho
    ## 
    ## data:  res$pred_log and abs(res$residu)
    ## S = 7.485e+10, p-value < 2.2e-16
    ## alternative hypothesis: true rho is not equal to 0
    ## sample estimates:
    ##       rho 
    ## 0.1041704

**Interprétation :** R² = 0,75, proche de la validation croisée (0,76) :
pas de surapprentissage visible. L’erreur moyenne est de 77 euros, et
une annonce sur deux a moins de 40 euros d’erreur. Les résidus sont
centrés près de zéro. **Spearman** (0,11, p \< 0,001) : l’erreur
augmente très légèrement avec le prix prédit.

**Limite :** au-delà de 500 euros, les prix sont sous-estimés (environ
215 euros en moyenne).

## 7. Importance des variables

On **mélange** une variable au hasard : plus le R² baisse, plus elle
était utile.

``` r
score <- r2(res$log_price, res$pred_log)
set.seed(42)

importance <- map_dfr(c(num, cat_), function(v) {
  melange <- p$nouv
  melange[[v]] <- sample(melange[[v]])
  tibble(variable = v, baisse = score - r2(melange$log_price, predire(melange)))
})

importance |>
  slice_max(baisse, n = 10) |>
  ggplot(aes(x = baisse, y = reorder(variable, baisse))) +
  geom_col(fill = BLEU) +
  labs(title = "Les 10 variables les plus importantes", x = "baisse du R²", y = NULL)
```

![](airbnb-paris-r_files/figure-gfm/importance-1.png)<!-- -->

``` r
df |>
  filter(!is.na(minimum_nights)) |>
  mutate(tranche = cut(minimum_nights, c(0, 1, 3, 7, 29, 31, 89, Inf))) |>
  group_by(tranche) |>
  summarise(annonces = n(), prix_median = median(price))
```

    ## # A tibble: 7 × 3
    ##   tranche  annonces prix_median
    ##   <fct>       <int>       <dbl>
    ## 1 (0,1]       15762       246  
    ## 2 (1,3]       15584       229. 
    ## 3 (3,7]        5064       239. 
    ## 4 (7,29]        570       159. 
    ## 5 (29,31]      5000        91.6
    ## 6 (31,89]       211        80.6
    ## 7 (89,Inf]      536        90.8

**Interprétation :** le **nombre minimum de nuits** est de loin la
variable la plus importante, devant la capacité et la disponibilité.
Jusqu’à 7 nuits, le prix médian est d’environ 230 à 246 euros ; à partir
de 30 nuits, il tombe entre 81 et 92 euros. Ce sont deux marchés :
séjour touristique et location de moyenne durée.
