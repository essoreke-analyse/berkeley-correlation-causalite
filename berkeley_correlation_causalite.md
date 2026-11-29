Corrélation ≠ Causalité. Le paradoxe de Simpson : le cas de Berkeley
(1973)
================
Essoréké KIHEOU

- [Préparation](#préparation)
  - [1. Les données](#1-les-données)
- [Étape 1 : la corrélation](#étape-1--la-corrélation)
  - [2. Le constat global](#2-le-constat-global)
- [Étape 2 : la question causale](#étape-2--la-question-causale)
  - [3. Le zoom par département](#3-le-zoom-par-département)
  - [4. L’explication : où chacun a
    postulé](#4-lexplication--où-chacun-a-postulé)
  - [5. Les modèles](#5-les-modèles)
  - [6. Le schéma causal, et ce qu’on peut vraiment
    conclure](#6-le-schéma-causal-et-ce-quon-peut-vraiment-conclure)
- [Conclusion](#conclusion)
  - [7. La leçon pour l’entreprise](#7-la-leçon-pour-lentreprise)

**Question :** les admissions à l’école doctorale de l’université de
Berkeley en 1973 montrent-elles une discrimination envers les femmes ?

**Message clé :** un chiffre global peut raconter l’inverse de la
réalité. Avant de conclure, il faut regarder par où passe l’effet.

**Le paradoxe de Simpson** (décrit par le statisticien Edward Simpson en
1951) : une tendance observée dans chaque groupe peut s’inverser quand
on regroupe les données. Les admissions à Berkeley en 1973 en sont
l’exemple le plus célèbre.

**Démarche en deux étapes :**

1.  **La corrélation** : constater que deux choses vont ensemble (ici,
    le sexe et l’admission).
2.  **La question causale** : se demander si l’une provoque l’autre
    (ici, le jury refuse-t-il les candidates *parce que* ce sont des
    femmes ?).

**Source :** Bickel, P. J., Hammel, E. A. et O’Connell, J. W. (1975).
*Sex bias in graduate admissions: Data from Berkeley.* Science, 187,
398–403. Les données sont incluses dans R (`datasets::UCBAdmissions`) :
les 6 plus grands départements, 4 526 candidatures.

``` r
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# Palette commune aux graphiques
ROUGE <- "#F05133"; BLEU <- "#58A6FF"; FOND <- "#0D1117"; GRIS <- "#9DA7B3"

theme_berkeley <- function(base = 16) {
  theme_minimal(base_size = base, base_family = "Inter") +
    theme(plot.background  = element_rect(fill = FOND, colour = NA),
          panel.background = element_rect(fill = FOND, colour = NA),
          panel.grid.major.x = element_blank(),
          panel.grid.minor   = element_blank(),
          panel.grid.major.y = element_line(colour = "#21262D"),
          text = element_text(colour = "white"),
          axis.text = element_text(colour = "white"),
          plot.title = element_text(face = "bold", size = rel(1.4)),
          plot.subtitle = element_text(colour = GRIS),
          plot.caption = element_text(colour = GRIS, hjust = 0),
          legend.position = "top", legend.title = element_blank())
}
```

# Préparation

## 1. Les données

`UCBAdmissions` est un tableau à 3 dimensions : admission × sexe ×
département. On le transforme en tableau classique.

``` r
df <- as.data.frame(UCBAdmissions) |>
  pivot_wider(names_from = Admit, values_from = Freq) |>
  rename(sexe = Gender, departement = Dept, admis = Admitted, refuses = Rejected) |>
  mutate(sexe = recode(sexe, Male = "Hommes", Female = "Femmes"),
         candidats = admis + refuses,
         taux = admis / candidats)

df
```

    ## # A tibble: 12 × 6
    ##    sexe   departement admis refuses candidats   taux
    ##    <fct>  <fct>       <dbl>   <dbl>     <dbl>  <dbl>
    ##  1 Hommes A             512     313       825 0.621 
    ##  2 Femmes A              89      19       108 0.824 
    ##  3 Hommes B             353     207       560 0.630 
    ##  4 Femmes B              17       8        25 0.68  
    ##  5 Hommes C             120     205       325 0.369 
    ##  6 Femmes C             202     391       593 0.341 
    ##  7 Hommes D             138     279       417 0.331 
    ##  8 Femmes D             131     244       375 0.349 
    ##  9 Hommes E              53     138       191 0.277 
    ## 10 Femmes E              94     299       393 0.239 
    ## 11 Hommes F              22     351       373 0.0590
    ## 12 Femmes F              24     317       341 0.0704

``` r
sum(df$candidats)
```

    ## [1] 4526

# Étape 1 : la corrélation

On constate un lien entre deux variables. À ce stade, on sait **que** le
sexe et l’admission sont liés, pas **pourquoi**.

## 2. Le constat global

``` r
global <- df |>
  group_by(sexe) |>
  summarise(admis = sum(admis), candidats = sum(candidats)) |>
  mutate(taux = admis / candidats)
global
```

    ## # A tibble: 2 × 4
    ##   sexe   admis candidats  taux
    ##   <fct>  <dbl>     <dbl> <dbl>
    ## 1 Hommes  1198      2691 0.445
    ## 2 Femmes   557      1835 0.304

``` r
# Test du khi-deux sur le tableau global admission × sexe
tableau_global <- margin.table(UCBAdmissions, c(1, 2))
chisq.test(tableau_global)
```

    ## 
    ##  Pearson's Chi-squared test with Yates' continuity correction
    ## 
    ## data:  tableau_global
    ## X-squared = 91.61, df = 1, p-value < 2.2e-16

**Lecture naïve :** 45 % des hommes sont admis contre 30 % des femmes,
et l’écart est très significatif. On serait tenté de conclure à une
discrimination.

Mais ce test mesure une **association**, pas une **cause**. Regardons
plus finement.

# Étape 2 : la question causale

Si le jury refusait les candidates parce que ce sont des femmes, l’écart
devrait se voir **à situation égale**, c’est-à-dire à l’intérieur de
chaque département. C’est ce que l’on vérifie maintenant.

## 3. Le zoom par département

``` r
par_dep <- df |>
  select(departement, sexe, taux) |>
  pivot_wider(names_from = sexe, values_from = taux) |>
  mutate(femmes_plus_admises = Femmes > Hommes)
par_dep
```

    ## # A tibble: 6 × 4
    ##   departement Hommes Femmes femmes_plus_admises
    ##   <fct>        <dbl>  <dbl> <lgl>              
    ## 1 A           0.621  0.824  TRUE               
    ## 2 B           0.630  0.68   TRUE               
    ## 3 C           0.369  0.341  FALSE              
    ## 4 D           0.331  0.349  TRUE               
    ## 5 E           0.277  0.239  FALSE              
    ## 6 F           0.0590 0.0704 TRUE

``` r
global_plot <- global |> mutate(departement = "Global")
donnees_graph <- bind_rows(global_plot, df) |>
  mutate(departement = factor(departement, levels = c("Global", LETTERS[1:6])),
         sexe = factor(sexe, levels = c("Hommes", "Femmes")))

g1 <- ggplot(donnees_graph, aes(departement, taux, fill = sexe)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = percent(taux, accuracy = 1)),
            position = position_dodge(width = 0.8), vjust = -0.5,
            colour = "white", size = 4.2, family = "Inter", fontface = "bold") +
  geom_vline(xintercept = 1.5, colour = GRIS, linetype = "dashed") +
  scale_fill_manual(values = c(Hommes = BLEU, Femmes = ROUGE)) +
  scale_y_continuous(labels = percent, limits = c(0, 0.92), expand = c(0, 0)) +
  labs(title = "Au global, les femmes sont moins admises.\nDépartement par département, c'est souvent l'inverse.",
       x = NULL, y = "Taux d'admission",
       caption = "Données : admissions à Berkeley en 1973, 6 départements, 4 526 candidatures (Bickel et al., 1975).") +
  theme_berkeley()
g1
```

![](berkeley_correlation_causalite_files/figure-gfm/graphique-departements-1.png)<!-- -->

**Le renversement :** dans 4 départements sur 6 (A, B, D, F), les femmes
sont admises **plus souvent** que les hommes. Dans le département A,
l’écart est de 20 points en leur faveur.

Comment l’écart global peut-il aller dans l’autre sens ? C’est le
**paradoxe de Simpson**.

## 4. L’explication : où chacun a postulé

``` r
dep <- df |>
  group_by(departement) |>
  summarise(candidats_total = sum(candidats),
            taux_dep = sum(admis) / sum(candidats),
            part_femmes = sum(candidats[sexe == "Femmes"]) / sum(candidats))
dep
```

    ## # A tibble: 6 × 4
    ##   departement candidats_total taux_dep part_femmes
    ##   <fct>                 <dbl>    <dbl>       <dbl>
    ## 1 A                       933   0.644       0.116 
    ## 2 B                       585   0.632       0.0427
    ## 3 C                       918   0.351       0.646 
    ## 4 D                       792   0.340       0.473 
    ## 5 E                       584   0.252       0.673 
    ## 6 F                       714   0.0644      0.478

``` r
g2 <- ggplot(dep, aes(part_femmes, taux_dep)) +
  geom_point(aes(size = candidats_total), colour = ROUGE, alpha = 0.9) +
  geom_text(aes(label = paste("Dép.", departement),
                hjust = ifelse(departement == "B", 1.25, 0.5),
                vjust = ifelse(departement == "B", 0.5, -1.3)),
            colour = "white", family = "Inter", fontface = "bold", size = 5) +
  scale_size(range = c(5, 14), guide = "none") +
  scale_x_continuous(labels = percent, limits = c(-0.08, 0.75)) +
  scale_y_continuous(labels = percent, limits = c(0, 0.75)) +
  labs(title = "Les femmes ont surtout postulé\ndans les départements les plus sélectifs.",
       x = "Part de femmes parmi les candidats",
       y = "Taux d'admission du département",
       caption = "Taille des points : nombre de candidats.") +
  theme_berkeley() +
  theme(panel.grid.major.x = element_line(colour = "#21262D"))
g2
```

![](berkeley_correlation_causalite_files/figure-gfm/graphique-selectivite-1.png)<!-- -->

Les hommes ont surtout postulé dans les départements A et B, qui
admettent plus de 60 % des candidats. Les femmes ont surtout postulé
dans les départements C à F, beaucoup plus sélectifs. Le taux global des
femmes est donc tiré vers le bas par **le choix du département**, et non
par la décision d’admission elle-même.

## 5. Les modèles

#### Régression logistique

On compare l’effet du sexe **sans** et **avec** le département.

``` r
df_glm <- df |> mutate(sexe = relevel(factor(sexe), ref = "Hommes"))

m1 <- glm(cbind(admis, refuses) ~ sexe, family = binomial, data = df_glm)
m2 <- glm(cbind(admis, refuses) ~ sexe + departement, family = binomial, data = df_glm)

resume <- function(m, nom) {
  rc <- exp(coef(m)["sexeFemmes"])
  ic <- exp(confint.default(m)["sexeFemmes", ])
  p  <- summary(m)$coefficients["sexeFemmes", "Pr(>|z|)"]
  data.frame(modele = nom, rapport_de_cotes = round(rc, 2),
             ic_bas = round(ic[1], 2), ic_haut = round(ic[2], 2), p_valeur = signif(p, 2))
}
rbind(resume(m1, "Sans département"), resume(m2, "Avec département"))
```

    ##                       modele rapport_de_cotes ic_bas ic_haut p_valeur
    ## sexeFemmes  Sans département             0.54   0.48    0.62  1.3e-21
    ## sexeFemmes1 Avec département             1.11   0.94    1.29  2.2e-01

#### Test de Cochran-Mantel-Haenszel

Ce test vérifie s’il existe un lien entre le sexe et l’admission **à
l’intérieur** de chaque département.

``` r
mantelhaen.test(UCBAdmissions)
```

    ## 
    ##  Mantel-Haenszel chi-squared test with continuity correction
    ## 
    ## data:  UCBAdmissions
    ## Mantel-Haenszel X-squared = 1.4269, df = 1, p-value = 0.2323
    ## alternative hypothesis: true common odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  0.7719074 1.0603298
    ## sample estimates:
    ## common odds ratio 
    ##         0.9046968

**Lecture :**

- Sans le département, être une femme est associé à des chances
  d’admission presque deux fois plus faibles (rapport de cotes ≈ 0,54).
- À département égal, l’effet disparaît : le rapport de cotes est proche
  de 1 et n’est pas significatif.

Remarque sur le sens des rapports de cotes : la régression compare les
**femmes aux hommes** (≈ 1,11), alors que `mantelhaen.test` suit l’ordre
du tableau `UCBAdmissions` et compare les **hommes aux femmes** (≈
0,90). Ces deux valeurs sont l’inverse l’une de l’autre (1 / 1,11 ≈
0,90) : les deux méthodes disent la même chose.

#### L’effet est-il le même dans tous les départements ?

Les tests précédents supposent un rapport de cotes commun à tous les
départements. On le vérifie en ajoutant une interaction
`sexe × département` (une alternative au test de Breslow-Day).

``` r
m3 <- glm(cbind(admis, refuses) ~ sexe * departement, family = binomial, data = df_glm)
anova(m2, m3, test = "Chisq")
```

    ## Analysis of Deviance Table
    ## 
    ## Model 1: cbind(admis, refuses) ~ sexe + departement
    ## Model 2: cbind(admis, refuses) ~ sexe * departement
    ##   Resid. Df Resid. Dev Df Deviance Pr(>Chi)   
    ## 1         5     20.204                        
    ## 2         0      0.000  5   20.204 0.001144 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
# Rapport de cotes femmes / hommes dans chaque département
df |>
  group_by(departement) |>
  summarise(rapport_de_cotes = (admis[sexe == "Femmes"] / refuses[sexe == "Femmes"]) /
                               (admis[sexe == "Hommes"] / refuses[sexe == "Hommes"])) |>
  mutate(rapport_de_cotes = round(rapport_de_cotes, 2))
```

    ## # A tibble: 6 × 2
    ##   departement rapport_de_cotes
    ##   <fct>                  <dbl>
    ## 1 A                       2.86
    ## 2 B                       1.25
    ## 3 C                       0.88
    ## 4 D                       1.09
    ## 5 E                       0.82
    ## 6 F                       1.21

L’interaction est significative : l’effet du sexe n’est pas le même
partout. Cela vient surtout du département A, où les femmes ont environ
2,9 fois plus de chances d’être admises que les hommes. Dans les cinq
autres départements, les rapports de cotes restent proches de 1. Le
message principal ne change pas : rien n’indique un désavantage des
femmes à département égal.

## 6. Le schéma causal, et ce qu’on peut vraiment conclure

    Sexe ──► Choix du département ──► Admission
      └──────────────(effet direct ?)─────────┘

Le département est une **variable médiatrice** : il se trouve *sur le
chemin* entre le sexe et l’admission. Ce n’est pas une cause commune aux
deux, comme la chaleur dans l’exemple des glaces et des noyades.

**Ce qu’on peut conclure :**

- l’écart global ne vient pas des décisions d’admission prises dans
  chaque département ;
- il s’explique par le fait que les femmes postulaient davantage dans
  les départements les plus sélectifs.

**Ce qu’on ne peut pas conclure :**

- pourquoi les femmes choisissaient ces départements (orientation,
  contraintes, normes sociales…) : les données ne le disent pas ;
- qu’il n’existe aucune discrimination : d’autres facteurs non observés
  (comme le profil des candidats) pourraient jouer, et ils ne figurent
  pas dans ces données.

# Conclusion

## 7. La leçon pour l’entreprise

Le même piège existe partout où l’on compare des moyennes globales :

- un taux de conversion qui baisse alors qu’il progresse dans chaque
  canal, parce que le mélange des canaux a changé ;
- un taux de sinistres qui varie entre deux agences seulement parce que
  leurs portefeuilles de clients sont différents.

**Avant de décider à partir d’un indicateur global, il faut le découper
et se demander par où passe l’effet.**
