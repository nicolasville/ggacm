# ggacm

Il n’est pas facile d’utiliser des packages plus anciens comme
FactoMineR (première version en 2006) avec les packages les plus
modernes. R a beaucoup changé depuis sa création, tout particulièrement,
depuis l’apparition de l’écosystème de packages `tidyverse` au milieu
des années 2010[^1]. Plusieurs changement de philosophie dans la manière
de construire des fonctions on eu lieu. Parmi eux, la primauté donné à
la représentation des données sous formes de `data frame` au format
“tidy” (une observation par ligne, une variable par colonne, valeur par
cellule).

Cette nouvelle philosophie pose problème quand les anciens packages
(comme FactoMineR) ont tendance à stocker leurs résultats dans des
objets structurés de manière plus originales.
[`FactoMineR::MCA()`](https://rdrr.io/pkg/FactoMineR/man/MCA.html)
renvoie par exemple une liste structurée de la sorte : pour les
variables, une matrice avec les coordonnées, une matrice avec les
contributions, une matrice avec les cosinus carré… ; la même chose pour
les individus ; … Ces résultats ne sont pas facilement manipulables. La
plupart des gens sont beaucoup plus familier avec les outils de
manipulation de data frames, qui ne fonctionnent pas pour des matrices.
De plus, la production de graphique, qui se déroule sur R avec
l’extension `ggplot2`, demande de remettre ces données au format *tidy*,
ce qui est généralement compliqué[^2]. La plupart des packages qui
produisent des graphiques d’analyse factorielle (`factoextra` par
exemple) génèrent d’ailleurs directement les graphiques, sans nous
laisser manipuler ces données auparavant.

Ce package à donc deux fonctions : mettre en ordre les données produite
par
[`FactoMineR::MCA()`](https://rdrr.io/pkg/FactoMineR/man/MCA.html)[^3],
et faciliter la production de graphiques avec `ggplot2` qui soit
flexibles.

## Installation

N’étant pas diponible sur CRAN, mais uniquement sur Github, il est un
peu plus compliqué d’installer ce package. Il faut installer le package
`pak` si ce n’est pas déjà fait.

``` r

# install.packages("pak")
pak::pak("nicolasville/ggacm")
```

## Utilisation

Pour plus de détails sur l’utilisation de ce package, voir la [page
dédiée](https://nicolasville.github.io/ggacm/articles/ACM-avec-R.html).

[^1]: Le succès de cet écosystème s’explique par la simplicité de son
    interface, mais aussi le recrutement de son créateur en 2012 dans
    l’entreprise RStudio. Contrairement à la plupart des développeurs de
    packages d’un logiciel open source, Hadley Wickam est rémunéré et
    peut consacrer la majeure partie de son temps de travail au
    développement sur R. En étant à RStudio, principal IDE pour R, ses
    packages bénéficient par ailleurs d’une intégration au sein même de
    l’IDE. Pour plus de détails, voir [la petite histoire qu’en a fait
    Hadley Wickham](https://hadley.github.io/25-tidyverse-history/).

[^2]: Voir le [billet de blog d’Anton
    Perdoncin](https://quanti.hypotheses.org/1871) qui a été une source
    d’inspiration pour ce package.

[^3]: Un peu comme le fait le package
    [`broom`](https://broom.tidymodels.org/) avec des modèles de
    régressions.
