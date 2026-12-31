# LatentClass — L'analyse en classes latentes

**Repérer des groupes cachés à partir de variables catégorielles, choisir le nombre de classes et interpréter leurs profils.**

LatentClass est une application pédagogique **R/Shiny**, en français, consacrée à l'analyse en classes latentes (LCA). On peut simuler des données dont on connaît les vraies classes, charger un exemple ou importer son propre fichier. L'application estime des modèles de 1 à k classes, aide à choisir le nombre de classes, vérifie l'indépendance locale et interprète la solution retenue.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/LatentClass/)
- [Consulter le manuel pédagogique](https://dcstats.org/LatentClass/)

## Objectifs pédagogiques

- comprendre les deux familles de paramètres : proportions des classes et probabilités conditionnelles des réponses;
- choisir le nombre de classes avec les critères d'information (AIC, BIC…), l'entropie et les tests LMR et BLRT, sans s'en remettre au seul BIC;
- vérifier l'indépendance locale (résidus des patrons de réponse, associations bivariées);
- interpréter et nommer les classes à partir de leurs profils;
- comparer les classes estimées aux vraies classes, quand les données sont simulées.

## Fonctionnalités

| Onglet | Contenu |
| --- | --- |
| Données | Simulation (N, items, catégories, classes, covariables, données manquantes), exemples, ou import d'un fichier; données brutes et classes réelles. |
| Analyse | Ajustement de 1 à k classes, sélection du modèle, comparaison de solutions, tests LMR et BLRT, évolution des classes d'une solution à l'autre. |
| Visualisation | Profils des classes (statiques ou interactifs), probabilités conditionnelles. |
| Prédictions | Probabilités d'appartenance et classe prédite de chaque observation; covariables. |
| Indépendance locale | Résidus des patrons de réponse, associations bivariées. |
| Interprétation | Résumé du modèle, description des classes, lecture guidée des résultats. |
| Export | Données et résultats (CSV, Excel, SPSS, Stata). |

## Exécuter l'application localement

```r
install.packages(c("shiny", "bslib", "DT", "dplyr", "tidyr", "ggplot2", "plotly", "haven",
                   "writexl", "markdown", "rmarkdown", "poLCAExtra", "tseLCA"))
shiny::runApp("LatentClass")
```

## Licence

Code de l’application : AGPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
