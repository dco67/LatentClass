
---
title: "Analyse de classes latentes (LCA) : Fondements, équations et workflow"
output: html_document
---

# Introduction

L’analyse de classes latentes (Latent Class Analysis – LCA) est une méthode statistique utilisée pour identifier des **sous-groupes homogènes latents** au sein d’une population, à partir de réponses à des variables **catégorielles observées**. Ces classes sont dites **latentes** car elles ne sont pas directement mesurées, mais **inférées** à partir des modèles probabilistes.

---

# 1. Modèle de base et équations

Soit \( Y_1, Y_2, \dots, Y_J \) des variables catégorielles observées, et \( C \) une variable latente représentant l’appartenance à une classe parmi \( K \) classes.

## 1.1. Probabilité marginale d’un profil de réponse

\[
P(Y_1 = y_1, \dots, Y_J = y_J) = \sum_{k=1}^K P(C = k) \prod_{j=1}^J P(Y_j = y_j \mid C = k)
\]

- \( P(C = k) \) est la **proportion** d’individus dans la classe \( k \)
- \( P(Y_j = y_j \mid C = k) \) est la **probabilité conditionnelle** d’observer la réponse \( y_j \), donnée l’appartenance à la classe \( k \)

## 1.2. Indépendance conditionnelle

La LCA repose sur l’hypothèse que les variables observées \( Y_j \) sont **indépendantes conditionnellement** à l’appartenance à une classe :

\[
P(Y_1, \dots, Y_J \mid C = k) = \prod_{j=1}^J P(Y_j \mid C = k)
\]

---

# 2. Hypothèses fondamentales

- Les variables observées sont **catégorielles**
- Le nombre de classes \( K \) est **fini** et fixé à l’avance (ou choisi par ajustement)
- Chaque individu appartient à **une seule classe** (modèle exclusif)
- Les variables sont **indépendantes conditionnellement** à la classe

---

# 3. Étapes (Workflow) d’une LCA

1. **Préparation des données**
   - Toutes les variables doivent être catégorielles (ou transformées)
   - Données complètes ou gestion des données manquantes

2. **Spécification du modèle**
   - Choix du nombre de classes \( K \)
   - Spécification des covariables (si applicable)

3. **Estimation des paramètres**
   - Probabilités d’appartenance \( P(C=k) \)
   - Probabilités conditionnelles \( P(Y_j=y_j \mid C=k) \)
   - Maximisation de la vraisemblance via EM

4. **Évaluation du modèle**
   - AIC, BIC, Entropie
   - Comparaison de modèles avec différents \( K \)

5. **Interprétation des classes**
   - Profils caractéristiques des classes
   - Proportions, comportements typiques

6. **Assignation des individus**
   - Classement par probabilité maximale
   - Incertitude de classification

---

# 4. Critères d’ajustement

- **AIC** – Akaike Information Criterion
- **BIC** – Bayesian Information Criterion
- **Entropy** – Mesure la clarté des classifications (proche de 1 = meilleure séparation)

---

# 5. Implémentation avec R

## 5.1. Packages R utiles

- `poLCA` – LCA polytomique (le plus courant)
- `poLCAExtra` – Ajouts utiles au package précédent
- `tidyLPA` – Version tidy pour LPA
- `BayesLCA` – Version bayésienne
- `flexmix` – LCA avec covariables
- `lcmm` – Données longitudinales à classes latentes

## 5.2. Exemple minimal avec `poLCA`

```r
library(poLCA)
data(election)
f <- cbind(MORALG, CAND1G, CAND2G, CAND3G) ~ 1
result <- poLCA(f, data = election, nclass = 3)
```

---

# 6. Interprétation des résultats

L’interprétation des résultats d’une analyse de classes latentes repose sur plusieurs composantes issues du modèle ajusté. Voici les éléments clés à examiner :

## 6.1. Probabilités d’appartenance aux classes

Ces probabilités reflètent la proportion estimée d’individus dans chaque classe latente. Par exemple, si une classe a une probabilité d’appartenance de 0.40, cela signifie qu’environ 40 % des individus sont estimés appartenir à cette classe.

Ces proportions peuvent être utilisées pour caractériser la distribution des profils latents dans la population cible.

## 6.2. Probabilités conditionnelles de réponse

Pour chaque variable observée, et pour chaque modalité de réponse, on obtient une probabilité conditionnelle donnée l’appartenance à une classe. Cela permet de caractériser chaque classe :

- Des probabilités élevées (ex. > 0.80) pour certaines modalités indiquent que cette modalité est très caractéristique de la classe.
- Des probabilités proches de 0.50 indiquent que la réponse est peu discriminante.

**Exemple :**

| Variable | Modalité | Classe 1 | Classe 2 | Classe 3 |
|----------|----------|----------|----------|----------|
| Q1       | Oui      | 0.90     | 0.50     | 0.10     |
| Q1       | Non      | 0.10     | 0.50     | 0.90     |

Dans cet exemple, la classe 1 est fortement associée à une réponse « Oui » à Q1, tandis que la classe 3 est associée à « Non ».

## 6.3. Attribution des individus

Chaque individu peut être classé dans la classe avec la plus forte probabilité a posteriori d’appartenance, ce qui permet d'étudier :

- La composition des classes selon des variables externes (âge, sexe, etc.)
- La stabilité des classifications via des analyses de sensibilité ou de validation croisée

## 6.4. Entropie

L'entropie mesure la clarté de la classification. Elle varie entre 0 et 1 :

- **Entropie proche de 1** : la classification est claire, les individus sont fortement associés à une seule classe.
- **Entropie faible** : incertitude dans l’attribution des classes.

## 6.5. Visualisation des profils latents

Il est utile de représenter graphiquement les profils des classes à l’aide de barres ou lignes représentant les probabilités de réponse pour chaque modalité :

- Cela permet de comparer visuellement les classes
- Aide à donner des noms interprétatifs aux classes (ex. : « Conservateurs », « Progressistes », etc.)

## 6.6. Analyse complémentaire

On peut associer les classes latentes à des covariables en post-hoc (analyse descriptive ou modèles logistiques), ou les inclure dans le modèle (LCA avec covariables).


---

# 7. Ressources en ligne

## Sites web et outils en ligne

- [Méthodes Quantitatives avec R - Chap 22: Classer](https://mqr.teluq.ca/classer.html)  
  Regroupement de sujets par analyse de classes latentes et de profils latents avec R  
- [Latent Class Analysis in R (GeeksforGeeks)](https://www.geeksforgeeks.org/latent-class-analysis-in-r/)  
  Guide pratique avec exemples pour implémenter LCA avec R  
- [poLCA Tutorial (RPubs)](https://rpubs.com/eogawac/poLCA)  
  Tutoriel détaillé sur l’utilisation du package poLCA  
- [Latent Class Analysis in Mplus](https://stats.oarc.ucla.edu/mplus/dae/latent-class-analysis/)  
  Guide étape par étape pour réaliser une LCA avec Mplus  
- [Latent Structure Analysis (John Uebersax)](https://www.john-uebersax.com/stat/faq.htm)  
  FAQ détaillée sur l’analyse de classes latentes

---

# 8. Références supplémentaires

## Livres

- **Collins, L. M., & Lanza, S. T. (2010).** *Latent class and latent transition analysis*. Wiley.  
- **Hagenaars, J. A., & McCutcheon, A. L. (Eds.). (2002).** *Applied latent class analysis*. Cambridge University Press.  
- **Langeheine, R. & Rost, J. (1988).** *Latent Trait and Latent Class Models*. Springer.  
- **Lazarsfeld, P. F., & Henry, N. W. (1968).** *Latent structure analysis*. Houghton Mifflin.  
- **McCutcheon, A. L. (1987).** *Latent class analysis*. Sage Publications.  
- **Vermunt, J. K., & Magidson, J. (2004).** *Latent class analysis*. In *The Sage encyclopedia of social sciences research methods*.

## Articles scientifiques fondamentaux

- **Andruff, H. et al. (2009).** *Latent Class Growth Modelling: A Tutorial*, TQMP 5(1), 11–24.  
- **Bellemare-Lepage, A. et al. (2023).** *Exemplification méthodologique d’une analyse de classes latentes avec R*, TQMP 19(2), 217–229.  
- **Harvey, L. (2015).** *Analyses des classes et des transitions latentes*, TPMQ 11(2), 63–77.  
- **Linzer, D. A., & Lewis, J. B. (2011).** *poLCA: An R Package for Polytomous Variable Latent Class Analysis*, JSS 42(10), 1–29.  
- **Saporta, G. (2005).** *Les classes latentes*, in *Modèles statistiques pour données qualitatives*, Technip.  
- **Nylund, K. L., et al. (2007).** *Deciding on the number of classes...*, SEM 14(4), 535–569.
