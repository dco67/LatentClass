# Captures à produire — Manuel LatentClass

Les 8 images conceptuelles sont réglées : elles sont maintenant du code Graphviz ou R intégré directement dans les chapitres 1, 2, 3, 4 et 5 (rendu automatique par Quarto, aucun fichier à gérer). Il ne reste que les **19 captures d'écran de l'application**, listées ci-dessous dans l'ordre des chapitres.

Chaque capture va dans `images/` sous le nom indiqué, puis s'insère dans le `.qmd` à l'endroit du commentaire `<!-- SUGGESTION CAPTURE D'ÉCRAN -->` correspondant, avec une syntaxe du type :

```
![Légende de la figure.](images/chapNN-description.png){#fig-identifiant fig-align="center" width="95%"}
```

---

## Chapitre 2

### `chap2-profils-classes.png`
- **Section :** « Dans LatentClass » (à propos des graphiques de profils)
- **Cadrage :** onglet **Interprétation > Profils des classes**. Graphique réel de probabilités conditionnelles par classe.

## Chapitre 3

### `chap3-onglet-donnees.png`
- **Section :** « La simulation dans LatentClass »
- **Cadrage :** onglet **Données**, trois choix de source + panneau de paramètres de simulation déployé.

### `chap3-donnees-brutes.png`
- **Section :** « Une ligne par observation, un indicateur par variable »
- **Cadrage :** onglet **Données > Aperçu des données > Données brutes**. Extrait du tableau.

### `chap3-infos-simulation.png`
- **Section :** « Pourquoi simuler des données? »
- **Cadrage :** onglet **Données > Aperçu des données > Infos de simulation**. Proportions et probabilités génératrices.

## Chapitre 4

### `chap4-parametres-analyse.png`
- **Section :** « Lire les paramètres d'estimation dans LatentClass »
- **Cadrage :** onglet **Analyse**, panneau « Paramètres d'analyse » (max classes / départs / itérations).

### `chap4-statistiques-techniques.png`
- **Section :** même section, juste après
- **Cadrage :** onglet **Analyse > Détails des modèles > Statistiques techniques**. LogLik, AIC, BIC, G², X², entropie relative, convergence, ddl.

## Chapitre 6

### `chap6-graphique-profils.png`
- **Section :** « Comment lire un graphique de profils »
- **Cadrage :** onglet **Interprétation > Profils des classes**.

### `chap6-selecteur-modele-interprete.png`
- **Section :** « Dans LatentClass : passer des tableaux aux profils »
- **Cadrage :** haut de l'onglet **Interprétation** — sélecteur « Modèle interprété (nombre de classes) » + bouton « Réinitialiser au choix du BIC ».

## Chapitre 7

### `chap7-onglet-predictions.png`
- **Section :** « Un exemple simple »
- **Cadrage :** onglet **Analyse > Prédictions**. Tableau des probabilités postérieures + classe modale.

### `chap7-resume-predictions.png`
- **Section :** « Moyenne et médiane de la probabilité maximale »
- **Cadrage :** onglet **Prédictions**, résumé (moyenne, médiane, % sous 0,70).

## Chapitre 8

### `chap8-residus-patterns.png`
- **Section :** « Les résidus de profils »
- **Cadrage :** onglet **Indépendance locale > Résidus des patterns**.

### `chap8-associations-bivariees.png`
- **Section :** « Les associations résiduelles bivariées »
- **Cadrage :** onglet **Indépendance locale > Associations bivariées**.

## Chapitre 9

### `chap9-onglet-covariables.png`
- **Section :** « Ce que fait LatentClass »
- **Cadrage :** onglet **Analyse > Covariables**. Coefficients (contraste / coefficient / erreur-type / p).

## Chapitre 10

### `chap10-classes-reelles.png`
- **Section :** « Une expérience où la vérité est connue »
- **Cadrage :** onglet **Données > Aperçu des données > Classes réelles**.

### ~~`chap10-comparaison-generatrice-estimee.png`~~ ✅ fait (réutilisation de `chap7-resume-predictions.png`)
Cette capture illustre en fait le cas *mismatch* (2 classes estimées vs 3 génératrices) — utilisée à la section « Et si le modèle sélectionne le mauvais nombre de classes? ».

### `chap10-alignement-etiquettes.png` — NOUVELLE, à faire
- **Section :** « Dans LatentClass : la permutation est prise en compte »
- **Cadrage :** même type de comparaison classe génératrice / classe estimée, mais cette fois pour une simulation où **le nombre de classes estimé correspond au nombre de classes génératrices** (3 contre 3) — donc après une nouvelle simulation où le BIC retient bien 3 classes. Montre l'alignement des étiquettes en action, pas seulement le cas où les décomptes diffèrent.

## Chapitre 11

### `chap11-donnees-parametres.png`
- **Section :** « Préparer l'expérience dans LatentClass »
- **Cadrage :** onglet **Données** rempli avec les valeurs de l'exemple (500, 4, Uniforme, 2, 3, 1, 0 %), juste avant « Simuler les données ».

### `chap11-tableau-ajustement.png`
- **Section :** « Un tableau illustratif »
- **Cadrage :** onglet **Analyse > Ajustement du modèle**. Tableau de comparaison des solutions pour cette même simulation.

### `chap11-onglet-interpretation.png`
- **Section :** « Passer à l'interprétation des classes »
- **Cadrage :** onglet **Interprétation**, proportions de classes de cette même simulation.
- **Note :** pour la suite du chapitre, les captures de Prédictions / Indépendance locale / Covariables (ch. 7-9) sont réutilisables si vous poursuivez avec la même simulation en continu.

---

## Résumé

Restant : ch.3 (0), ch.4 (0), ch.6 (0), ch.7 (0 — les deux sont faites), ch.8 (2), ch.9 (1), ch.10 (2, dont 1 nouvelle), ch.11 (3).

Les chapitres 1 et 5 n'ont plus besoin d'aucun fichier image — tout y est en code intégré.
