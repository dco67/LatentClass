library(shiny)
library(bslib)
library(poLCAExtra)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DT)
library(writexl)
library(haven)
library(markdown)
library(rmarkdown)
library(plotly)
library(tseLCA)

# Palette de couleurs de l'application (source unique) --------------------
app_palette <- list(
  primary    = "#28a745", # vert - bandeau d'en-tête, icônes d'aide
  accent     = "#ffc107", # jaune - onglets secondaires actifs
  nav_bg     = "#f1f3f5", # fond de la navigation principale
  nav_border = "#d5d9dd" # bordure de la navigation principale
)

ui <- page(
  title = "Analyse de Classes Latentes",
  theme = bs_theme(bootswatch = "flatly"),
  tags$head(
    tags$style(HTML(sprintf("
    /* Navigation principale */
#main_tabs > .nav {
  background-color: %s;
  border: 1px solid %s;
  border-radius: 0.5rem;
  padding: 0.4rem 0.6rem;
  margin-bottom: 1rem;
}

/* Navigation principale */
.navbar .nav-link {
  font-size: 1.30rem !important;
  font-weight: 600 !important;
  padding: 0.75rem 1.15rem !important;
}

.navbar .nav-link.active {
  font-weight: 700 !important;
}

/* Navigation secondaire */
.nav-pills .nav-link.active,
.nav-pills .show > .nav-link {
  color: %s !important;
  font-weight: bold;
}

    /* Style pour les bulles d'aide */
    .help-tooltip {
      margin-left: 10px;
      color: %s;
      cursor: pointer;
      width: auto !important;    /* Empêcher le bouton de prendre toute la largeur */
      display: inline-block !important;   /* Forcer l'affichage en ligne */
      padding: 0.25rem 0.5rem !important; /* Ajuster le padding pour un meilleur aspect */
    }

    /* Tous les verbatimTextOutput : retour à la ligne, jamais de défilement horizontal */
      pre.shiny-text-output {
      white-space: pre-wrap !important;
      overflow-wrap: break-word !important;
      word-break: normal !important;
      overflow-x: hidden !important;
      max-width: 100%% !important;
    }

    /* Style pour le titre des sections */
    .section-title {
      display: flex;
      align-items: center;
      margin-bottom: 15px;
    }

    .section-title h4 {
      margin-bottom: 0;
      margin-right: 10px;
    }

    /* Style pour les popovers */
    .popover {
      max-width: 400px;
    }
  ", app_palette$nav_bg, app_palette$nav_border, app_palette$accent, app_palette$primary))),
    tags$script(HTML("
    document.addEventListener('DOMContentLoaded', function() {
      // Initialiser tous les popovers dans l'application
      var popoverTriggerList = [].slice.call(document.querySelectorAll('[data-bs-toggle=\"popover\"]'));
      var popoverList = popoverTriggerList.map(function(popoverTriggerEl) {
        return new bootstrap.Popover(popoverTriggerEl, {
          html: true,
          container: 'body'
        });
      });
    });
  "))
  ),
  tags$div(
    class = "container-fluid",
    style = "margin-bottom: 20px;",
    tags$div(
      class = "row",
      style = sprintf("background-color: %s; padding: 15px 0; margin-bottom: 10px;", app_palette$primary),
      tags$div(
        class = "col-12 text-center",
        tags$h1("Analyse de Classes Latentes", style = "color: white; font-weight: bold;")
      )
    ),
    tags$div(
      class = "row",
      tags$div(
        class = "col-12",
        navset_bar(
          id = "main_tabs",
          nav_panel(
            title = "Introduction",
            includeMarkdown("www/introduction_app_latente.Rmd")
          ),
          nav_panel(
            title = "Données",
            layout_sidebar(
              sidebar = sidebar(
                width = 350,
                card(
                  card_header("Paramètres"),
                  card_body(
                    radioButtons("data_source", "Source des données:",
                      choices = c(
                        "Simuler des données" = "simulate",
                        "Utiliser un exemple" = "example",
                        "Charger mes données" = "upload"
                      ),
                      selected = "simulate"
                    ),
                    uiOutput("data_source_options")
                  )
                )
              ),
              navset_card_tab(
                title = "Aperçu des données",
                id = "data_tabs",
                nav_panel(
                  title = "Données brutes",
                  card_body(
                    DTOutput("data_preview")
                  ),
                  card_body(
                    uiOutput("download_ui")
                  )
                ),
                nav_panel(
                  title = "Infos de simulation",
                  card_body(
                    div(
                      class = "section-title",
                      h5("Guide"),
                      actionButton(
                        "help_simulation_info",
                        "",
                        icon = icon("question-circle"),
                        class = "btn-sm btn-outline-success help-tooltip",
                        `data-bs-toggle` = "popover",
                        `data-bs-placement` = "right",
                        `data-bs-trigger` = "focus",
                        `data-bs-html` = "true",
                        `data-bs-title` = "Guide — Informations de simulation",
                        `data-bs-content` = paste0(
                          "<b>Que trouve-t-on ici?</b><br>",
                          "Cette section présente les paramètres de la population qui ",
                          "ont servi à générer les données simulées : proportions des ",
                          "classes, probabilités conditionnelles de réponse, nombre de ",
                          "catégories par indicateur et proportion de données manquantes.",
                          "<br><br>",
                          "<b>À quoi servent ces informations?</b><br>",
                          "Puisque la structure ayant généré les données simulées est ",
                          "connue, ces paramètres constituent une référence à laquelle ",
                          "vous pouvez comparer les résultats estimés par l'analyse de ",
                          "classes latentes.<br><br>",
                          "<b>Que peut-on examiner?</b><br>",
                          "Vous pouvez notamment vérifier dans quelle mesure l'analyse ",
                          "retrouve les proportions des classes et les profils de ",
                          "réponse définis lors de la simulation.<br><br>",
                          "<b>Attention</b><br>",
                          "Cette information est disponible parce que les données sont ",
                          "simulées. Avec des données réelles, les paramètres de la ",
                          "population sont inconnus et doivent être estimés."
                        )
                      )
                    ),
                    h4("Paramètres des classes latentes"),
                    verbatimTextOutput("sim_class_props"),
                    h4("Probabilités conditionnelles utilisées pour la simulation"),
                    verbatimTextOutput("sim_cond_probs"),
                    h4("Nombre de catégories par item"),
                    verbatimTextOutput("sim_nresp"),
                    h4("Données manquantes (%)"),
                    verbatimTextOutput("sim_missing")
                  )
                ),
                nav_panel(
                  title = "Classes réelles",
                  card_body(
                    div(
                      class = "section-title",
                      h5("Guide"),
                      actionButton(
                        "help_true_classes",
                        "",
                        icon = icon("question-circle"),
                        class = "btn-sm btn-outline-success help-tooltip",
                        `data-bs-toggle` = "popover",
                        `data-bs-placement` = "right",
                        `data-bs-trigger` = "focus",
                        `data-bs-html` = "true",
                        `data-bs-title` = "Guide — Classes réelles",
                        `data-bs-content` = paste0(
                          "<b>Que représentent ces classes?</b><br>",
                          "Lors de la simulation, chaque observation est générée à partir ",
                          "d'une classe latente déterminée. Comme nous avons créé les données, ",
                          "cette classe d'origine est connue.<br><br>",
                          "<b>À quoi servent-elles?</b><br>",
                          "Elles fournissent une référence permettant d'évaluer dans quelle ",
                          "mesure l'analyse retrouve la structure utilisée pour générer ",
                          "les données.<br><br>",
                          "<b>Que montre le graphique?</b><br>",
                          "Il présente le nombre d'observations effectivement générées dans ",
                          "chacune des classes. Ces effectifs peuvent différer légèrement des ",
                          "proportions théoriques définies pour la population en raison de ",
                          "la variabilité d'échantillonnage.<br><br>",
                          "<b>Attention</b><br>",
                          "Avec des données réelles, les classes latentes ne sont pas ",
                          "directement observées. On ne dispose donc pas de classes réelles ",
                          "auxquelles comparer automatiquement les classes estimées."
                        )
                      )
                    ),
                    h4("Distribution des classes réelles"),
                    plotOutput("true_class_plot"),
                    verbatimTextOutput("true_class_summary")
                  )
                )
              )
            )
          ),
          nav_panel(
            title = "Analyse",
            layout_sidebar(
              sidebar = sidebar(
                width = 300,
                card(
                  card_header("Paramètres d'analyse"),
                  card_body(
                    h5("Variables pour l'analyse LCA:"),
                    selectInput("formula_vars", "Sélectionner les variables catégorielles:",
                      choices = NULL, multiple = TRUE
                    ),
                    h5("Covariables pour l'analyse:"),
                    selectInput("covariables", "Sélectionner les covariables:",
                      choices = NULL, multiple = TRUE
                    ),
                    numericInput("max_classes", "Nombre maximum de classes à tester:", 4, min = 2, max = 10),
                    numericInput("n_starts", "Nombre de départs aléatoires:", 20, min = 1, max = 100),
                    numericInput("max_iter", "Nombre maximum d'itérations:", 1000, min = 100, max = 10000),
                    actionButton("run_analysis", "Lancer l'analyse", class = "btn-primary")
                  )
                )
              ),
              card(
                card_header("Résultats de l'analyse"),
                card_body(
                  tabsetPanel(
                    tabPanel(
                      "Ajustement du modèle",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton("help_fit", "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide",
                          `data-bs-content` = paste0(
                            "Cette section présente les critères d'ajustement qui vous aident à choisir un nombre de classes approprié:<br>",
                            "<ul>",
                            "<li><strong>LogLik</strong> - Log-vraisemblance: plus elle est élevée, meilleur est l'ajustement (mais ne tient pas compte de la complexité)</li>",
                            "<li><strong>AIC</strong> - Critère d'information d'Akaike: pénalise la complexité du modèle, valeur plus faible = meilleur modèle</li>",
                            "<li><strong>BIC</strong> - Critère d'information bayésien: pénalise davantage la complexité que l'AIC, valeur plus faible = meilleur modèle</li>",
                            "</ul>",
                            "Le graphique reprend visuellement l'AIC et le BIC selon le nombre de ",
                            "classes; le cercle noir marque le minimum du BIC, généralement le ",
                            "meilleur point de départ pour choisir une solution.<br><br>",
                            "En général, le BIC est préféré pour la sélection du nombre de classes, ",
                            "car il produit des solutions plus parcimonieuses. Mais ces indices ",
                            "numériques ne racontent qu'une partie de l'histoire — voir la carte ",
                            "ci-dessous."
                          )
                        )
                      ),
                      tagList(
                        layout_column_wrap(
                          width = 1 / 2,
                          card(
                            card_header("Résultats"),
                            card_body(
                              div(
                                tags$style(
                                  HTML(
                                    "#fit_summary {
         white-space: pre-wrap;
         overflow-wrap: break-word;
         word-break: normal;
         overflow-x: hidden;
       }"
                                  )
                                ),
                                verbatimTextOutput("fit_summary")
                              )
                            )
                          ),
                          card(
                            card_header("Indices d'ajustement selon le nombre de classes"),
                            card_body(
                              plotOutput("fit_indices_plot", height = "320px")
                            )
                          )
                        ),
                        uiOutput("fit_interpretation"),
                        card(
                          class = "mt-3",
                          card_header("Le BIC ne raconte qu'une partie de l'histoire"),
                          card_body(
                            p(
                              "Avant d'arrêter votre choix, consultez aussi les autres indices ",
                              "disponibles ailleurs dans l'application :"
                            ),
                            tags$ul(
                              tags$li(
                                strong("Entropie et statistiques techniques"), " — onglet ",
                                em("Détails des modèles > Statistiques techniques"),
                                " : une classification nette a une entropie proche de 1."
                              ),
                              tags$li(
                                strong("Tests LMR et BLRT"), " — onglet ",
                                em("Sélection du modèle > Tests statistiques"),
                                " : comparent formellement deux solutions adjacentes."
                              ),
                              tags$li(
                                strong("Diagramme d'évolution des classes"), " — onglet ",
                                em("Sélection du modèle > Tests statistiques > Évolution des classes"),
                                " : montre si l'ajout d'une classe scinde proprement un groupe ou ",
                                "redistribue les observations."
                              )
                            ),
                            p(
                              class = "text-muted",
                              "Une solution convaincante s'appuie généralement sur plusieurs de ces ",
                              "indices à la fois, pas sur le BIC seul."
                            )
                          )
                        )
                      )
                    ),
                    tabPanel(
                      "Sélection du modèle",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton(
                          "help_model_selection",
                          "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide — Sélection du modèle",
                          `data-bs-content` = paste0(
                            "<b>Comment choisir le nombre de classes?</b><br>",
                            "Cette section complète les critères d'information présentés dans ",
                            "l'ajustement du modèle. Trois outils permettent d'examiner plus ",
                            "précisément les solutions concurrentes :<br><br>",
                            "<b>Comparaison des solutions</b><br>",
                            "Compare successivement des solutions comportant différents nombres ",
                            "de classes afin d'évaluer l'amélioration de l'ajustement.<br><br>",
                            "<b>Test LMR</b><br>",
                            "Le test ajusté de Lo-Mendell-Rubin compare deux solutions adjacentes, ",
                            "à k classes et à k - 1 classes.<br><br>",
                            "<b>Test BLRT</b><br>",
                            "Le test du rapport de vraisemblance bootstrap compare également des ",
                            "solutions adjacentes à l'aide de réplications bootstrap. Son calcul ",
                            "peut être sensiblement plus long.<br><br>",
                            "<b>À retenir</b><br>",
                            "Aucun de ces résultats ne détermine à lui seul le nombre de classes. ",
                            "Dans l'application, le BIC constitue le critère principal de sélection ",
                            "automatique parmi les solutions admissibles. Le choix final doit aussi ",
                            "tenir compte de la qualité de classification et de l'interprétabilité ",
                            "des classes."
                          )
                        )
                      ),
                      div(
                        class = "alert alert-secondary",
                        icon("circle-info"),
                        " Ces résultats vous aident à choisir le nombre de classes. ",
                        "Le modèle interprété se sélectionne directement dans l'onglet ",
                        strong("Interprétation"), "."
                      ),
                      navset_card_tab(
                        title = "Tests statistiques",
                        nav_panel(
                          "Comparaison des solutions",
                          div(
                            class = "guide-section",
                            tags$button(
                              type = "button",
                              class = "btn btn-sm btn-outline-secondary help-tooltip",
                              `data-bs-toggle` = "popover",
                              `data-bs-trigger` = "focus",
                              `data-bs-placement` = "right",
                              `data-bs-html` = "true",
                              title = "Guide — Comparaison des solutions",
                              `data-bs-content` = paste0(
                                "<b>À quoi sert cette comparaison?</b><br>",
                                "Elle examine successivement les solutions comportant des ",
                                "nombres de classes différents afin d'évaluer si l'ajout ",
                                "d'une classe améliore suffisamment l'ajustement.<br><br>",
                                "<b>Comment lire le résultat?</b><br>",
                                "Une petite p-value indique que l'ajout d'une classe est ",
                                "appuyé par cette comparaison. Une p-value non significative ",
                                "suggère que la solution plus complexe n'apporte pas une ",
                                "amélioration suffisamment nette selon ce test.<br><br>",
                                "<b>Attention</b><br>",
                                "Cette comparaison ne doit pas déterminer à elle seule le ",
                                "nombre de classes. Examinez également le BIC, les autres ",
                                "critères disponibles et l'interprétabilité des classes."
                              ),
                              icon("question-circle"),
                              " Guide"
                            )
                          ),
                          br(),
                          accordion(
                            open = FALSE,
                            accordion_panel(
                              "Comment interpréter ce test?",
                              layout_column_wrap(
                                width = 1 / 2,
                                card(
                                  card_header("Comment choisir le nombre de classes?"),
                                  card_body(
                                    p(
                                      "Ne retenez pas une solution à partir d'un seul indice. ",
                                      "Examinez d'abord le BIC et les autres critères d'information, ",
                                      "puis vérifiez si les tests de comparaison appuient l'ajout ",
                                      "d'une classe."
                                    ),
                                    p(
                                      "La solution retenue doit aussi produire des classes suffisamment ",
                                      "distinctes, de taille raisonnable et interprétables à partir de ",
                                      "leurs profils de réponse."
                                    ),
                                    p(
                                      strong("À retenir : "),
                                      "le plus petit BIC constitue le critère principal utilisé par ",
                                      "l'application, mais le choix final doit rester cohérent avec ",
                                      "l'ensemble des résultats."
                                    )
                                  )
                                ),
                                card(
                                  card_header("Lecture du tableau"),
                                  card_body(
                                    uiOutput("anova_interpretation")
                                  )
                                )
                              )
                            )
                          ),
                          card(
                            card_header("Comparaison des solutions"),
                            card_body(
                              verbatimTextOutput("anova_results")
                            )
                          )
                        ),
                        nav_panel(
                          title = "Test LMR",
                          div(
                            class = "section-title",
                            h5("Guide"),
                            actionButton(
                              "help_lrt",
                              "",
                              icon = icon("question-circle"),
                              class = "btn-sm btn-outline-success help-tooltip",
                              `data-bs-toggle` = "popover",
                              `data-bs-placement` = "right",
                              `data-bs-trigger` = "focus",
                              `data-bs-html` = "true",
                              `data-bs-title` = "Guide",
                              `data-bs-content` = paste0(
                                "<b>À quoi sert le test LMR?</b><br>",
                                "Le test ajusté de Lo-Mendell-Rubin compare deux solutions ",
                                "adjacentes : une solution à k classes et une solution à ",
                                "k - 1 classes.<br><br>",
                                "<b>Comment lire le résultat?</b><br>",
                                "Une petite p-value indique que la solution à k classes ",
                                "améliore significativement l'ajustement par rapport à la ",
                                "solution à k - 1 classes. Une p-value non significative ",
                                "ne fournit pas suffisamment d'éléments pour privilégier ",
                                "la solution plus complexe.<br><br>",
                                "<b>Attention</b><br>",
                                "Le test LMR ne doit pas déterminer à lui seul le nombre de ",
                                "classes. Examinez également les critères d'information, ",
                                "la qualité de classification et l'interprétabilité des classes."
                              )
                            )
                          ),
                          layout_column_wrap(
                            width = 1 / 2,
                            card(
                              card_header("Contrôles du test LMR"),
                              card_body(
                                p("Sélectionnez deux solutions adjacentes à comparer :"),
                                layout_column_wrap(
                                  width = 1 / 2,
                                  selectInput(
                                    "lrt_model1",
                                    "Solution complexe :",
                                    choices = NULL,
                                    width = "100%"
                                  ),
                                  selectInput(
                                    "lrt_model2",
                                    "Solution simple :",
                                    choices = NULL,
                                    width = "100%"
                                  )
                                ),
                                actionButton(
                                  "run_lrt",
                                  "Exécuter",
                                  class = "btn-primary",
                                  width = "50%"
                                )
                              )
                            ),
                            card(
                              card_header("Résultats du test LMR"),
                              card_body(
                                verbatimTextOutput("lrt_results"),
                                uiOutput("lrt_interpretation")
                              )
                            )
                          )
                        ),
                        nav_panel(
                          title = "Test BLRT",
                          div(
                            class = "section-title",
                            h5("Guide"),
                            actionButton(
                              "help_blrt",
                              "",
                              icon = icon("question-circle"),
                              class = "btn-sm btn-outline-success help-tooltip",
                              `data-bs-toggle` = "popover",
                              `data-bs-placement` = "right",
                              `data-bs-trigger` = "focus",
                              `data-bs-html` = "true",
                              `data-bs-title` = "Guide",
                              `data-bs-content` = paste0(
                                "<b>À quoi sert le BLRT?</b><br>",
                                "Le test du rapport de vraisemblance bootstrap (BLRT) compare ",
                                "successivement des solutions comportant des nombres de classes ",
                                "adjacents.<br><br>",
                                "<b>Comment lire le résultat?</b><br>",
                                "Une petite p-value appuie la solution comportant une classe ",
                                "supplémentaire. Une p-value non significative ne fournit pas ",
                                "suffisamment d'éléments pour privilégier cette solution plus ",
                                "complexe.<br><br>",
                                "<b>Attention</b><br>",
                                "Le BLRT repose sur des réplications bootstrap et peut donc être ",
                                "beaucoup plus long à calculer que les autres comparaisons. ",
                                "Il doit être considéré avec le BIC, la qualité de classification ",
                                "et l'interprétabilité des classes."
                              )
                            )
                          ),
                          layout_column_wrap(
                            width = 1 / 2,
                            card(
                              card_header("Contrôles du test BLRT"),
                              card_body(
                                p("Spécifiez la plage de solutions à comparer :"),
                                layout_column_wrap(
                                  width = 1 / 2,
                                  numericInput(
                                    "blrt_min_class",
                                    "Minimum de classes :",
                                    1,
                                    min = 1,
                                    max = 9,
                                    width = "100%"
                                  ),
                                  numericInput(
                                    "blrt_max_class",
                                    "Maximum de classes :",
                                    2,
                                    min = 2,
                                    max = 10,
                                    width = "100%"
                                  )
                                ),
                                numericInput(
                                  "n_bootstrap",
                                  "Réplications bootstrap :",
                                  100,
                                  min = 50,
                                  max = 1000,
                                  step = 10,
                                  width = "75%"
                                ),
                                p(
                                  strong("Temps de calcul : "),
                                  "davantage de réplications améliorent la précision de ",
                                  "l'estimation de la p-value, mais augmentent le temps de calcul."
                                ),
                                actionButton(
                                  "run_blrt",
                                  "Exécuter le BLRT",
                                  class = "btn-primary",
                                  width = "50%"
                                )
                              )
                            ),
                            card(
                              card_header("Résultats du test BLRT"),
                              card_body(
                                uiOutput("blrt_status"),
                                verbatimTextOutput("blrt_results"),
                                uiOutput("blrt_interpretation")
                              )
                            )
                          )
                        ),
                        nav_panel(
                          "Évolution des classes",
                          div(
                            class = "guide-section",
                            tags$button(
                              type = "button",
                              class = "btn btn-sm btn-outline-secondary help-tooltip",
                              `data-bs-toggle` = "popover",
                              `data-bs-trigger` = "focus",
                              `data-bs-placement` = "right",
                              `data-bs-html` = "true",
                              title = "Guide — Évolution des classes",
                              `data-bs-content` = paste0(
                                "<b>Que montre ce diagramme?</b><br>",
                                "Il retrace, pour chaque observation, comment son classement modal ",
                                "évolue lorsqu'on passe d'une solution à k classes à une solution ",
                                "à k + 1 classes.<br><br>",
                                "<b>Comment le lire?</b><br>",
                                "Chaque bande relie un groupe d'observations qui partagent le même ",
                                "trajet d'une solution à l'autre. Une classe qui se scinde proprement ",
                                "en deux bandes distinctes à l'étape suivante appuie l'ajout d'une ",
                                "classe : la structure existante se raffine plutôt que de se ",
                                "réorganiser. À l'inverse, un croisement important entre plusieurs ",
                                "classes d'une étape à l'autre suggère une solution moins stable, où ",
                                "l'ajout d'une classe redistribue les observations plutôt que de ",
                                "simplement subdiviser un groupe existant.<br><br>",
                                "<b>Pourquoi l'ordre des classes change-t-il d'une solution à l'autre?</b><br>",
                                "La numérotation des classes (C1, C2, ...) est arbitraire : chaque ",
                                "solution est ajustée séparément, sans lien garanti entre les numéros ",
                                "d'une solution à l'autre. L'application réordonne donc l'affichage à ",
                                "chaque étape pour maximiser la continuité visuelle avec la solution ",
                                "précédente, selon le même principe d'appariement optimal que la ",
                                "matrice de confusion des prédictions. Les bandes elles-mêmes — leur ",
                                "présence et leur épaisseur — reflètent toujours les effectifs réels; ",
                                "seul l'ordre d'affichage des classes est ajusté.<br><br>",
                                "<b>Attention</b><br>",
                                "Ce diagramme se fonde sur la classification modale, qui simplifie ",
                                "une appartenance probabiliste, et n'est pas un test statistique ",
                                "reconnu comme le BIC, le LMR ou le BLRT. C'est un outil exploratoire ",
                                "qui aide à voir concrètement ce que fait l'ajout d'une classe. Il ",
                                "complète les critères d'ajustement, mais ne les remplace pas."
                              ),
                              icon("question-circle"),
                              " Guide"
                            )
                          ),
                          br(),
                          card(
                            card_header("Transitions entre solutions successives"),
                            card_body(
                              plotlyOutput("class_transition_plot", height = "500px")
                            )
                          )
                        )
                      )
                    ),
                    tabPanel(
                      "Détails des modèles",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton(
                          "help_details",
                          "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide — Détails du modèle",
                          `data-bs-content` = paste0(
                            "<b>Que présente cette section?</b><br>",
                            "Elle permet d'examiner en détail une solution comportant un ",
                            "nombre donné de classes latentes.<br><br>",
                            "<b>Probabilités des classes</b><br>",
                            "Elles décrivent la proportion estimée de la population associée ",
                            "à chacune des classes latentes.<br><br>",
                            "<b>Probabilités conditionnelles</b><br>",
                            "Elles indiquent, pour chaque classe, la probabilité estimée de ",
                            "choisir chacune des catégories de réponse des indicateurs.<br><br>",
                            "<b>Classification</b><br>",
                            "Les observations peuvent être assignées à la classe ayant la plus ",
                            "forte probabilité postérieure, mais cette assignation demeure ",
                            "incertaine lorsque plusieurs classes présentent des probabilités ",
                            "postérieures semblables.<br><br>",
                            "<b>Statistiques techniques</b><br>",
                            "Elles fournissent des informations complémentaires sur ",
                            "l'ajustement et la convergence du modèle.<br><br>",
                            "<b>À retenir</b><br>",
                            "Une classe latente est une structure statistique estimée à partir ",
                            "des profils de réponse. Elle ne doit pas être interprétée ",
                            "automatiquement comme un groupe réel ou une catégorie naturelle."
                          )
                        )
                      ),
                      selectInput("model_detail_class", "Sélectionner un modèle:", choices = NULL),

                      # Nouvelle section avec des sous-onglets
                      navset_card_tab(
                        title = "Détails du modèle",
                        nav_panel(
                          title = "Informations générales",
                          card_body(
                            h4("Résumé du modèle"),
                            uiOutput("model_detail_output")
                          )
                        ),
                        nav_panel(
                          title = "Statistiques techniques",
                          card_body(
                            h4("Informations détaillées"),
                            div(
                              class = "guide-section",
                              tags$button(
                                type = "button",
                                icon("question-circle"),
                                class = "btn btn-sm btn-outline-success help-tooltip",
                                `data-bs-toggle` = "popover",
                                `data-bs-trigger` = "focus",
                                `data-bs-placement` = "right",
                                `data-bs-html` = "true",
                                title = "Guide — Statistiques techniques",
                                `data-bs-content` = paste0(
                                  "<b>À quoi servent ces statistiques?</b><br>",
                                  "Elles décrivent l'ajustement, la complexité et certains ",
                                  "aspects techniques de la solution sélectionnée.<br><br>",
                                  "<b>Log-vraisemblance, AIC et BIC</b><br>",
                                  "Ils servent surtout à comparer plusieurs solutions. ",
                                  "Pour l'AIC et le BIC, les valeurs plus faibles sont ",
                                  "préférées à complexité comparable.<br><br>",
                                  "<b>G² et X²</b><br>",
                                  "Ces statistiques mesurent l'écart entre les fréquences ",
                                  "observées et celles reproduites par le modèle. Leur ",
                                  "interprétation doit tenir compte des degrés de liberté ",
                                  "et de la structure des données.<br><br>",
                                  "<b>Entropie relative</b><br>",
                                  "Elle renseigne sur la séparation des classes. Une valeur ",
                                  "plus proche de 1 correspond généralement à une ",
                                  "classification plus nette.<br><br>",
                                  "<b>Convergence</b><br>",
                                  "Vérifiez que l'algorithme a convergé sans atteindre le ",
                                  "nombre maximal d'itérations.<br><br>",
                                  "<b>À retenir</b><br>",
                                  "Aucune de ces statistiques ne suffit isolément pour ",
                                  "valider une solution de classes latentes."
                                )
                              )
                            ),
                            br(),
                            verbatimTextOutput("model_technical_details")
                          )
                        ),
                        nav_panel(
                          title = "Visualisation",
                          card_body(
                            div(
                              class = "section-title",
                              h5("Guide"),
                              actionButton("help_visualization", "",
                                icon = icon("question-circle"),
                                class = "btn-sm btn-outline-success help-tooltip",
                                `data-bs-toggle` = "popover",
                                `data-bs-placement` = "right",
                                `data-bs-trigger` = "focus",
                                `data-bs-html` = "true",
                                `data-bs-title` = "Guide",
                                `data-bs-content` = paste0(
                                  "Cette section propose différentes visualisations du modèle de classes latentes:<br>",
                                  "<ul>",
                                  "<li><strong>Diagramme en barres</strong> - Affiche les probabilités de réponse pour chaque catégorie par classe</li>",
                                  "<li><strong>Profil interactif</strong> - Graphique interactif permettant de sélectionner les classes et items à afficher</li>",
                                  "</ul>",
                                  "Le mode interactif vous permet d'explorer plus en détail les différences entre les classes et d'exporter les résultats."
                                )
                              )
                            ),
                            h4("Visualisation du modèle"),
                            radioButtons("viz_type", "Type de visualisation:",
                              choices = c(
                                "Diagramme en barres" = "barplot",
                                "Profil interactif" = "interactive"
                              ),
                              selected = "barplot",
                              inline = TRUE
                            ),
                            conditionalPanel(
                              condition = "input.viz_type == 'interactive'",
                              card(
                                card_header("Options du profil interactif"),
                                card_body(
                                  p("Sélectionnez les classes et items à afficher :"),
                                  uiOutput("interactive_class_selector"),
                                  uiOutput("interactive_item_selector")
                                )
                              )
                            ),
                            conditionalPanel(
                              condition = "input.viz_type != 'interactive'",
                              plotOutput("model_detail_plot", height = "500px")
                            ),
                            conditionalPanel(
                              condition = "input.viz_type == 'interactive'",
                              plotlyOutput("interactive_profile_plot", height = "500px")
                            )
                          )
                        )
                      )
                    ),
                    tabPanel(
                      "Prédictions",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton(
                          "help_predictions",
                          "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide — Classification",
                          `data-bs-content` = paste0(
                            "<b>Que présente cette section?</b><br>",
                            "Pour chaque observation, le modèle estime une probabilité ",
                            "postérieure pour chacune des classes latentes.<br><br>",
                            "<b>Classe prédite</b><br>",
                            "La classification modale assigne l'observation à la classe ",
                            "ayant la probabilité postérieure la plus élevée.<br><br>",
                            "<b>Comment évaluer l'incertitude?</b><br>",
                            "Une probabilité maximale proche de 1 indique une affectation ",
                            "plus nette. Lorsque plusieurs classes ont des probabilités ",
                            "semblables, l'affectation est plus incertaine. L'application ",
                            "résume cette incertitude à l'aide des probabilités maximales ",
                            "moyenne et médiane et de la proportion d'observations sous 0,70.<br><br>",
                            "<b>Avec les données simulées</b><br>",
                            "Comme la classe ayant servi à générer chaque observation est ",
                            "connue, l'application peut comparer la classification estimée ",
                            "à cette structure réelle lorsque les nombres de classes ",
                            "correspondent.<br><br>",
                            "<b>Attention</b><br>",
                            "Avec des données réelles, les classes latentes ne sont pas ",
                            "observées. Une classe prédite demeure donc une affectation ",
                            "probabiliste produite par le modèle, et non une appartenance ",
                            "connue avec certitude."
                          )
                        )
                      ),
                      selectInput("predictions_model", "Sélectionner un modèle:", choices = NULL),
                      layout_column_wrap(
                        width = 1 / 2,
                        card(
                          card_header("Tableau des probabilités d'appartenance et classes prédites"),
                          card_body(
                            p("Ce tableau présente, pour chaque observation, les probabilités d'appartenance à chaque classe latente et la classe prédite (la plus probable)."),
                            DTOutput("predictions_table")
                          )
                        ),
                        card(
                          card_header("Statistiques des prédictions"),
                          card_body(
                            p("Résumé statistique des classes prédites et, si disponible, comparaison avec les vraies classes."),
                            verbatimTextOutput("prediction_stats")
                          )
                        )
                      )
                    ),
                    tabPanel(
                      "Covariables",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton(
                          "help_r3step",
                          "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide — Covariables",
                          `data-bs-content` = paste0(
                            "<b>À quoi servent les covariables?</b><br>",
                            "Elles permettent d'étudier si certaines caractéristiques sont ",
                            "associées à une probabilité différente d'appartenir aux classes ",
                            "latentes estimées.<br><br>",
                            "<b>Pourquoi une analyse en trois étapes?</b><br>",
                            "Les classes sont d'abord estimées à partir des indicateurs. ",
                            "Les covariables sont ensuite reliées aux classes sans servir ",
                            "directement à définir leur structure. La procédure tient compte ",
                            "de l'incertitude de classification.<br><br>",
                            "<b>Comment lire les coefficients?</b><br>",
                            "Chaque classe est comparée à une classe de référence. Un ",
                            "coefficient positif indique qu'une valeur plus élevée de la ",
                            "covariable est associée à une probabilité relative plus élevée ",
                            "d'appartenir à la classe considérée plutôt qu'à la classe de ",
                            "référence; un coefficient négatif indique l'inverse.<br><br>",
                            "<b>Erreurs standard et p-values</b><br>",
                            "L'erreur standard renseigne sur la précision de l'estimation. ",
                            "La p-value aide à évaluer l'évidence statistique d'une ",
                            "association avec la classe latente.<br><br>",
                            "<b>Attention</b><br>",
                            "Une association entre une covariable et l'appartenance aux ",
                            "classes ne démontre pas un effet causal."
                          )
                        )
                      ),
                      verbatimTextOutput("r3step_results")
                    ),
                    tabPanel(
                      "Indépendance locale",
                      div(
                        class = "section-title",
                        h5("Guide"),
                        actionButton(
                          "help_local_indep", "",
                          icon = icon("question-circle"),
                          class = "btn-sm btn-outline-success help-tooltip",
                          `data-bs-toggle` = "popover",
                          `data-bs-placement` = "right",
                          `data-bs-trigger` = "focus",
                          `data-bs-html` = "true",
                          `data-bs-title` = "Guide",
                          `data-bs-content` = paste0(
                            "Cette section permet d'examiner l'hypothèse d'indépendance locale du modèle:<br>",
                            "<ul>",
                            "<li><strong>Indépendance locale</strong> - Les indicateurs sont supposés indépendants une fois l'appartenance à la classe latente prise en compte.</li>",
                            "<li><strong>Résidus des patterns</strong> - Ils montrent les patterns de réponse que le modèle reproduit moins bien. Des résidus standardisés élevés en valeur absolue peuvent signaler un problème d'ajustement local.</li>",
                            "<li><strong>Associations bivariées</strong> - Elles comparent, pour chaque paire d'indicateurs, l'association observée à celle attendue sous le modèle.</li>",
                            "</ul>",
                            "Les deux diagnostics sont complémentaires. Une p-value faible pour une paire d'indicateurs suggère qu'une association résiduelle subsiste après la prise en compte des classes latentes."
                          )
                        )
                      ),
                      navset_card_tab(
                        nav_panel(
                          "Résidus des patterns",
                          p(
                            "Ces résidus comparent les fréquences observées et attendues des différents patterns de réponse."
                          ),
                          uiOutput("residual_patterns")
                        ),
                        nav_panel(
                          "Associations bivariées",
                          p(
                            "Ce diagnostic recherche les associations résiduelles entre les paires d'indicateurs après la prise en compte des classes latentes."
                          ),
                          uiOutput("local_independence_bivariate")
                        )
                      )
                    )
                  )
                )
              )
            )
          ),
          nav_panel(
            title = "Interprétation",
            card(
              class = "mb-3",
              card_body(
                layout_column_wrap(
                  width = 1 / 2,
                  selectizeInput(
                    "final_model_choice",
                    "Modèle interprété (nombre de classes) :",
                    choices = NULL,
                    options = list(dropdownParent = "body")
                  ),
                  div(
                    actionButton(
                      "reset_final_model",
                      "Réinitialiser au choix du BIC",
                      class = "btn-outline-secondary btn-sm",
                      style = "margin-top: 5px; margin-bottom: 10px;"
                    ),
                    uiOutput("final_model_notice")
                  )
                )
              )
            ),
            navset_card_tab(
              title = "Interprétation des résultats",
              nav_panel(
                title = "Résumé du modèle",
                card_body(
                  div(
                    class = "section-title",
                    h5("Guide"),
                    actionButton("help_model_summary", "",
                      icon = icon("question-circle"),
                      class = "btn-sm btn-outline-success help-tooltip",
                      `data-bs-toggle` = "popover",
                      `data-bs-placement` = "right",
                      `data-bs-trigger` = "focus",
                      `data-bs-html` = "true",
                      `data-bs-title` = "Guide",
                      `data-bs-content` = paste0(
                        "Cette section résume les caractéristiques principales du modèle retenu selon le BIC:<br>",
                        "<ul>",
                        "<li><strong>Nombre de classes</strong> - Le nombre de classes du modèle retenu</li>",
                        "<li><strong>Critères d'ajustement</strong> - Statistiques qui ont guidé la sélection du modèle</li>",
                        "<li><strong>Probabilités des classes</strong> - Tailles relatives estimées des classes latentes</li>",
                        "<li><strong>Tailles prédites</strong> - Nombre d'observations classifiées dans chaque classe</li>",
                        "</ul>",
                        "Dans cette application, le modèle présenté par défaut est celui qui possède le BIC le plus faible parmi les modèles admissibles."
                      )
                    )
                  ),
                  uiOutput("best_model_summary")
                )
              ),
              nav_panel(
                title = "Interprétation des classes",
                card_body(
                  div(
                    class = "section-title",
                    h5("Guide"),
                    actionButton(
                      "help_class_interpretation",
                      "",
                      icon = icon("question-circle"),
                      class = "btn-sm btn-outline-success help-tooltip",
                      `data-bs-toggle` = "popover",
                      `data-bs-placement` = "right",
                      `data-bs-trigger` = "focus",
                      `data-bs-html` = "true",
                      `data-bs-title` = "Guide — Interprétation des classes",
                      `data-bs-content` = paste0(
                        "<b>Que décrit une classe latente?</b><br>",
                        "Une classe correspond à un profil de réponses estimé par le modèle. ",
                        "Les observations peuvent être associées à ces profils avec des ",
                        "degrés de probabilité différents.<br><br>",
                        "<b>Comment caractériser une classe?</b><br>",
                        "Examinez les probabilités conditionnelles de réponse. ",
                        "L'application signale les catégories dont la probabilité dépasse ",
                        "0,50 dans une classe et indique si cette probabilité est modérée ",
                        "ou forte.<br><br>",
                        "<b>Comment distinguer les classes?</b><br>",
                        "Ne vous contentez pas de regarder une classe isolément. ",
                        "Comparez les probabilités entre les classes afin de repérer les ",
                        "items et les catégories qui les différencient le plus.<br><br>",
                        "<b>Comment nommer une classe?</b><br>",
                        "Un nom éventuel doit résumer son profil de réponse sans aller ",
                        "au-delà de ce que montrent les indicateurs observés.<br><br>",
                        "<b>Attention</b><br>",
                        "Les classes sont des structures latentes estimées. Leur présence ",
                        "dans le modèle ne démontre pas automatiquement l'existence de ",
                        "groupes naturels ou substantivement distincts dans la population."
                      )
                    )
                  ),
                  h4("Description des classes latentes"),
                  htmlOutput("class_interpretation")
                )
              ),
              nav_panel(
                title = "Profils des classes",
                card_body(
                  div(
                    class = "section-title",
                    h5("Guide"),
                    actionButton(
                      "help_profiles",
                      "",
                      icon = icon("question-circle"),
                      class = "btn-sm btn-outline-success help-tooltip",
                      `data-bs-toggle` = "popover",
                      `data-bs-placement` = "right",
                      `data-bs-trigger` = "focus",
                      `data-bs-html` = "true",
                      `data-bs-title` = "Guide — Profils des classes",
                      `data-bs-content` = paste0(
                        "<b>Que montre le graphique?</b><br>",
                        "Chaque panneau représente une classe latente estimée. ",
                        "Pour chaque indicateur, le graphique montre les probabilités ",
                        "conditionnelles des différentes catégories de réponse.<br><br>",
                        "<b>Comment lire l'axe vertical?</b><br>",
                        "Une valeur proche de 1 indique que, dans cette classe, la ",
                        "catégorie correspondante est très probable pour cet indicateur. ",
                        "Une valeur proche de 0 indique qu'elle est peu probable.<br><br>",
                        "<b>Que représentent les lignes?</b><br>",
                        "Chaque ligne correspond à une catégorie de réponse. ",
                        "Comparez leur position d'un indicateur à l'autre et surtout ",
                        "entre les panneaux correspondant aux différentes classes.<br><br>",
                        "<b>Que rechercher?</b><br>",
                        "Les indicateurs pour lesquels les profils diffèrent fortement ",
                        "entre les classes sont particulièrement utiles pour comprendre ",
                        "ce qui distingue les classes estimées.<br><br>",
                        "<b>Attention</b><br>",
                        "Le graphique décrit les probabilités estimées par le modèle; ",
                        "il ne représente ni des scores moyens ni des réponses ",
                        "directement observées."
                      )
                    )
                  ),
                  h4("Graphique des profils des classes"),
                  plotOutput("profile_plot", height = "500px")
                )
              ),
              nav_panel(
                title = "Probabilités conditionnelles",
                card_body(
                  div(
                    class = "section-title",
                    h5("Guide"),
                    actionButton(
                      "help_cond_probs",
                      "",
                      icon = icon("question-circle"),
                      class = "btn-sm btn-outline-success help-tooltip",
                      `data-bs-toggle` = "popover",
                      `data-bs-placement` = "right",
                      `data-bs-trigger` = "focus",
                      `data-bs-html` = "true",
                      `data-bs-title` = "Guide — Probabilités conditionnelles",
                      `data-bs-content` = paste0(
                        "<b>Que contient le tableau?</b><br>",
                        "Chaque ligne correspond à une combinaison indicateur-catégorie. ",
                        "Les colonnes présentent les probabilités conditionnelles estimées ",
                        "pour chacune des classes latentes.<br><br>",
                        "<b>Comment lire une valeur?</b><br>",
                        "Une probabilité élevée signifie que cette catégorie de réponse ",
                        "est particulièrement probable pour l'indicateur considéré, ",
                        "conditionnellement à la classe correspondante.<br><br>",
                        "<b>Que rechercher?</b><br>",
                        "Comparez une même catégorie entre les classes. Les écarts ",
                        "importants permettent de repérer les indicateurs et les réponses ",
                        "qui contribuent le plus à distinguer leurs profils.<br><br>",
                        "<b>Probabilités proches de 0 ou de 1</b><br>",
                        "Elles correspondent à des réponses particulièrement peu ou très ",
                        "probables dans une classe et peuvent donc aider à la caractériser.<br><br>",
                        "<b>Attention</b><br>",
                        "Ces probabilités décrivent la structure estimée par le modèle. ",
                        "L'interprétation substantielle et la dénomination des classes ",
                        "doivent également tenir compte du sens des indicateurs et du ",
                        "contexte de l'étude."
                      )
                    )
                  ),
                  h4("Tableaux des probabilités conditionnelles"),
                  DTOutput("cond_probs_table")
                )
              )
            )
          ),
          nav_spacer(),
          nav_panel(
            title = "Aide",
            withMathJax(
              includeMarkdown("www/introduction.Rmd")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  data_rv <- reactiveValues(
    data = NULL,
    manifest_vars = NULL,
    category_labels = list(),
    models = list(),
    best_model = NULL,
    bic_best_class = NULL, # nombre de classes retenu automatiquement selon le BIC
    selected_class = NULL, # nombre de classes retenu pour l'interprétation (modifiable par l'étudiant·e)
    three_step_model = NULL,
    three_step_class_map = NULL
  )

  # Libellés de catégories pour un item : utilise les libellés personnalisés
  # s'ils existent et correspondent au nombre de catégories, sinon un repli
  # générique "Catégorie 1", "Catégorie 2", etc.
  resolve_category_labels <- function(category_labels, n_categories) {
    if (is.null(category_labels) || length(category_labels) != n_categories) {
      paste("Catégorie", seq_len(n_categories))
    } else {
      category_labels
    }
  }

  # Modèle utilisé dans l'onglet Interprétation : suit le choix de
  # l'étudiant·e (data_rv$selected_class), initialisé au minimum du BIC
  # mais modifiable via le sélecteur "Modèle retenu pour l'interprétation".
  interpretation_model <- reactive({
    req(data_rv$selected_class, data_rv$models)
    data_rv$models[[data_rv$selected_class]]
  })

  # Comparaison classes prédites / classes réelles pour le modèle choisi
  # dans l'onglet Prédictions (données simulées uniquement). Partagé entre
  # le résumé textuel (prediction_stats) et la matrice de confusion visuelle
  # (confusion_heatmap) pour éviter de dupliquer la logique d'appariement.
  prediction_comparison <- reactive({
    req(input$predictions_model, data_rv$models)
    model <- data_rv$models[[input$predictions_model]]
    req(model)
    req("true_class" %in% colnames(data_rv$data))

    predictions <- predict(model)
    n_classes <- length(model$P)
    predicted_class <- as.integer(predictions[, n_classes + 1L])

    true_class_numeric <- as.integer(
      gsub("Classe", "", as.character(data_rv$data$true_class))
    )

    n_estimated <- length(model$P)
    n_true <- length(unique(true_class_numeric))
    n_predicted_used <- length(unique(predicted_class))

    if (n_estimated != n_true) {
      situation <- "mismatch_n"
    } else if (n_predicted_used != n_true) {
      situation <- "unused_classes"
    } else {
      situation <- "aligned"
    }

    if (situation == "aligned") {
      raw_conf <- table(
        factor(predicted_class, levels = seq_len(n_estimated)),
        factor(true_class_numeric, levels = seq_len(n_true))
      )
      agreement_matrix <- as.matrix(raw_conf)

      # solve_class_assignment minimise les coûts.
      # L'opposé des effectifs maximise donc la concordance.
      class_map <- solve_class_assignment(-agreement_matrix)
      predicted_for_comparison <- class_map[predicted_class]

      conf_table <- table(
        Classe_prédite = factor(predicted_for_comparison, levels = seq_len(n_true)),
        Classe_réelle = factor(true_class_numeric, levels = seq_len(n_true))
      )
      accuracy <- mean(predicted_for_comparison == true_class_numeric)
    } else {
      conf_table <- table(
        Classe_prédite = factor(predicted_class, levels = seq_len(n_estimated)),
        Classe_réelle = factor(true_class_numeric, levels = seq_len(n_true))
      )
      accuracy <- NA_real_
    }

    list(
      situation = situation,
      table = conf_table,
      accuracy = accuracy,
      n_estimated = n_estimated,
      n_true = n_true,
      n_predicted_used = n_predicted_used
    )
  })

  solve_class_assignment <- function(cost_matrix) {
    n <- nrow(cost_matrix)

    if (n != ncol(cost_matrix)) {
      stop("La matrice de distances doit être carrée.")
    }

    if (n == 1L) {
      return(1L)
    }

    n_states <- bitwShiftL(1L, n)

    dp <- rep(Inf, n_states)
    parent_mask <- rep(NA_integer_, n_states)
    parent_class <- rep(NA_integer_, n_states)

    # Le masque 0 correspond à l'état initial.
    # Les vecteurs R étant indexés à partir de 1, on utilise mask + 1.
    dp[1] <- 0

    for (mask in 0:(n_states - 1L)) {
      state_idx <- mask + 1L

      if (!is.finite(dp[state_idx])) {
        next
      }

      bits <- as.integer(intToBits(mask))[seq_len(n)]
      tse_class <- sum(bits) + 1L

      if (tse_class > n) {
        next
      }

      for (po_class in seq_len(n)) {
        class_bit <- bitwShiftL(1L, po_class - 1L)

        if (bitwAnd(mask, class_bit) == 0L) {
          new_mask <- bitwOr(mask, class_bit)
          new_idx <- new_mask + 1L

          new_cost <- dp[state_idx] +
            cost_matrix[tse_class, po_class]

          if (new_cost < dp[new_idx]) {
            dp[new_idx] <- new_cost
            parent_mask[new_idx] <- mask
            parent_class[new_idx] <- po_class
          }
        }
      }
    }

    mapping <- integer(n)
    mask <- n_states - 1L

    for (tse_class in n:1L) {
      state_idx <- mask + 1L
      po_class <- parent_class[state_idx]

      mapping[tse_class] <- po_class
      mask <- parent_mask[state_idx]
    }

    mapping
  }


  # Observer pour montrer/cacher les onglets selon la source de données
  observe({
    if (input$data_source == "simulate" && !is.null(data_rv$data)) {
      showTab("data_tabs", "Infos de simulation")
      showTab("data_tabs", "Classes réelles")
    } else {
      hideTab("data_tabs", "Infos de simulation")
      hideTab("data_tabs", "Classes réelles")
    }
  })

  # Générer dynamiquement les champs pour les catégories personnalisées
  output$custom_categories_ui <- renderUI({
    req(input$n_items)
    req(input$cat_type == "custom")

    cat_inputs <- lapply(1:input$n_items, function(i) {
      numericInput(
        inputId = paste0("cat_item_", i),
        label = paste("Catégories pour l'item", i),
        value = 2,
        min = 2,
        max = 5
      )
    })

    div(
      p("Spécifiez le nombre de catégories pour chaque item:"),
      cat_inputs
    )
  })

  # Observer pour mettre à jour les options de variables d'analyse et covariables
  observe({
    req(data_rv$data)

    all_vars <- names(data_rv$data)
    analysis_vars <- setdiff(all_vars, c("true_class"))
    updateSelectInput(session, "formula_vars",
      choices = analysis_vars,
      selected = if (!is.null(data_rv$manifest_vars)) data_rv$manifest_vars else NULL
    )

    numeric_vars <- names(data_rv$data)[sapply(data_rv$data, is.numeric)]
    numeric_vars <- setdiff(numeric_vars, c("true_class"))

    if (!is.null(data_rv$manifest_vars)) {
      numeric_vars <- setdiff(
        numeric_vars,
        data_rv$manifest_vars
      )
    }

    updateSelectInput(
      session,
      "covariables",
      choices = numeric_vars,
      selected = NULL
    )
  })

  # Simuler des données
  observeEvent(input$simulate_btn, {
    req(input$n_obs, input$n_items, input$n_classes)

    if (input$cat_type == "uniform") {
      req(input$n_categories)
      nresp_vector <- rep(input$n_categories, input$n_items)
    } else {
      nresp_vector <- numeric(input$n_items)
      for (i in 1:input$n_items) {
        input_id <- paste0("cat_item_", i)
        if (!is.null(input[[input_id]])) {
          nresp_vector[i] <- input[[input_id]]
        } else {
          nresp_vector[i] <- 2
        }
      }
    }

    p <- runif(input$n_classes)
    p <- p / sum(p)

    sim_result <- poLCA::poLCA.simdata(
      N = input$n_obs,
      ndv = input$n_items,
      nresp = nresp_vector,
      nclass = input$n_classes,
      probs = NULL,
      P = p,
      pctmiss = input$pct_missing / 100,
      missval = input$pct_missing > 0,
      niv = input$n_covariates
    )

    simulated_df <- sim_result$dat

    simulated_df$true_class <- factor(sim_result$trueclass,
      levels = 1:input$n_classes,
      labels = paste0("Classe", 1:input$n_classes)
    )

    data_rv$data <- simulated_df
    data_rv$manifest_vars <- colnames(simulated_df)[1:input$n_items]

    data_rv$sim_info <- list(
      probs = sim_result$probs, # probabilités conditionnelles
      P = sim_result$P, # proportions de classes
      nresp = sim_result$nresp, # nombre de catégories par item
      pctmiss = sim_result$pctmiss, # pourcentage de données manquantes
      trueclass = sim_result$trueclass # vraies classes
    )

    updateSelectInput(session, "formula_vars",
      choices = data_rv$manifest_vars,
      selected = data_rv$manifest_vars
    )

    showNotification("Données simulées avec succès!", type = "message")
  })

  output$sim_class_props <- renderPrint({
    req(data_rv$sim_info)

    cat("Proportions des classes latentes utilisées pour la simulation:\n\n")
    class_props <- data_rv$sim_info$P
    names(class_props) <- paste("Classe", 1:length(class_props))
    print(class_props)
  })

  output$sim_cond_probs <- renderPrint({
    req(data_rv$sim_info)

    cat("Probabilités conditionnelles par item et par classe:\n\n")
    print(data_rv$sim_info$probs)
  })

  output$sim_nresp <- renderPrint({
    req(data_rv$sim_info)

    cat("Nombre de catégories par item:\n\n")
    nresp_df <- data.frame(
      Item = names(data_rv$data)[1:length(data_rv$sim_info$nresp)],
      Catégories = data_rv$sim_info$nresp
    )
    print(nresp_df)
  })

  output$sim_missing <- renderPrint({
    req(data_rv$sim_info)

    cat("Pourcentage de données manquantes (si spécifié):\n\n")
    if (is.null(data_rv$sim_info$pctmiss)) {
      cat("Aucune donnée manquante dans la simulation.")
    } else {
      print(data_rv$sim_info$pctmiss)
    }
  })

  output$true_class_plot <- renderPlot({
    req(data_rv$sim_info)

    true_class <- factor(data_rv$sim_info$trueclass,
      levels = 1:length(data_rv$sim_info$P),
      labels = paste0("Classe", 1:length(data_rv$sim_info$P))
    )

    true_class_df <- data.frame(Class = true_class)

    ggplot(true_class_df, aes(x = Class, fill = Class)) +
      geom_bar() +
      theme_minimal() +
      labs(
        title = "Distribution des classes réelles",
        x = "Classe", y = "Nombre d'observations"
      ) +
      theme(legend.position = "none") +
      geom_text(stat = "count", aes(label = ..count..), vjust = -0.5)
  })

  output$true_class_summary <- renderPrint({
    req(data_rv$sim_info)

    true_class <- factor(data_rv$sim_info$trueclass,
      levels = 1:length(data_rv$sim_info$P),
      labels = paste0("Classe", 1:length(data_rv$sim_info$P))
    )

    cat("Résumé de la distribution des classes réelles:\n\n")
    class_table <- table(true_class)
    class_pct <- prop.table(class_table) * 100

    summary_df <- data.frame(
      Classe = names(class_table),
      Effectif = as.vector(class_table),
      Pourcentage = round(as.vector(class_pct), 2)
    )

    print(summary_df)
  })

  observeEvent(input$load_example_btn, {
    req(input$example_data)

    if (input$example_data == "carcinoma") {
      data("carcinoma", package = "poLCA")
      data_rv$data <- carcinoma
      data_rv$manifest_vars <- c("A", "B", "C", "D", "E", "F", "G")
    } else if (input$example_data == "cheating") {
      data("cheating", package = "poLCA")
      data_rv$data <- cheating
      data_rv$manifest_vars <- c("LIEEXAM", "LIEPAPER", "FRAUD", "COPYEXAM")
    } else if (input$example_data == "election") {
      data("election", package = "poLCA")
      data_rv$data <- election
      data_rv$manifest_vars <- c(
        "MORALG", "CARESG", "KNOWG", "LEADG", "DISHONG", "INTELG", "MORALB",
        "CARESB", "KNOWB", "LEADB", "DISHONB", "INTELB"
      )
    } else if (input$example_data == "gss82") {
      data("gss82", package = "poLCA")
      data_rv$data <- gss82
      data_rv$manifest_vars <- c("PURPOSE", "NOSAY", "VOTING", "COMPLEX")
    } else if (input$example_data == "values") {
      data("values", package = "poLCA")
      data_rv$data <- values
      data_rv$manifest_vars <- colnames(values)[2:9]
    } else if (input$example_data == "ex1.poLCA") {
      data("ex1.poLCA", package = "poLCAExtra")
      data_rv$data <- ex1.poLCA
      manifest_cols <- setdiff(names(ex1.poLCA), c("continuous", "categorical"))
      data_rv$manifest_vars <- manifest_cols
    } else if (input$example_data == "ex2.poLCA") {
      data("ex2.poLCA", package = "poLCAExtra")
      data_rv$data <- ex2.poLCA
      manifest_cols <- setdiff(names(ex2.poLCA), "continue")
      data_rv$manifest_vars <- manifest_cols
    }

    updateSelectInput(session, "formula_vars",
      choices = data_rv$manifest_vars,
      selected = data_rv$manifest_vars
    )
  })

  observeEvent(input$upload_file, {
    req(input$upload_file)

    file_ext <- tools::file_ext(input$upload_file$name)

    uploaded_data <- tryCatch(
      {
        if (file_ext == "csv") {
          read.csv(input$upload_file$datapath,
            header = input$header,
            stringsAsFactors = TRUE
          )
        } else if (file_ext == "xlsx") {
          readxl::read_excel(input$upload_file$datapath,
            col_names = input$header
          ) %>%
            as.data.frame()
        } else if (file_ext == "dta") {
          haven::read_dta(input$upload_file$datapath) %>%
            as.data.frame()
        } else if (file_ext == "sav") {
          haven::read_sav(input$upload_file$datapath) %>%
            as.data.frame()
        } else {
          showNotification("Format de fichier non supporté.", type = "error")
          return(NULL)
        }
      },
      error = function(e) {
        showNotification(paste("Erreur lors du chargement du fichier:", conditionMessage(e)), type = "error")
        return(NULL)
      }
    )

    if (!is.null(uploaded_data)) {
      data_rv$data <- uploaded_data
      data_rv$manifest_vars <- colnames(uploaded_data)

      updateSelectInput(session, "formula_vars",
        choices = data_rv$manifest_vars,
        selected = data_rv$manifest_vars[1:min(5, length(data_rv$manifest_vars))]
      )

      showNotification("Fichier chargé avec succès!", type = "message")
    }
  })

  output$data_preview <- renderDT({
    req(data_rv$data)

    cov_cols <- grep(
      "^X[0-9]+$",
      names(data_rv$data),
      value = TRUE
    )

    dt <- datatable(
      data_rv$data,
      options = list(
        pageLength = 10,
        searching = FALSE,
        autoWidth = TRUE
      ),
      rownames = FALSE
    )

    if (length(cov_cols) > 0) {
      dt <- dt %>%
        formatRound(
          columns = cov_cols,
          digits = 3
        )
    }

    dt
  })


  observeEvent(input$run_analysis, {
    req(data_rv$data, input$formula_vars, input$max_classes)

    data_to_analyze <- data.frame(data_rv$data)

    valid_vars <- input$formula_vars[
      input$formula_vars %in% names(data_to_analyze)
    ]

    if (length(valid_vars) == 0) {
      showNotification(
        "Aucune variable valide sélectionnée pour l'analyse.",
        type = "error"
      )
      return(NULL)
    }

    n_modalities <- sapply(
      valid_vars,
      function(var) {
        length(unique(stats::na.omit(data_to_analyze[[var]])))
      }
    )

    high_cardinality_vars <- names(n_modalities)[n_modalities > 10]

    if (length(high_cardinality_vars) > 0L) {
      showNotification(
        paste0(
          "Variable(s) comportant trop de modalités pour cette analyse : ",
          paste(high_cardinality_vars, collapse = ", "),
          ". Les indicateurs LCA devraient être des variables catégorielles ",
          "avec un nombre raisonnable de modalités (10 au maximum dans cette application)."
        ),
        type = "error",
        duration = 12
      )
      return(NULL)
    }


    # ------------------------------------------------------------
    # Préparation des indicateurs pour poLCA
    # ------------------------------------------------------------

    # ------------------------------------------------------------
    # Validation et préparation des indicateurs pour poLCA
    # ------------------------------------------------------------

    for (var in valid_vars) {
      x <- data_to_analyze[[var]]
      x_nonmissing <- x[!is.na(x)]

      n_categories <- length(unique(x_nonmissing))

      if (n_categories < 2L) {
        showNotification(
          paste0(
            "La variable ", var,
            " ne contient pas au moins deux catégories observées."
          ),
          type = "error",
          duration = 10
        )
        return(NULL)
      }

      if (n_categories > 10L) {
        showNotification(
          paste0(
            "La variable ", var,
            " contient ", n_categories,
            " catégories. Un indicateur LCA ne peut pas dépasser ",
            "10 catégories dans cette application."
          ),
          type = "error",
          duration = 12
        )
        return(NULL)
      }

      if (is.numeric(x)) {
        valid_numeric_codes <- all(
          x_nonmissing == floor(x_nonmissing) &
            x_nonmissing >= 0 &
            x_nonmissing <= 9
        )

        if (!valid_numeric_codes) {
          showNotification(
            paste0(
              "La variable numérique ", var,
              " doit être catégorielle et codée avec des entiers de 0 à 9."
            ),
            type = "error",
            duration = 12
          )
          return(NULL)
        }
      }

      # Recodage interne des catégories en 1, 2, ..., K
      # Les libellés originaux sont conservés pour l'affichage.
      # Les données originales dans data_rv$data ne sont pas modifiées.

      x_factor <- factor(x)

      data_rv$category_labels[[var]] <- levels(x_factor)

      data_to_analyze[[var]] <- factor(
        as.integer(x_factor)
      )
    }

    # ------------------------------------------------------------
    # Modèle de mesure : les covariables ne participent pas
    # à la formation initiale des classes
    # ------------------------------------------------------------

    formula_str <- paste(
      "cbind(",
      paste(valid_vars, collapse = ", "),
      ") ~ 1"
    )

    formula_obj <- as.formula(formula_str)

    # ------------------------------------------------------------
    # Réinitialisation
    # ------------------------------------------------------------

    data_rv$models <- list()
    data_rv$best_model <- NULL
    data_rv$three_step_model <- NULL
    data_rv$three_step_class_map <- NULL

    # ------------------------------------------------------------
    # Barre de progression
    # ------------------------------------------------------------

    progress <- shiny::Progress$new()

    progress$set(
      message = "Ajustement des modèles",
      value = 0
    )

    on.exit(progress$close())

    class_range <- 1:input$max_classes

    progress$set(
      value = 0.2,
      detail = paste(
        "Préparation de l'analyse pour 1 à",
        input$max_classes,
        "classes"
      )
    )

    # ------------------------------------------------------------
    # Analyse LCA principale
    # ------------------------------------------------------------

    tryCatch(
      {
        progress$set(
          value = 0.5,
          detail = "Analyse en cours..."
        )

        data_rv$LCA_result <- poLCAExtra::poLCA(
          formula = formula_obj,
          data = data_to_analyze,
          nclass = class_range,
          maxiter = input$max_iter,
          nrep = input$n_starts,
          verbose = FALSE,
          tol = 1e-5
        )

        progress$set(
          value = 0.8,
          detail = "Traitement des résultats..."
        )

        # --------------------------------------------------------
        # Récupération des différents modèles ajustés
        # --------------------------------------------------------

        if ("LCA" %in% names(data_rv$LCA_result)) {
          for (i in seq_along(class_range)) {
            data_rv$models[[as.character(class_range[i])]] <- data_rv$LCA_result$LCA[[i]]
          }
        } else if (length(class_range) == 1) {
          data_rv$models[[as.character(class_range[1])]] <- data_rv$LCA_result
        } else {
          for (i in seq_along(class_range)) {
            data_rv$models[[as.character(class_range[i])]] <- data_rv$LCA_result[[i]]
          }
        }

        # --------------------------------------------------------
        # Sélection du modèle selon le BIC
        # --------------------------------------------------------

        if (length(data_rv$models) > 0) {
          fit_data <- data.frame(
            Classes = integer(),
            LogLik = numeric(),
            AIC = numeric(),
            BIC = numeric(),
            DF = numeric(),
            stringsAsFactors = FALSE
          )

          for (i in names(data_rv$models)) {
            model <- data_rv$models[[i]]

            model_df <- if (!is.null(model$resid.df)) {
              as.numeric(model$resid.df)
            } else {
              NA_real_
            }

            fit_data <- rbind(
              fit_data,
              data.frame(
                Classes = as.integer(i),
                LogLik = model$llik,
                AIC = model$aic,
                BIC = model$bic,
                DF = model_df
              )
            )
          }

          fit_data <- fit_data[order(fit_data$Classes), ]

          admissible_idx <- which(
            is.na(fit_data$DF) | fit_data$DF >= 0
          )

          best_idx <- admissible_idx[
            which.min(fit_data$BIC[admissible_idx])
          ]

          best_class <- fit_data$Classes[best_idx]

          data_rv$best_model <-
            data_rv$models[[as.character(best_class)]]

          data_rv$bic_best_class <- as.character(best_class)

          data_rv$fit_summary <- fit_data

          invalid_models <- fit_data$Classes[
            !is.na(fit_data$DF) & fit_data$DF < 0
          ]

          if (length(invalid_models) > 0L) {
            showNotification(
              paste0(
                "Modèle(s) à ",
                paste(invalid_models, collapse = ", "),
                " classe(s) exclu(s) de la sélection automatique : ",
                "degrés de liberté négatifs."
              ),
              type = "warning",
              duration = 10
            )
          }

          # ------------------------------------------------------
          # Analyse en trois étapes des covariables
          # ------------------------------------------------------

          if (
            !is.null(input$covariables) &&
              length(input$covariables) > 0
          ) {
            # Une analyse de covariables entre classes n'a de sens
            # que si le modèle retenu comporte au moins deux classes.
            if (best_class < 2L) {
              data_rv$three_step_model <- NULL
              data_rv$three_step_class_map <- NULL

              showNotification(
                paste(
                  "Le modèle retenu selon le BIC comporte une seule classe.",
                  "L'analyse en trois étapes des covariables n'est donc pas applicable."
                ),
                type = "warning",
                duration = 8
              )
            } else {
              progress$set(
                value = 0.9,
                detail =
                  "Analyse en trois étapes des covariables..."
              )

              tryCatch(
                {
                  # ----------------------------------------------
                  # Préparation des données pour tseLCA
                  # ----------------------------------------------

                  tse_data <- data_to_analyze

                  # tseLCA exige des indicateurs codés
                  # 0, 1, 2, ...
                  for (var in valid_vars) {
                    x <- tse_data[[var]]

                    if (is.factor(x)) {
                      tse_data[[var]] <-
                        as.integer(x) - 1L
                    } else {
                      tse_data[[var]] <-
                        as.integer(factor(x)) - 1L
                    }
                  }

                  # ----------------------------------------------
                  # Estimation en trois étapes
                  # ----------------------------------------------

                  data_rv$three_step_model <-
                    tseLCA::three_step(
                      data = tse_data,
                      Y.names = valid_vars,
                      n_classes = best_class,
                      Zp.names = input$covariables,
                      use.two.step = TRUE,
                      use.modal.assignment = FALSE,
                      use.simple.cov = TRUE,
                      incomplete = anyNA(
                        tse_data[
                          ,
                          valid_vars,
                          drop = FALSE
                        ]
                      ),
                      rebase = "C1",
                      verbose = FALSE
                    )

                  # ----------------------------------------------
                  # Construction des profils comparables
                  # poLCA / tseLCA
                  # ----------------------------------------------

                  tse_phi <-
                    data_rv$three_step_model$
                      measurement_model$
                      fit0$
                      mPhi

                  po_phi_blocks <-
                    lapply(
                      seq_along(valid_vars),
                      function(item_idx) {
                        item_name <-
                          valid_vars[item_idx]

                        po_probs <-
                          data_rv$best_model$
                            probs[[item_name]]

                        if (is.null(po_probs)) {
                          po_probs <-
                            data_rv$best_model$
                              probs[[item_idx]]
                        }

                        if (is.null(po_probs)) {
                          stop(
                            paste(
                              "Probabilités conditionnelles",
                              "introuvables pour l'item",
                              item_name
                            )
                          )
                        }

                        n_cat <- ncol(po_probs)

                        if (
                          is.null(n_cat) ||
                            n_cat < 2L
                        ) {
                          stop(
                            paste(
                              "Nombre de catégories invalide",
                              "pour l'item",
                              item_name
                            )
                          )
                        }

                        if (n_cat == 2L) {
                          # Pour un indicateur binaire,
                          # mPhi représente P(Y = 1 | C).
                          matrix(
                            po_probs[, 2L],
                            nrow = 1L
                          )
                        } else {
                          # Pour un indicateur polytomique,
                          # conserver toutes les probabilités.
                          t(po_probs)
                        }
                      }
                    )

                  po_phi <-
                    do.call(
                      rbind,
                      po_phi_blocks
                    )

                  if (
                    nrow(po_phi) != nrow(tse_phi) ||
                      ncol(po_phi) != ncol(tse_phi)
                  ) {
                    stop(
                      paste(
                        "Les profils poLCA et tseLCA",
                        "n'ont pas les mêmes dimensions."
                      )
                    )
                  }

                  # ----------------------------------------------
                  # Matrice des distances entre classes
                  # ----------------------------------------------

                  n_classes_match <-
                    ncol(tse_phi)

                  distance_matrix <-
                    matrix(
                      NA_real_,
                      nrow = n_classes_match,
                      ncol = n_classes_match
                    )

                  for (
                    tse_class in
                    seq_len(n_classes_match)
                  ) {
                    for (
                      po_class in
                      seq_len(n_classes_match)
                    ) {
                      distance_matrix[
                        tse_class,
                        po_class
                      ] <- mean(
                        (
                          tse_phi[, tse_class] -
                            po_phi[, po_class]
                        )^2,
                        na.rm = TRUE
                      )
                    }
                  }

                  # ----------------------------------------------
                  # Appariement optimal des classes
                  #
                  # Programmation dynamique :
                  # chaque classe tseLCA correspond exactement
                  # à une classe poLCA.
                  # ----------------------------------------------

                  n <- n_classes_match

                  if (n == 1L) {
                    class_map <- 1L
                  } else {
                    n_states <-
                      bitwShiftL(1L, n)

                    dp <-
                      rep(
                        Inf,
                        n_states
                      )

                    parent_mask <-
                      rep(
                        NA_integer_,
                        n_states
                      )

                    parent_class <-
                      rep(
                        NA_integer_,
                        n_states
                      )

                    dp[1L] <- 0

                    for (
                      mask in
                      0:(n_states - 1L)
                    ) {
                      state_idx <-
                        mask + 1L

                      if (
                        !is.finite(
                          dp[state_idx]
                        )
                      ) {
                        next
                      }

                      bits <-
                        as.integer(
                          intToBits(mask)
                        )[seq_len(n)]

                      tse_class <-
                        sum(bits) + 1L

                      if (
                        tse_class > n
                      ) {
                        next
                      }

                      for (
                        po_class in
                        seq_len(n)
                      ) {
                        class_bit <-
                          bitwShiftL(
                            1L,
                            po_class - 1L
                          )

                        if (
                          bitwAnd(
                            mask,
                            class_bit
                          ) == 0L
                        ) {
                          new_mask <-
                            bitwOr(
                              mask,
                              class_bit
                            )

                          new_idx <-
                            new_mask + 1L

                          new_cost <-
                            dp[state_idx] +
                            distance_matrix[
                              tse_class,
                              po_class
                            ]

                          if (
                            new_cost <
                              dp[new_idx]
                          ) {
                            dp[new_idx] <-
                              new_cost

                            parent_mask[
                              new_idx
                            ] <- mask

                            parent_class[
                              new_idx
                            ] <- po_class
                          }
                        }
                      }
                    }

                    class_map <-
                      integer(n)

                    mask <-
                      n_states - 1L

                    for (
                      tse_class in
                      n:1L
                    ) {
                      state_idx <-
                        mask + 1L

                      po_class <-
                        parent_class[
                          state_idx
                        ]

                      if (
                        is.na(po_class)
                      ) {
                        stop(
                          paste(
                            "Impossible de déterminer",
                            "l'appariement des classes."
                          )
                        )
                      }

                      class_map[
                        tse_class
                      ] <- po_class

                      mask <-
                        parent_mask[
                          state_idx
                        ]
                    }
                  }

                  names(class_map) <-
                    paste0(
                      "C",
                      seq_len(n_classes_match)
                    )

                  data_rv$three_step_class_map <-
                    class_map

                  showNotification(
                    paste(
                      "Analyse en trois étapes",
                      "terminée avec succès."
                    ),
                    type = "message"
                  )
                },
                error = function(e) {
                  data_rv$three_step_model <-
                    NULL

                  data_rv$three_step_class_map <-
                    NULL

                  showNotification(
                    paste(
                      "Erreur lors de l'analyse en trois étapes :",
                      conditionMessage(e)
                    ),
                    type = "error",
                    duration = NULL
                  )
                }
              )
            }
          }

          showNotification(
            "Analyse terminée avec succès!",
            type = "message"
          )
        } else {
          showNotification(
            paste(
              "Aucun modèle n'a pu être ajusté.",
              "Vérifiez les données et les paramètres."
            ),
            type = "error"
          )
        }
      },
      error = function(e) {
        showNotification(
          paste(
            "Erreur lors de l'analyse:",
            conditionMessage(e)
          ),
          type = "error"
        )
      }
    )
  })
  output$fit_interpretation <- renderUI({
    req(data_rv$fit_summary)

    fit_data <- data_rv$fit_summary

    admissible_idx <- which(
      is.na(fit_data$DF) | fit_data$DF >= 0
    )

    if (length(admissible_idx) == 0L) {
      return(
        card(
          card_header("Lecture des résultats"),
          card_body(
            p(
              "Aucun des modèles ajustés ne peut être retenu automatiquement ",
              "selon le BIC, car aucun modèle admissible n'est disponible."
            )
          )
        )
      )
    }

    best_idx <- admissible_idx[
      which.min(fit_data$BIC[admissible_idx])
    ]

    best_class <- fit_data$Classes[best_idx]
    best_bic <- fit_data$BIC[best_idx]

    invalid_models <- fit_data$Classes[
      !is.na(fit_data$DF) & fit_data$DF < 0
    ]

    class_word <- if (best_class == 1L) "classe" else "classes"

    interpretation <- tagList(
      p(
        strong("Résultat principal : "),
        "parmi les modèles admissibles, le BIC le plus faible est obtenu ",
        "par la solution à ",
        strong(paste(best_class, class_word)),
        paste0(" (BIC = ", round(best_bic, 2), ").")
      ),
      p(
        "Cette solution est donc celle que l'application retient par défaut. ",
        "Elle ne doit toutefois pas être choisie mécaniquement : les autres ",
        "critères, la qualité de classification et l'interprétabilité des ",
        "classes doivent également être examinés."
      )
    )

    if (length(invalid_models) > 0L) {
      interpretation <- tagList(
        interpretation,
        p(
          strong("Attention : "),
          "la ou les solutions à ",
          paste(invalid_models, collapse = ", "),
          " classe(s) présentent des degrés de liberté négatifs et sont ",
          "exclues de la sélection automatique."
        )
      )
    }

    card(
      card_header("Lecture des résultats"),
      card_body(interpretation)
    )
  })

  output$fit_summary <- renderPrint({
    req(data_rv$fit_summary)

    fit_data <- data_rv$fit_summary

    if (nrow(fit_data) == 0L) {
      cat(
        "Aucun modèle n'a été ajusté avec succès. ",
        "Vérifiez les données et les paramètres.\n",
        sep = ""
      )
      return(NULL)
    }

    display_data <- fit_data

    names(display_data) <- c(
      "Classes",
      "Log-vraisemblance",
      "AIC",
      "BIC",
      "ddl"
    )

    display_data$`Log-vraisemblance` <- round(
      display_data$`Log-vraisemblance`,
      2
    )

    display_data$AIC <- round(display_data$AIC, 2)
    display_data$BIC <- round(display_data$BIC, 2)

    cat("Comparaison des modèles ajustés\n\n")

    print(
      display_data,
      row.names = FALSE
    )

    saturated_models <- fit_data$Classes[
      !is.na(fit_data$DF) & fit_data$DF == 0
    ]
  })

  output$fit_indices_plot <- renderPlot({
    req(data_rv$fit_summary)

    fit_data <- data_rv$fit_summary

    if (nrow(fit_data) == 0L) {
      return(
        ggplot() +
          annotate("text", x = 0.5, y = 0.5, label = "Aucun modèle ajusté.", size = 5) +
          theme_void()
      )
    }

    plot_data <- data.frame(
      Classes = rep(fit_data$Classes, 2),
      Indice = rep(c("AIC", "BIC"), each = nrow(fit_data)),
      Valeur = c(fit_data$AIC, fit_data$BIC)
    )

    p <- ggplot(plot_data, aes(x = Classes, y = Valeur, color = Indice)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2.8) +
      scale_x_continuous(breaks = fit_data$Classes) +
      labs(
        title = "Comparaison des solutions",
        subtitle = "Valeurs plus faibles = meilleur ajustement (compte tenu de la complexité)",
        x = "Nombre de classes",
        y = "Valeur de l'indice",
        color = "Indice"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")

    if (!is.null(data_rv$bic_best_class)) {
      highlight <- fit_data[
        fit_data$Classes == as.integer(data_rv$bic_best_class), ,
        drop = FALSE
      ]

      if (nrow(highlight) == 1L) {
        p <- p +
          geom_point(
            data = highlight,
            aes(x = Classes, y = BIC),
            inherit.aes = FALSE,
            shape = 1,
            size = 6,
            stroke = 1.4,
            color = "black"
          ) +
          annotate(
            "text",
            x = highlight$Classes,
            y = highlight$BIC,
            label = "BIC minimal",
            vjust = -1.3,
            size = 4,
            fontface = "bold"
          )
      }
    }

    p
  })

  output$best_model_summary <- renderUI({
    req(interpretation_model())

    model <- interpretation_model()
    n_classes <- length(model$P)

    class_probs <- model$P

    if (n_classes == 1) {
      class_sizes <- model$N
      class_pct <- 100
    } else if (!is.null(model$predclass)) {
      class_sizes_table <- table(
        factor(
          model$predclass,
          levels = seq_len(n_classes)
        )
      )

      class_sizes <- as.numeric(class_sizes_table)
      class_pct <- class_sizes / sum(class_sizes) * 100
    } else {
      class_sizes <- rep(NA_integer_, n_classes)
      class_pct <- rep(NA_real_, n_classes)
    }

    class_table <- data.frame(
      Classe = paste("Classe", seq_len(n_classes)),
      `Proportion estimée` = paste0(
        round(class_probs * 100, 1),
        " %"
      ),
      `Effectif modal` = ifelse(
        is.na(class_sizes),
        "—",
        class_sizes
      ),
      `Pourcentage modal` = ifelse(
        is.na(class_pct),
        "—",
        paste0(round(class_pct, 1), " %")
      ),
      check.names = FALSE
    )

    convergence_ui <- NULL

    if (
      !is.null(model$maxiter) &&
        !is.null(model$numiter) &&
        model$numiter >= model$maxiter
    ) {
      convergence_ui <- div(
        class = "alert alert-warning",
        strong("Attention : "),
        "le nombre maximal d'itérations a été atteint. ",
        "La convergence du modèle doit être vérifiée avant ",
        "d'interpréter la solution."
      )
    }

    tagList(
      card(
        card_header("Solution retenue"),
        card_body(
          layout_column_wrap(
            width = 1 / 3,
            div(
              strong("Nombre de classes"),
              p(n_classes)
            ),
            div(
              strong("BIC"),
              p(round(model$bic, 2))
            ),
            div(
              strong("Taille de l'échantillon"),
              p(model$N)
            )
          ),
          convergence_ui
        )
      ),
      card(
        card_header("Répartition entre les classes"),
        card_body(
          tags$table(
            class = "table table-striped table-hover table-bordered",
            tags$thead(
              tags$tr(
                lapply(
                  names(class_table),
                  tags$th
                )
              )
            ),
            tags$tbody(
              lapply(
                seq_len(nrow(class_table)),
                function(i) {
                  tags$tr(
                    lapply(
                      class_table[i, ],
                      tags$td
                    )
                  )
                }
              )
            )
          ),
          p(
            class = "text-muted",
            "La proportion estimée provient directement du modèle. ",
            "L'effectif modal correspond plutôt au nombre d'observations ",
            "assignées à chaque classe selon leur probabilité postérieure ",
            "la plus élevée."
          )
        )
      ),
      card(
        card_header("Comment lire cette solution?"),
        card_body(
          p(
            "Le modèle retenu selon le BIC comporte ",
            strong(n_classes),
            if (n_classes == 1) {
              " classe latente."
            } else {
              " classes latentes."
            }
          ),
          p(
            "Examinez d'abord leur importance relative, puis utilisez ",
            "les sections suivantes pour déterminer ce qui distingue ",
            "leurs profils de réponse."
          ),
          p(
            class = "text-muted",
            "Les classes sont des structures latentes estimées par le ",
            "modèle. Elles ne constituent pas automatiquement des groupes ",
            "naturels ou substantivement distincts dans la population."
          )
        )
      )
    )
  })

  output$class_interpretation <- renderUI({
    req(interpretation_model())

    model <- interpretation_model()
    n_classes <- length(model$P)

    interpretations <- lapply(
      seq_len(n_classes),
      function(class_idx) {
        class_description <- "<ul>"

        for (item_idx in seq_along(model$probs)) {
          item_name <- names(model$probs)[item_idx]
          item_probs <- model$probs[[item_idx]]

          most_prob_cat <- which.max(
            item_probs[class_idx, ]
          )

          prob_value <- item_probs[
            class_idx,
            most_prob_cat
          ]

          category_labels <- resolve_category_labels(
            data_rv$category_labels[[item_name]],
            ncol(item_probs)
          )

          category_label <- category_labels[most_prob_cat]

          if (prob_value > 0.5) {
            strength <- ifelse(
              prob_value > 0.75,
              "forte",
              "modérée"
            )

            class_description <- paste0(
              class_description,
              "<li>",
              item_name,
              " : probabilité ",
              strength,
              " (",
              round(prob_value * 100),
              " %) de répondre « ",
              category_label,
              " »</li>"
            )
          }
        }

        class_description <- paste0(
          class_description,
          "</ul>"
        )

        class_size <- model$P[class_idx]

        title <- paste0(
          "<h5>Classe ",
          class_idx,
          " (",
          round(class_size * 100),
          " % de l'échantillon)</h5>"
        )

        HTML(
          paste0(
            title,
            class_description
          )
        )
      }
    )

    intro <- paste0(
      "<p>",
      "Description des classes basée sur les probabilités ",
      "conditionnelles de réponse. Ces profils décrivent la ",
      "structure estimée par le modèle et ne constituent pas, ",
      "à eux seuls, une preuve de groupes substantifs distincts ",
      "dans la population.",
      "</p>"
    )

    HTML(
      paste0(
        intro,
        paste(interpretations, collapse = "")
      )
    )
  })

  output$profile_plot <- renderPlot({
    req(interpretation_model())

    model <- interpretation_model()
    n_classes <- length(model$P)

    profile_data <- data.frame()

    for (item_idx in seq_along(model$probs)) {
      item_name <- names(model$probs)[item_idx]
      item_probs <- model$probs[[item_idx]]

      category_labels <- resolve_category_labels(
        data_rv$category_labels[[item_name]],
        ncol(item_probs)
      )

      for (class_idx in seq_len(n_classes)) {
        for (cat_idx in seq_len(ncol(item_probs))) {
          profile_data <- rbind(
            profile_data,
            data.frame(
              Item = item_name,
              Categorie = category_labels[cat_idx],
              Classe = paste("Classe", class_idx),
              Probabilite = item_probs[class_idx, cat_idx]
            )
          )
        }
      }
    }

    profile_data$Item <- factor(
      profile_data$Item,
      levels = names(model$probs)
    )

    ggplot(
      profile_data,
      aes(
        x = Item,
        y = Probabilite,
        group = Categorie,
        linetype = Categorie
      )
    ) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 3) +
      facet_wrap(
        ~Classe,
        ncol = 2
      ) +
      scale_y_continuous(
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.2)
      ) +
      labs(
        title = "Profils des classes latentes",
        subtitle = "Probabilités conditionnelles de réponse",
        x = "Indicateur",
        y = "Probabilité conditionnelle",
        linetype = "Catégorie"
      ) +
      theme_minimal(base_size = 15) +
      theme(
        plot.title = element_text(
          size = 19,
          face = "bold"
        ),
        plot.subtitle = element_text(
          size = 15
        ),
        axis.title = element_text(
          size = 15
        ),
        axis.text = element_text(
          size = 13
        ),
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        strip.text = element_text(
          size = 15,
          face = "bold"
        ),
        legend.title = element_text(
          size = 14
        ),
        legend.text = element_text(
          size = 13
        ),
        legend.position = "bottom",
        plot.margin = margin(10, 15, 10, 10, "mm")
      )
  })

  output$cond_probs_table <- renderDT({
    req(interpretation_model())
    model <- interpretation_model()

    n_classes <- length(model$P)
    cond_probs_df <- data.frame()

    for (item_idx in seq_along(model$probs)) {
      item_name <- names(model$probs)[item_idx]
      item_probs <- model$probs[[item_idx]]

      category_labels <- resolve_category_labels(
        data_rv$category_labels[[item_name]],
        ncol(item_probs)
      )

      for (cat_idx in seq_len(ncol(item_probs))) {
        row_data <- data.frame(
          Item = item_name,
          Catégorie = category_labels[cat_idx]
        )

        for (class_idx in seq_len(n_classes)) {
          row_data[paste("Classe", class_idx)] <-
            round(item_probs[class_idx, cat_idx], 3)
        }

        cond_probs_df <- rbind(cond_probs_df, row_data)
      }
    }

    datatable(
      cond_probs_df,
      options = list(pageLength = 20),
      rownames = FALSE
    )
  })

  output$predictions_table <- renderDT({
    req(input$predictions_model, data_rv$models)

    model <- data_rv$models[[input$predictions_model]]
    if (is.null(model)) {
      return(NULL)
    }

    tryCatch(
      {
        predictions <- predict(model)

        n_classes <- length(model$P)
        colnames(predictions) <- c(
          paste("Prob_Classe", 1:n_classes, sep = ""),
          "Classe_Prédite"
        )

        predictions <- cbind(Observation = 1:nrow(predictions), predictions)
        predictions <- as.data.frame(predictions)

        for (i in 2:(n_classes + 1)) {
          predictions[, i] <- round(predictions[, i], 4)
        }

        if ("true_class" %in% colnames(data_rv$data)) {
          predictions$Classe_Réelle <- data_rv$data$true_class
        }

        dt <- datatable(
          predictions,
          options = list(
            pageLength = 10,
            searching = FALSE
          ),
          rownames = NULL
        )

        dt$x$options$dom <- 't<"bottom"p>'

        return(dt)
      },
      error = function(e) {
        return(data.frame(Erreur = paste("Impossible de générer les prédictions:", conditionMessage(e))))
      }
    )
  })

  output$prediction_stats <- renderPrint({
    req(input$predictions_model, data_rv$models)

    model <- data_rv$models[[input$predictions_model]]

    if (is.null(model)) {
      return(NULL)
    }

    tryCatch(
      {
        predictions <- predict(model)

        n_classes <- length(model$P)

        posterior_probs <- predictions[, seq_len(n_classes), drop = FALSE]
        predicted_class <- as.integer(predictions[, n_classes + 1L])

        cat("Résumé des classes prédites:\n")

        class_table <- table(predicted_class)
        class_pct <- prop.table(class_table) * 100

        class_summary <- data.frame(
          Classe = names(class_table),
          Effectif = as.vector(class_table),
          Pourcentage = round(as.vector(class_pct), 2)
        )

        print(class_summary, row.names = FALSE)

        # ------------------------------------------------------------
        # Incertitude de classification
        # ------------------------------------------------------------

        max_posterior <- apply(
          posterior_probs,
          1,
          max,
          na.rm = TRUE
        )

        cat("\nQualité de la classification modale:\n")

        cat(
          "Probabilité postérieure maximale moyenne:",
          round(mean(max_posterior, na.rm = TRUE), 3),
          "\n"
        )

        cat(
          "Probabilité postérieure maximale médiane:",
          round(median(max_posterior, na.rm = TRUE), 3),
          "\n"
        )

        cat(
          "Proportion d'observations avec une probabilité maximale < 0.70:",
          round(mean(max_posterior < 0.70, na.rm = TRUE) * 100, 2),
          "%\n"
        )

        cat(
          "\nUne probabilité maximale élevée indique une affectation plus nette.",
          "Des probabilités maximales plus faibles indiquent davantage",
          "d'incertitude quant à l'appartenance à une classe.\n"
        )

        # ------------------------------------------------------------
        # Comparaison avec les classes réelles
        # uniquement pour les données simulées
        # ------------------------------------------------------------

        if ("true_class" %in% colnames(data_rv$data)) {
          comp <- prediction_comparison()

          cat("\nComparaison avec les classes réelles:\n")

          if (comp$situation == "mismatch_n") {
            cat(
              "\nLe modèle sélectionné comporte",
              comp$n_estimated,
              "classe(s), alors que les données simulées en contiennent",
              comp$n_true,
              ".\n"
            )

            cat(
              "Une exactitude globale ne peut donc pas être calculée.\n"
            )

            cat(
              "\nMatrice de correspondance brute entre classes prédites et réelles:\n"
            )

            print(comp$table)
          } else if (comp$situation == "unused_classes") {
            cat(
              "\nLe modèle comporte bien",
              comp$n_estimated,
              "classes, mais l'affectation modale n'utilise que",
              comp$n_predicted_used,
              "classe(s).\n"
            )

            cat(
              "Les classes estimées ne peuvent donc pas être mises",
              "en correspondance de façon informative avec les classes réelles.\n"
            )

            cat(
              "L'exactitude n'est pas calculée, car elle serait dominée",
              "par la taille des classes réelles plutôt que par la qualité",
              "de récupération de la structure latente.\n"
            )

            cat(
              "\nMatrice de correspondance brute entre classes prédites et réelles:\n"
            )

            print(comp$table)
          } else {
            cat(
              "\nLes numéros des classes estimées sont arbitraires.",
              "L'application établit leur correspondance avec les classes réelles",
              "avant d'effectuer la comparaison.\n"
            )

            cat(
              "\nMatrice de confusion avec les classes réelles:\n"
            )

            print(comp$table)

            cat(
              "\nExactitude de la classification:",
              round(comp$accuracy * 100, 2),
              "%\n"
            )

            cat(
              "\nRépartition des classes prédites selon la classe réelle (%):\n"
            )

            prop_table <- prop.table(
              comp$table,
              margin = 2
            ) * 100

            print(round(prop_table, 2))
          }
        }
      },
      error = function(e) {
        cat(
          "Erreur lors du calcul des statistiques:",
          conditionMessage(e),
          "\n"
        )
      }
    )
  })


  output$model_detail_output <- renderUI({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]
    if (!is.null(model)) {
      tagList(
        h4("Détails du modèle à", input$model_detail_class, "classes"),
        card(
          card_header("Comment lire ces résultats?"),
          card_body(
            p(
              "Commencez par les proportions estimées des classes : elles indiquent ",
              "le poids relatif de chaque classe dans le modèle."
            ),
            p(
              "Comparez-les ensuite aux effectifs après classification modale. ",
              "Ces effectifs résultent de l'assignation de chaque observation à la ",
              "classe ayant la probabilité postérieure la plus élevée; ils ne sont ",
              "donc pas une seconde estimation des proportions de classes."
            ),
            p(
              "Enfin, examinez les probabilités conditionnelles pour déterminer ",
              "quels profils de réponse caractérisent et distinguent les classes."
            ),
            p(
              strong("À retenir : "),
              "une assignation modale simplifie une appartenance probabiliste. ",
              "Elle ne signifie pas que la classe d'une observation est connue ",
              "avec certitude."
            )
          )
        ),
        layout_column_wrap(
          width = 1 / 2,
          # Table 1: Probabilités des classes
          card(
            card_header("Proportions estimées des classes"),
            card_body(
              tableOutput("class_probs_table")
            )
          ),
          card(
            card_header("Effectifs après classification modale"),
            card_body(
              tableOutput("class_sizes_table")
            )
          )
        ),
        card(
          card_header("Probabilités conditionnelles par item et classe"),
          card_body(
            uiOutput("cond_probs_pretty")
          )
        )
      )
    }
  })

  output$cond_probs_pretty <- renderUI({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      return(NULL)
    }

    item_tables <- lapply(
      seq_along(model$probs),
      function(item_idx) {
        item_name <- names(model$probs)[item_idx]
        item_probs <- model$probs[[item_idx]]

        n_classes <- length(model$P)
        n_categories <- ncol(item_probs)

        category_labels <- resolve_category_labels(
          data_rv$category_labels[[item_name]],
          n_categories
        )

        header_row <- tags$tr(
          tags$th("Catégorie"),
          lapply(
            seq_len(n_classes),
            function(class_idx) {
              tags$th(paste("Classe", class_idx))
            }
          )
        )

        data_rows <- lapply(
          seq_len(n_categories),
          function(cat_idx) {
            tags$tr(
              tags$td(category_labels[cat_idx]),
              lapply(
                seq_len(n_classes),
                function(class_idx) {
                  tags$td(
                    round(
                      item_probs[class_idx, cat_idx],
                      4
                    )
                  )
                }
              )
            )
          }
        )

        div(
          h5(paste("Item:", item_name)),
          tags$table(
            class = "table table-striped table-hover table-bordered",
            tags$thead(header_row),
            tags$tbody(data_rows)
          ),
          style = "margin-bottom: 20px;"
        )
      }
    )

    div(
      p("Tableau des probabilités conditionnelles pour chaque item:"),
      item_tables
    )
  })

  output$class_probs_table <- renderTable(
    {
      req(input$model_detail_class, data_rv$models)
      model <- data_rv$models[[input$model_detail_class]]

      if (as.integer(input$model_detail_class) == 1) {
        data.frame(
          Classe = "Classe 1",
          Probabilité = 1.0
        )
      } else {
        data.frame(
          Classe = paste("Classe", 1:length(model$P)),
          Probabilité = round(model$P, 4)
        )
      }
    },
    striped = TRUE,
    hover = TRUE,
    bordered = TRUE
  )

  output$class_sizes_table <- renderTable(
    {
      req(input$model_detail_class, data_rv$models)
      model <- data_rv$models[[input$model_detail_class]]

      if (as.integer(input$model_detail_class) == 1) {
        data.frame(
          Classe = "Classe 1",
          Effectif = model$N,
          Pourcentage = 100
        )
      } else if (!is.null(model$predclass)) {
        class_sizes <- table(model$predclass)
        class_pct <- prop.table(class_sizes) * 100
        data.frame(
          Classe = names(class_sizes),
          Effectif = as.vector(class_sizes),
          Pourcentage = round(as.vector(class_pct), 2)
        )
      } else {
        data.frame(
          Classe = "Information non disponible",
          Effectif = NA,
          Pourcentage = NA
        )
      }
    },
    striped = TRUE,
    hover = TRUE,
    bordered = TRUE
  )

  output$model_technical_details <- renderPrint({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      cat("Veuillez sélectionner un modèle valide.\n")
      return(NULL)
    }

    cat(
      "Informations techniques du modèle à",
      input$model_detail_class,
      "classes:\n\n"
    )

    cat("Nombre d'observations:", model$N, "\n")
    cat("Nombre de paramètres estimés:", model$npar, "\n")

    if (!is.null(model$resid.df)) {
      cat("Degrés de liberté résiduels:", model$resid.df, "\n")
    } else {
      cat(
        "Degrés de liberté résiduels: non disponibles pour ce modèle.\n"
      )
    }

    cat("Log-vraisemblance:", model$llik, "\n")
    cat("AIC:", model$aic, "\n")
    cat("BIC:", model$bic, "\n")

    if (!is.null(model$Gsq)) {
      cat("G²:", model$Gsq, "\n")
    }

    if (!is.null(model$Chisq)) {
      cat("X²:", model$Chisq, "\n")
    }

    if (!is.null(model$numiter)) {
      cat("Nombre d'itérations:", model$numiter, "\n")

      if (!is.null(model$maxiter) && model$numiter >= model$maxiter) {
        cat(
          "ALERTE : le nombre maximal d'itérations a été atteint.\n"
        )
      } else {
        cat("L'algorithme a convergé avec succès.\n")
      }
    }

    if (
      !is.null(data_rv$LCA_result) &&
        "LCA" %in% names(data_rv$LCA_result)
    ) {
      comparison <- tryCatch(
        anova(data_rv$LCA_result)$output,
        error = function(e) NULL
      )

      if (!is.null(comparison) && "nclass" %in% names(comparison)) {
        row_idx <- which(
          comparison$nclass == as.integer(input$model_detail_class)
        )

        if (length(row_idx) == 1L) {
          output_row <- comparison[row_idx, , drop = FALSE]

          cat("\nInformations complémentaires:\n")

          if (
            "Rel.Entropy" %in% names(output_row) &&
              !is.na(output_row$Rel.Entropy)
          ) {
            cat(
              "Entropie relative:",
              round(as.numeric(output_row$Rel.Entropy), 3),
              "\n"
            )
          }

          if (
            "LMR" %in% names(output_row) &&
              !is.na(output_row$LMR)
          ) {
            cat(
              "Test LMR:",
              round(as.numeric(output_row$LMR), 3),
              "\n"
            )
          }

          if (
            "p" %in% names(output_row) &&
              !is.na(output_row$p)
          ) {
            p_value <- as.numeric(output_row$p)

            cat(
              "p-value LMR:",
              if (p_value < 0.0001) {
                "< .0001"
              } else {
                sprintf("%.4f", p_value)
              },
              "\n"
            )
          }

          if (
            "Classes.size" %in% names(output_row) &&
              !is.na(output_row$Classes.size)
          ) {
            cat(
              "Taille des classes:",
              as.character(output_row$Classes.size),
              "\n"
            )
          }
        }
      }
    }
  })


  output$model_detail_plot <- renderPlot({
    req(input$model_detail_class, data_rv$models)

    model_class <- as.integer(input$model_detail_class)

    if (model_class == 1) {
      return(
        ggplot() +
          annotate("text",
            x = 0.5, y = 0.5,
            label = "La visualisation comparative n'est pas disponible pour un modèle à 1 classe",
            size = 5
          ) +
          theme_void() +
          theme(
            plot.margin = margin(50, 50, 50, 50)
          )
      )
    }

    if (input$viz_type == "barplot") {
      plot(
        data_rv$LCA_result,
        nclass = as.integer(input$model_detail_class)
      )
    } else {
      ggplot() +
        theme_void()
    }
  })

  output$interactive_profile_plot <- renderPlotly({
    req(
      input$model_detail_class,
      data_rv$models,
      input$selected_classes,
      input$selected_items
    )

    model <- data_rv$models[[input$model_detail_class]]

    if (
      !is.null(model) &&
        length(input$selected_classes) > 0 &&
        length(input$selected_items) > 0
    ) {
      n_classes <- length(model$P)

      class_indices <- as.integer(
        gsub("Classe ", "", input$selected_classes)
      )

      profile_data <- data.frame()

      for (item_name in input$selected_items) {
        item_idx <- which(names(model$probs) == item_name)

        item_probs <- model$probs[[item_idx]]

        category_labels <- resolve_category_labels(
          data_rv$category_labels[[item_name]],
          ncol(item_probs)
        )

        for (class_idx in class_indices) {
          if (class_idx <= n_classes) {
            for (cat_idx in seq_len(ncol(item_probs))) {
              profile_data <- rbind(
                profile_data,
                data.frame(
                  Item = item_name,
                  Classe = paste("Classe", class_idx),
                  Categorie = category_labels[cat_idx],
                  Probabilite = item_probs[class_idx, cat_idx]
                )
              )
            }
          }
        }
      }

      if (nrow(profile_data) > 0) {
        profile_data$Item <- factor(
          profile_data$Item,
          levels = input$selected_items
        )

        p <- ggplot(
          profile_data,
          aes(
            x = Item,
            y = Probabilite,
            group = Categorie,
            linetype = Categorie,
            text = paste0(
              "Classe : ", Classe,
              "<br>Indicateur : ", Item,
              "<br>Catégorie : ", Categorie,
              "<br>Probabilité : ",
              sprintf("%.3f", Probabilite)
            )
          )
        ) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 3) +
          facet_wrap(
            ~Classe,
            ncol = 2
          ) +
          scale_y_continuous(
            limits = c(0, 1),
            breaks = seq(0, 1, by = 0.2)
          ) +
          labs(
            title = "Profils des classes latentes",
            subtitle = "Probabilités conditionnelles de réponse",
            x = "Indicateur",
            y = "Probabilité conditionnelle",
            linetype = "Catégorie"
          ) +
          theme_minimal(base_size = 15) +
          theme(
            plot.title = element_text(
              size = 19,
              face = "bold"
            ),
            plot.subtitle = element_text(
              size = 15
            ),
            axis.title = element_text(
              size = 15
            ),
            axis.text = element_text(
              size = 13
            ),
            axis.text.x = element_text(
              angle = 45,
              hjust = 1
            ),
            strip.text = element_text(
              size = 15,
              face = "bold"
            ),
            legend.title = element_text(
              size = 14
            ),
            legend.text = element_text(
              size = 13
            ),
            legend.position = "bottom",
            plot.margin = margin(10, 15, 10, 10, "mm")
          )

        ggplotly(
          p,
          tooltip = "text"
        ) %>%
          layout(
            legend = list(
              orientation = "h",
              y = -0.2
            )
          )
      } else {
        plot_ly() %>%
          add_annotations(
            text = "Aucune donnée disponible pour la sélection actuelle.",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE
          )
      }
    } else {
      plot_ly() %>%
        add_annotations(
          text = "Veuillez sélectionner au moins une classe et un indicateur.",
          x = 0.5,
          y = 0.5,
          showarrow = FALSE
        )
    }
  })

  output$download_data <- downloadHandler(
    filename = function() {
      ext <- input$export_format
      paste0("donnees_simulees_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", ext)
    },
    content = function(file) {
      data_to_export <- data_rv$data

      switch(input$export_format,
        "csv" = {
          write.csv(data_to_export, file, row.names = FALSE)
        },
        "xlsx" = {
          writexl::write_xlsx(data_to_export, file)
        },
        "dta" = {
          haven::write_dta(data_to_export, file)
        },
        "sav" = {
          haven::write_sav(data_to_export, file)
        }
      )
    }
  )

  output$download_ui <- renderUI({
    if (!is.null(data_rv$data) && input$data_source == "simulate") {
      div(
        style = "margin-top: 40px; padding: 20px; border-top: 1px solid #eee;",
        h4("Exporter les données"),
        radioButtons("export_format", "Format d'exportation:",
          choices = c(
            "CSV" = "csv",
            "Excel (XLSX)" = "xlsx",
            "Stata (DTA)" = "dta",
            "SPSS (SAV)" = "sav"
          ),
          inline = TRUE
        ),
        downloadButton("download_data", "Télécharger les données", class = "btn-success")
      )
    }
  })

  output$data_source_options <- renderUI({
    if (input$data_source == "simulate") {
      tagList(
        layout_column_wrap(
          width = 1 / 2,
          numericInput("n_obs", "N:", 500, min = 100, max = 10000),
          numericInput("n_items", "# items:", 4, min = 3, max = 15)
        ),
        radioButtons("cat_type", "Type de catégorisation:",
          choices = c(
            "Uniforme" = "uniform",
            "Personnalisé" = "custom"
          ),
          selected = "uniform",
          inline = TRUE
        ),
        uiOutput("categories_input_ui"),
        numericInput("n_classes", "Nombre de classes latentes:", 3, min = 2, max = 10),
        numericInput("n_covariates", "Nombre de covariables:", 0, min = 0, max = 10, step = 1),
        numericInput("pct_missing", "Pourcentage de données manquantes:", 0, min = 0, max = 50, step = 5),
        actionButton("simulate_btn", "Simuler les données", class = "btn-primary")
      )
    } else if (input$data_source == "example") {
      tagList(
        selectInput("example_data", "Jeu de données exemple:",
          choices = c(
            "Données carcinome (poLCA)" = "carcinoma",
            "Données cheating (poLCA)" = "cheating",
            "Données élections (poLCA)" = "election",
            "Données GSS 1982 (poLCA)" = "gss82",
            "Données valeurs (poLCA)" = "values",
            "Exemple 1 (poLCAExtra)" = "ex1.poLCA",
            "Exemple 2 (poLCAExtra)" = "ex2.poLCA"
          )
        ),
        actionButton("load_example_btn", "Charger l'exemple", class = "btn-primary")
      )
    } else if (input$data_source == "upload") {
      tagList(
        fileInput("upload_file", "Charger un fichier:",
          accept = c(
            "text/csv", ".csv",
            "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet", ".xlsx",
            "application/x-stata", ".dta",
            "application/x-spss-sav", ".sav"
          )
        ),
        checkboxInput("header", "Le fichier a une en-tête", TRUE)
      )
    }
  })

  output$categories_input_ui <- renderUI({
    if (input$cat_type == "uniform") {
      numericInput("n_categories", "Nombre de catégories par item:", 2, min = 2, max = 5)
    } else if (input$cat_type == "custom") {
      uiOutput("custom_categories_ui")
    }
  })

  output$residual_patterns <- renderUI({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      return(
        p("Veuillez sélectionner un modèle valide.")
      )
    }

    tryCatch(
      {
        result <- poLCAExtra::poLCA.residual.pattern(
          model,
          nclass = as.integer(input$model_detail_class)
        )

        result_text <- capture.output(
          print(result)
        )

        tagList(
          card(
            card_header("Résidus des patterns de réponse"),
            card_body(
              p(
                "Le tableau compare les fréquences observées et attendues ",
                "des patterns de réponse les plus fréquents."
              ),
              tags$pre(
                style = paste0(
                  "white-space: pre-wrap;",
                  "font-size: 0.95rem;",
                  "overflow-x: auto;"
                ),
                paste(result_text, collapse = "\n")
              )
            )
          ),
          card(
            card_header("Comment lire ce diagnostic?"),
            card_body(
              p(
                "La colonne z contient les résidus standardisés. ",
                "Une valeur absolue élevée indique qu'un pattern de réponse ",
                "est moins bien reproduit par le modèle."
              ),
              p(
                strong("Repère pratique : "),
                "des valeurs de |z| supérieures à 1,96 méritent une ",
                "attention particulière."
              ),
              p(
                class = "text-muted",
                "Un pattern problématique isolé ne suffit toutefois pas ",
                "à conclure que l'hypothèse d'indépendance locale est violée. ",
                "Ce diagnostic doit être examiné avec les associations ",
                "bivariées résiduelles."
              )
            )
          )
        )
      },
      error = function(e) {
        p(
          "Impossible de calculer les résidus des patterns : ",
          conditionMessage(e)
        )
      }
    )
  })

  output$local_independence_bivariate <- renderUI({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      return(
        p("Veuillez sélectionner un modèle valide.")
      )
    }

    tryCatch(
      {
        model_cov <- model

        model_cov$y <- apply(
          model$y,
          2,
          function(x) {
            if (is.factor(x)) {
              as.integer(x)
            } else {
              as.numeric(x)
            }
          }
        )

        result <- poLCAExtra::poLCA.cov(model_cov)

        global_ui <- NULL

        if (!is.null(result$chisq) && length(result$chisq) >= 3L) {
          chi_global <- as.numeric(result$chisq[1])
          df_global <- as.numeric(result$chisq[2])
          p_global <- as.numeric(result$chisq[3])

          p_display <- if (p_global < 0.0001) {
            "< .0001"
          } else {
            sprintf("%.4f", p_global)
          }

          global_ui <- card(
            card_header("Diagnostic global"),
            card_body(
              layout_column_wrap(
                width = 1 / 3,
                div(
                  strong("Chi carré"),
                  p(round(chi_global, 3))
                ),
                div(
                  strong("Degrés de liberté"),
                  p(df_global)
                ),
                div(
                  strong("p-value"),
                  p(p_display)
                )
              )
            )
          )
        }

        if (is.null(result$stat) || NROW(result$stat) == 0L) {
          return(
            tagList(
              global_ui,
              p("Aucune statistique bivariée n'est disponible pour ce modèle.")
            )
          )
        }

        stat_raw <- as.data.frame(
          result$stat,
          stringsAsFactors = FALSE
        )

        stat_table <- data.frame(
          Paire = as.character(stat_raw[["pair"]]),
          Observé = round(as.numeric(stat_raw[["Observed"]]), 4),
          Attendu = round(as.numeric(stat_raw[["Expected"]]), 4),
          `Chi carré` = round(
            as.numeric(stat_raw[["chisq"]]),
            3
          ),
          p_num = as.numeric(stat_raw[["p"]]),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )

        p_values <- stat_table$p_num

        stat_table$p <- vapply(
          p_values,
          function(x) {
            if (is.na(x)) {
              return(NA_character_)
            }

            if (x < 0.0001) {
              return("< .0001")
            }

            sprintf("%.4f", x)
          },
          character(1)
        )

        stat_table$p_num <- NULL

        n_significant <- sum(
          p_values < 0.05,
          na.rm = TRUE
        )

        interpretation_ui <- if (n_significant == 0L) {
          tagList(
            p(
              "Aucune paire d'indicateurs ne présente une association ",
              "résiduelle statistiquement significative au seuil de 5 %."
            ),
            p(
              strong("Lecture : "),
              "ce diagnostic ne met pas en évidence de violation ",
              "bivariée de l'indépendance locale."
            )
          )
        } else {
          tagList(
            p(
              n_significant,
              " paire(s) d'indicateurs présente(nt) une association ",
              "résiduelle statistiquement significative au seuil de 5 %."
            ),
            p(
              strong("Lecture : "),
              "ces paires méritent une attention particulière; elles ",
              "suggèrent qu'une association subsiste après la prise en ",
              "compte des classes latentes."
            )
          )
        }

        tagList(
          global_ui,
          card(
            card_header("Associations résiduelles par paire"),
            card_body(
              tags$table(
                class = "table table-striped table-hover table-bordered",
                tags$thead(
                  tags$tr(
                    lapply(
                      names(stat_table),
                      tags$th
                    )
                  )
                ),
                tags$tbody(
                  lapply(
                    seq_len(nrow(stat_table)),
                    function(i) {
                      tags$tr(
                        lapply(
                          stat_table[i, ],
                          tags$td
                        )
                      )
                    }
                  )
                )
              )
            )
          ),
          card(
            card_header("Interprétation"),
            card_body(
              interpretation_ui
            )
          )
        )
      },
      error = function(e) {
        p(
          "Impossible de calculer les associations bivariées : ",
          conditionMessage(e)
        )
      }
    )
  })

  # Observer unifié pour mettre à jour tous les sélecteurs de modèles
  observe({
    if (length(data_rv$models) > 0) {
      model_choices <- names(data_rv$models)
      names(model_choices) <- paste("Modèle à", model_choices, "classes")
      selected_model <- data_rv$bic_best_class

      updateSelectInput(session, "model_detail_class", choices = model_choices, selected = selected_model)
      updateSelectInput(session, "predictions_model", choices = model_choices, selected = selected_model)
      updateSelectInput(session, "final_model_choice", choices = model_choices, selected = selected_model)

      if (length(model_choices) > 1) {
        sorted_models <- sort(as.integer(names(data_rv$models)))
        default_complex <- as.character(sorted_models[length(sorted_models)])
        default_simple <- as.character(sorted_models[length(sorted_models) - 1])

        updateSelectInput(session, "lrt_model1", choices = model_choices, selected = model_choices[default_complex])
        updateSelectInput(session, "lrt_model2", choices = model_choices, selected = model_choices[default_simple])
      }
    }
  })

  # Synchronise le choix de l'étudiant·e avec le modèle utilisé pour l'interprétation
  observeEvent(input$final_model_choice, {
    req(input$final_model_choice)
    data_rv$selected_class <- input$final_model_choice
  })

  observeEvent(input$reset_final_model, {
    req(data_rv$bic_best_class)
    updateSelectInput(session, "final_model_choice", selected = data_rv$bic_best_class)
  })

  output$final_model_notice <- renderUI({
    req(input$final_model_choice, data_rv$bic_best_class)

    if (input$final_model_choice == data_rv$bic_best_class) {
      p(
        class = "text-muted",
        icon("circle-check"),
        " Ce choix correspond à la solution retenue par le BIC."
      )
    } else {
      p(
        class = "text-warning",
        icon("triangle-exclamation"),
        " Ce choix diffère de la solution retenue par le BIC (modèle à ",
        data_rv$bic_best_class,
        " classes). Assurez-vous que ce choix est justifié (interprétabilité, ",
        "taille des classes, qualité de la classification)."
      )
    }
  })

  observeEvent(c(input$lrt_model1, input$lrt_model2), {
    if (!is.null(input$lrt_model1) && !is.null(input$lrt_model2)) {
      classes1 <- as.integer(input$lrt_model1)
      classes2 <- as.integer(input$lrt_model2)

      if (!is.na(classes1) && !is.na(classes2) && classes2 > classes1) {
        isolate({
          updateSelectInput(session, "lrt_model1", selected = input$lrt_model2)
          updateSelectInput(session, "lrt_model2", selected = input$lrt_model1)
        })
      }
    }
  })


  observeEvent(input$run_lrt, {
    req(input$lrt_model1, input$lrt_model2)

    model1 <- data_rv$models[[input$lrt_model1]]
    model2 <- data_rv$models[[input$lrt_model2]]

    classes1 <- as.integer(input$lrt_model1)
    classes2 <- as.integer(input$lrt_model2)

    classe_label <- function(k) {
      if (k == 1L) "classe" else "classes"
    }

    if (classes1 != classes2 + 1L) {
      output$lrt_results <- renderPrint({
        cat(
          "Le test LMR exige deux solutions adjacentes : ",
          "k classes et k - 1 classes.\n",
          sep = ""
        )
      })

      output$lrt_interpretation <- renderUI(NULL)
      return()
    }

    if (is.null(model1) || is.null(model2)) {
      output$lrt_results <- renderPrint({
        cat("Une ou plusieurs solutions sélectionnées ne sont pas disponibles.\n")
      })

      output$lrt_interpretation <- renderUI(NULL)
      return()
    }

    tryCatch(
      {
        result <- poLCAExtra::poLCA.lrt(model1, model2)

        output$lrt_results <- renderPrint({
          cat(
            "Test ajusté de Lo-Mendell-Rubin\n\n",
            classes1, " ", classe_label(classes1),
            " vs ",
            classes2, " ", classe_label(classes2),
            "\n\n",
            sep = ""
          )

          cat(
            "Statistique LMR ajustée : ",
            round(result$lmr, 3),
            "\n",
            sep = ""
          )

          cat(
            "Degrés de liberté : ",
            result$df,
            "\n",
            sep = ""
          )

          cat(
            "p-value LMR : ",
            if (result$lmr.p < 0.0001) {
              "< .0001"
            } else {
              sprintf("%.4f", result$lmr.p)
            },
            "\n",
            sep = ""
          )
        })

        output$lrt_interpretation <- renderUI({
          if (result$lmr.p < 0.05) {
            interpretation <- tagList(
              p(
                strong("Interprétation : "),
                "la solution à ",
                strong(paste(classes1, classe_label(classes1))),
                " améliore significativement l'ajustement par rapport ",
                "à la solution à ",
                strong(paste(classes2, classe_label(classes2))),
                " selon le test LMR."
              )
            )
          } else {
            interpretation <- tagList(
              p(
                strong("Interprétation : "),
                "le test LMR ne fournit pas suffisamment d'éléments ",
                "pour conclure que la solution à ",
                strong(paste(classes1, classe_label(classes1))),
                " améliore l'ajustement par rapport à la solution à ",
                strong(paste(classes2, classe_label(classes2))),
                "."
              )
            )
          }

          tagList(
            interpretation,
            p(
              strong("À retenir : "),
              "ce résultat doit être considéré avec les critères ",
              "d'information, la qualité de classification et ",
              "l'interprétabilité des classes."
            )
          )
        })
      },
      error = function(e) {
        output$lrt_results <- renderPrint({
          cat(
            "Impossible d'exécuter le test LMR : ",
            conditionMessage(e),
            "\n",
            sep = ""
          )
        })

        output$lrt_interpretation <- renderUI(NULL)
      }
    )
  })
  output$r3step_results <- renderPrint({
    req(
      data_rv$three_step_model,
      data_rv$three_step_class_map
    )

    fit <- data_rv$three_step_model
    class_map <- data_rv$three_step_class_map

    estimates <- fit$three_step
    vcov_mat <- fit$three_step_vcov

    if (is.null(estimates) || is.null(vcov_mat)) {
      cat("Les résultats de l'analyse en trois étapes ne sont pas disponibles.\n")
      return(NULL)
    }

    # ------------------------------------------------------------
    # Informations générales
    # ------------------------------------------------------------

    cat("Analyse en trois étapes des covariables\n")
    cat("-----------------------------------------\n\n")

    cat("Nombre de classes :", fit$n_classes, "\n")
    cat("Estimateur :", fit$estimator, "\n")

    if (!is.null(fit$llik)) {
      cat("Log-vraisemblance :", round(fit$llik, 4), "\n")
    }

    if (!is.null(fit$AIC)) {
      cat("AIC :", round(fit$AIC, 4), "\n")
    }

    if (!is.null(fit$BIC)) {
      cat("BIC :", round(fit$BIC, 4), "\n")
    }

    if (!is.null(fit$entropy.R2)) {
      cat(
        "R² d'entropie ajusté :",
        round(fit$entropy.R2, 4),
        "\n"
      )
    }

    cat("\n")

    # ------------------------------------------------------------
    # Classe de référence
    # ------------------------------------------------------------

    tse_reference <- 1L
    po_reference <- unname(class_map[tse_reference])

    cat(
      "Classe de référence : classe",
      po_reference,
      "\n\n"
    )

    # ------------------------------------------------------------
    # Tableau des coefficients
    # ------------------------------------------------------------

    estimates <- as.matrix(estimates)

    se_values <- sqrt(diag(vcov_mat))

    if (length(se_values) != length(estimates)) {
      cat(
        "Impossible de construire le tableau des coefficients :",
        "dimensions incompatibles.\n"
      )
      return(NULL)
    }

    se_matrix <- matrix(
      se_values,
      nrow = nrow(estimates),
      ncol = ncol(estimates)
    )

    z_matrix <- estimates / se_matrix
    p_matrix <- 2 * pnorm(abs(z_matrix), lower.tail = FALSE)

    predictor_names <- rownames(estimates)

    if (is.null(predictor_names)) {
      predictor_names <- paste0(
        "Paramètre ",
        seq_len(nrow(estimates))
      )
    }

    results_list <- list()

    for (j in seq_len(ncol(estimates))) {
      tse_target <- j + 1L
      po_target <- unname(class_map[tse_target])

      comparison_label <- paste0(
        "Classe ",
        po_target,
        " vs classe ",
        po_reference
      )

      block <- data.frame(
        Comparaison = rep(comparison_label, nrow(estimates)),
        Paramètre = predictor_names,
        Estimate = estimates[, j],
        Erreur_standard = se_matrix[, j],
        z = z_matrix[, j],
        p_num = p_matrix[, j],
        stringsAsFactors = FALSE
      )

      results_list[[j]] <- block
    }

    results <- do.call(rbind, results_list)

    results$Estimate <- round(results$Estimate, 4)
    results$Erreur_standard <- round(results$Erreur_standard, 4)
    results$z <- round(results$z, 4)

    results$p <- ifelse(
      results$p_num < 0.0001,
      "< .0001",
      sprintf("%.4f", results$p_num)
    )

    results$p_num <- NULL

    rownames(results) <- NULL

    print(
      results,
      row.names = FALSE,
      right = FALSE
    )

    cat("\n")

    cat(
      "Les coefficients comparent chaque classe à la classe",
      po_reference,
      "de référence.\n"
    )

    cat(
      "Un coefficient positif indique qu'une augmentation de la covariable",
      "est associée à une probabilité relative plus élevée d'appartenir",
      "à la classe correspondante plutôt qu'à la classe de référence.\n"
    )
  })

  observe({
    req(input$max_classes)

    max_available <- input$max_classes

    updateNumericInput(session, "blrt_min_class",
      max = max_available - 1
    )

    updateNumericInput(session, "blrt_max_class",
      max = max_available,
      value = max_available
    )
  })

  observeEvent(input$run_blrt, {
    req(input$blrt_min_class, input$blrt_max_class, input$n_bootstrap, data_rv$data, input$formula_vars)

    if (input$blrt_min_class >= input$blrt_max_class) {
      showNotification("Le nombre minimum de classes doit être inférieur au nombre maximum.", type = "error")
      return(NULL)
    }

    output$blrt_status <- renderUI({
      div(
        class = "d-flex align-items-center gap-2 my-3",
        div(
          class = "spinner-border",
          role = "status",
          tags$span(
            class = "visually-hidden",
            "Calcul en cours"
          )
        ),
        div(
          strong("BLRT en cours..."),
          br(),
          span(
            "Les réplications bootstrap sont en cours de calcul."
          )
        )
      )
    })

    output$blrt_results <- renderPrint({
      cat("Exécution du test BLRT pour les modèles de", input$blrt_min_class, "à", input$blrt_max_class, "classes\n")
      cat("Nombre de réplications bootstrap:", input$n_bootstrap, "\n\n")
    })

    future <- callr::r_bg(function(min_class, max_class, n_reps, formula_vars, data) {
      library(poLCAExtra)

      formula_str <- paste("cbind(", paste(formula_vars, collapse = ", "), ") ~ 1")
      formula_obj <- as.formula(formula_str)

      out <- poLCA(
        formula_obj,
        nclass = min_class:max_class,
        data = data
      )

      blrt_result <- poLCAExtra::poLCA.blrt(out,
        nreps = as.integer(n_reps),
        verbose = FALSE
      )
      return(blrt_result)
    }, args = list(
      min_class = input$blrt_min_class,
      max_class = input$blrt_max_class,
      n_reps = input$n_bootstrap,
      formula_vars = input$formula_vars,
      data = data_rv$data
    ))

    observe({
      if (future$is_alive()) {
        invalidateLater(1000)
      } else {
        blrt_result <- future$get_result()
        output$blrt_status <- renderUI(NULL)

        output$blrt_results <- renderPrint({
          cat(
            "Test BLRT : solutions de ",
            input$blrt_min_class,
            " à ",
            input$blrt_max_class,
            " classes\n",
            sep = ""
          )

          cat(
            "Réplications bootstrap : ",
            input$n_bootstrap,
            "\n\n",
            sep = ""
          )

          print(blrt_result)
        })

        output$blrt_interpretation <- renderUI({
          tagList(
            p(
              "Chaque comparaison évalue si l'ajout d'une classe améliore ",
              "suffisamment l'ajustement."
            ),
            p(
              "Une petite p-value appuie la solution comportant une classe ",
              "supplémentaire. Une p-value non significative ne fournit pas ",
              "suffisamment d'éléments pour privilégier la solution plus complexe."
            ),
            p(
              strong("À retenir : "),
              "le BLRT complète les critères d'information; il ne doit pas ",
              "déterminer à lui seul le nombre de classes."
            )
          )
        })
      }
    })
  })

  output$anova_results <- renderPrint({
    req(data_rv$LCA_result)

    if (length(data_rv$models) <= 1) {
      cat(
        "Au moins deux modèles sont nécessaires pour comparer les solutions.\n"
      )
      return(NULL)
    }

    tryCatch(
      {
        comparison_result <- anova(data_rv$LCA_result)

        cat("Comparaison successive des solutions :\n\n")
        print(comparison_result)
      },
      error = function(e) {
        cat(
          "Impossible d'effectuer la comparaison des solutions : ",
          conditionMessage(e),
          "\n",
          sep = ""
        )
      }
    )
  })

  output$class_transition_plot <- renderPlotly({
    req(data_rv$models)

    class_counts <- sort(as.integer(names(data_rv$models)))

    if (length(class_counts) < 2) {
      return(
        plot_ly() %>%
          add_annotations(
            text = "Au moins deux solutions sont nécessaires pour illustrer les transitions.",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE
          )
      )
    }

    node_labels <- character(0)
    node_index <- list()

    add_node <- function(k, class_idx) {
      key <- paste(k, class_idx, sep = "_")
      if (is.null(node_index[[key]])) {
        label <- paste0(k, " classe", if (k > 1) "s" else "", " — C", class_idx)
        node_labels[length(node_labels) + 1] <<- label
        node_index[[key]] <<- length(node_labels) - 1L
      }
      node_index[[key]]
    }

    sources <- integer(0)
    targets <- integer(0)
    values <- integer(0)

    # Ordre d'affichage (haut en bas) des classes du niveau courant. La
    # numérotation brute des classes est arbitraire à chaque solution;
    # cet ordre est recalculé à chaque étape pour maximiser la continuité
    # visuelle avec le niveau précédent — il n'affecte ni les comptes ni
    # l'existence des bandes, seulement leur position verticale.
    k_first <- class_counts[1]
    prev_order <- seq_len(k_first)
    for (class_idx in prev_order) add_node(k_first, class_idx)

    for (i in seq_len(length(class_counts) - 1)) {
      k1 <- class_counts[i]
      k2 <- class_counts[i + 1]

      model1 <- data_rv$models[[as.character(k1)]]
      model2 <- data_rv$models[[as.character(k2)]]

      if (is.null(model1) || is.null(model2)) {
        next
      }

      class1 <- if (k1 == 1) rep(1L, model1$N) else as.integer(model1$predclass)
      class2 <- if (k2 == 1) rep(1L, model2$N) else as.integer(model2$predclass)

      if (length(class1) != length(class2)) {
        next
      }

      tab <- as.matrix(
        table(
          factor(class1, levels = seq_len(k1)),
          factor(class2, levels = seq_len(k2))
        )
      )

      # Appariement optimal (même principe que la matrice de confusion) :
      # les k1 classes réelles sont complétées par (k2 - k1) lignes
      # fictives à coût nul, pour obtenir une matrice carrée k2 x k2.
      # Chaque classe réelle se voit ainsi assigner la classe du niveau
      # suivant qui reçoit le plus de ses observations; les classes sans
      # parent dominant (les lignes fictives) héritent des positions
      # restantes.
      new_order <- tryCatch(
        {
          cost_matrix <- matrix(0, nrow = k2, ncol = k2)
          cost_matrix[seq_len(k1), ] <- -tab

          class_map <- solve_class_assignment(cost_matrix)

          matched_order <- class_map[prev_order]

          if (k2 > k1) {
            remaining <- setdiff(seq_len(k2), matched_order)
            matched_order <- c(matched_order, remaining)
          }

          matched_order
        },
        error = function(e) seq_len(k2)
      )

      if (length(new_order) != k2 || anyDuplicated(new_order) > 0) {
        new_order <- seq_len(k2)
      }

      for (class_idx in new_order) add_node(k2, class_idx)

      for (a in seq_len(k1)) {
        for (b in seq_len(k2)) {
          if (tab[a, b] > 0) {
            idx1 <- add_node(k1, a)
            idx2 <- add_node(k2, b)
            sources <- c(sources, idx1)
            targets <- c(targets, idx2)
            values <- c(values, tab[a, b])
          }
        }
      }

      prev_order <- new_order
    }

    if (length(sources) == 0) {
      return(
        plot_ly() %>%
          add_annotations(
            text = "Impossible de construire le diagramme pour ces solutions.",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE
          )
      )
    }

    plot_ly(
      type = "sankey",
      orientation = "h",
      node = list(
        label = node_labels,
        pad = 12,
        thickness = 18,
        color = app_palette$primary
      ),
      link = list(
        source = sources,
        target = targets,
        value = values
      )
    ) %>%
      layout(
        title = "Évolution de la classification modale d'une solution à l'autre",
        font = list(size = 12)
      )
  })

  output$anova_interpretation <- renderUI({
    req(data_rv$LCA_result)

    tagList(
      p(
        "Les solutions comportant des nombres de classes successifs ",
        "sont comparées entre elles."
      ),
      p(
        "Une petite p-value indique que l'ajout d'une classe est appuyé ",
        "par cette comparaison. Une p-value non significative suggère ",
        "que l'ajout d'une classe n'apporte pas une amélioration ",
        "suffisamment nette selon ce test."
      ),
      p(
        strong("À retenir : "),
        "cette comparaison doit être examinée avec le BIC et ",
        "l'interprétabilité des classes."
      )
    )
  })

  output$interactive_class_selector <- renderUI({
    req(input$model_detail_class, data_rv$models)
    model <- data_rv$models[[input$model_detail_class]]

    if (!is.null(model)) {
      n_classes <- length(model$P)

      checkboxGroupInput(
        inputId = "selected_classes",
        label = "Classes à afficher :",
        choices = paste("Classe", 1:n_classes),
        selected = paste("Classe", 1:n_classes),
        inline = TRUE
      )
    }
  })

  output$interactive_item_selector <- renderUI({
    req(input$model_detail_class, data_rv$models)
    model <- data_rv$models[[input$model_detail_class]]

    if (!is.null(model)) {
      item_names <- names(model$probs)

      checkboxGroupInput(
        inputId = "selected_items",
        label = "Items à afficher :",
        choices = item_names,
        selected = item_names,
        inline = TRUE
      )
    }
  })
}


shinyApp(ui, server)
