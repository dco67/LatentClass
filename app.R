library(shiny)
library(bslib)
library(poLCA)   # Lot A : estimation directe; poLCAExtra n'est plus requis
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

# Lot A : les fonctions du moteur sont dans global.R. Pour une application
# au format app.R, Shiny ne charge PAS global.R automatiquement : on le
# charge donc explicitement (dans l'environnement global, ce qui permet
# aussi au processus du BLRT de recevoir lca_blrt_worker).
source("global.R", encoding = "UTF-8")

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
        class = "col-12 text-center avec-manuel",
        tags$h1("Analyse de Classes Latentes", style = "color: white; font-weight: bold;"),
        # Lien vers le manuel
        tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .avec-manuel { position: relative; }
  .avec-manuel a.lien-manuel { position: absolute; right: 24px; top: 50%; transform: translateY(-50%); border-color: #fff !important; text-shadow: none; }
  @media (max-width: 900px) { .avec-manuel a.lien-manuel { position: static; transform: none; margin-top: 12px; } }
"))),
        tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
          title = "Ouvrir le manuel : Analyse de classes latentes",
          href = "https://dcstats.org/LatentClass/")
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
                    uiOutput("sim_class_props"),
                    h4("Probabilités conditionnelles utilisées pour la simulation"),
                    uiOutput("sim_cond_probs"),
                    h4("Nombre de catégories par item"),
                    verbatimTextOutput("sim_nresp"),
                    h4("Données manquantes (%)"),
                    verbatimTextOutput("sim_missing"),
                    uiOutput("sim_benchmark_ui"),
                    uiOutput("sim_cov_effects_ui")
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
                     numericInput("analysis_seed", "Graine de l'estimation :", 20261215,
                       min = 1, max = 2147483646, step = 1),
                     helpText("Même graine et mêmes données : mêmes départs aléatoires dans un environnement R identique."),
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
                            "<li><strong>saBIC, CAIC, AIC3</strong> - Variantes qui pénalisent la complexité plus ou moins fortement (voir la ligne des pénalités sous le tableau)</li>",
                            "<li><strong>Entropie et plus petite classe</strong> - Netteté de la classification et taille de la classe la plus petite</li>",
                            "</ul>",
                            "Le symbole ★ marque le minimum de chaque critère. Le graphique ",
                            "reprend les critères cochés; le cercle noir marque le minimum du BIC, ",
                            "généralement le meilleur point de départ pour choisir une solution.<br><br>",
                            "En général, le BIC est préféré pour la sélection du nombre de classes, ",
                            "car il produit des solutions plus parcimonieuses. Mais ces indices ",
                            "numériques ne racontent qu'une partie de l'histoire — voir la carte ",
                            "ci-dessous."
                          )
                        )
                      ),
                      tagList(
                        layout_column_wrap(
                          width = 1,
                          card(
                            card_header("Résultats"),
                            card_body(
                              div(
                                tags$style(
                                  HTML(
                                    "#fit_summary {
         white-space: normal;
         overflow-wrap: break-word;
         word-break: normal;
         overflow-x: hidden;
       }"
                                  )
                                ),
                                uiOutput("fit_summary")
                              )
                            )
                          ),
                          card(
                            card_header("Indices d'ajustement selon le nombre de classes"),
                            card_body(
                              checkboxGroupInput(
                                "fit_plot_criteria", "Critères à afficher :",
                                choices = c("AIC", "BIC", "saBIC", "CAIC", "AIC3"),
                                selected = c("AIC", "BIC"), inline = TRUE
                              ),
                              plotOutput("fit_indices_plot", height = "360px")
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
                                tags$em("Détails des modèles > Statistiques techniques"),
                                " : une classification nette a une entropie proche de 1."
                              ),
                              tags$li(
                                strong("Test LMR (approché) et BLRT"), " — onglet ",
                                tags$em("Sélection du modèle > Tests statistiques"),
                                " : comparent formellement deux solutions adjacentes."
                              ),
                              tags$li(
                                strong("Diagramme d'évolution des classes"), " — onglet ",
                                tags$em("Sélection du modèle > Tests statistiques > Évolution des classes"),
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
                            "<b>Test LMR (approché)</b><br>",
                            "Une approximation du test ajusté de Lo-Mendell-Rubin compare deux solutions adjacentes, ",
                            "à k classes et à k - 1 classes. Sa valeur p n'est qu'indicative.<br><br>",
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
                              uiOutput("anova_results")
                            )
                          )
                        ),
                        nav_panel(
                          title = "Test LMR (approché)",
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
                                "<b>À quoi sert ce test?</b><br>",
                                "Il compare deux solutions adjacentes : une solution à k classes ",
                                "et une solution à k - 1 classes, à l'aide du rapport de ",
                                "vraisemblance corrigé selon Lo, Mendell et Rubin.<br><br>",
                                "<b>Pourquoi « approché »?</b><br>",
                                "La valeur p est calculée avec une loi du khi-deux, qui ne convient ",
                                "pas rigoureusement à la comparaison de k et k - 1 classes. Elle ",
                                "donne un ordre de grandeur; le BLRT fournit une valeur p fiable.<br><br>",
                                "<b>Comment lire le résultat?</b><br>",
                                "Une petite p-value indique que la solution à k classes ",
                                "améliore significativement l'ajustement par rapport à la ",
                                "solution à k - 1 classes. Une p-value non significative ",
                                "ne fournit pas suffisamment d'éléments pour privilégier ",
                                "la solution plus complexe.<br><br>",
                                "<b>Attention</b><br>",
                                "Ce test ne doit pas déterminer à lui seul le nombre de ",
                                "classes. Examinez également les critères d'information, ",
                                "la qualité de classification et l'interprétabilité des classes."
                              )
                            )
                          ),
                          layout_column_wrap(
                            width = 1 / 2,
                            card(
                              card_header("Contrôles du test"),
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
                              card_header("Résultats du test LMR (approché)"),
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
                                p("Spécifiez la plage de solutions à comparer (K + 1 classes contre K classes) :"),
                                layout_column_wrap(
                                  width = 1 / 2,
                                  numericInput(
                                    "blrt_min_class",
                                    "De (classes) :",
                                    1,
                                    min = 1,
                                    max = 9,
                                    width = "100%"
                                  ),
                                  numericInput(
                                    "blrt_max_class",
                                    "À (classes) :",
                                    2,
                                    min = 2,
                                    max = 10,
                                    width = "100%"
                                  )
                                ),
                                layout_column_wrap(
                                  width = 1 / 2,
                                  numericInput(
                                    "n_bootstrap",
                                    "Réplications bootstrap :",
                                    100,
                                    min = 20,
                                    max = 1000,
                                    step = 10,
                                    width = "100%"
                                  ),
                                  numericInput(
                                    "blrt_starts",
                                    "Départs par réplication :",
                                    3,
                                    min = 1,
                                    max = 20,
                                    step = 1,
                                    width = "100%"
                                  )
                                ),
                                checkboxInput(
                                  "blrt_stop_first",
                                  "Arrêter à la première comparaison non significative (5 %)",
                                  TRUE
                                ),
                                p(
                                  strong("Temps de calcul : "),
                                  "chaque réplication réestime deux modèles. Davantage de ",
                                  "réplications rendent la valeur p plus précise; davantage de ",
                                  "départs réduisent le risque de maxima locaux. Les deux ",
                                  "allongent le calcul."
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
                      ),
                      uiOutput("avepp_ui"),
                      uiOutput("truth_profiles_ui")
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
                            "de l'incertitude de classification, contrairement à l'approche ",
                            "naïve qui traite la classe modale comme observée.<br><br>",
                            "<b>Quel modèle?</b><br>",
                            "Par défaut, celui retenu dans l'onglet Interprétation. Cliquez sur ",
                            "« Estimer les effets des covariables » pour lancer le calcul.<br><br>",
                            "<b>Comment lire les coefficients?</b><br>",
                            "Chaque classe est comparée à une classe de référence. Un ",
                            "coefficient positif indique qu'une valeur plus élevée de la ",
                            "covariable est associée à une probabilité relative plus élevée ",
                            "d'appartenir à la classe considérée plutôt qu'à la classe de ",
                            "référence; un coefficient négatif indique l'inverse. Le rapport ",
                            "de cotes exp(b) exprime cet effet de façon multiplicative. La classe ",
                            "de référence se choisit librement.<br><br>",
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
                      layout_column_wrap(
                        width = 1 / 2,
                        card(
                          card_header("Réglages de l'analyse en trois étapes"),
                          card_body(
                            uiOutput("cov_selected_info"),
                            selectInput("cov_model", "Modèle de classes latentes :", choices = NULL),
                            uiOutput("cov_ref_ui"),
                            radioButtons(
                              "cov_se_type", "Erreurs standard :",
                              choices = c(
                                "Corrigées pour l'incertitude de l'étape 1 (recommandé)" = "corrected",
                                "Robustes simples (plus rapides, peuvent être trop petites)" = "simple"
                              ),
                              selected = "corrected"
                            ),
                            checkboxInput(
                              "cov_naive",
                              "Comparer avec l'approche naïve (classes modales + régression multinomiale)",
                              TRUE
                            ),
                            actionButton("run_covariates", "Estimer les effets des covariables",
                                         class = "btn-primary")
                          )
                        ),
                        card(
                          card_header("Comment se déroule l'analyse?"),
                          card_body(
                            style = "font-size: 1rem;",
                            tags$ol(
                              tags$li(strong("Étape 1 : "), "le modèle de mesure (les classes) est estimé ",
                                      "à partir des indicateurs seulement, en partant de la solution poLCA choisie."),
                              tags$li(strong("Étape 2 : "), "chaque observation reçoit ses probabilités ",
                                      "d'appartenance aux classes."),
                              tags$li(strong("Étape 3 : "), "une régression logistique multinomiale relie les ",
                                      "covariables aux classes, en corrigeant l'erreur de classification ",
                                      "(méthode ML de Vermunt; package tseLCA).")
                            ),
                            p("Les covariables ne modifient donc pas la définition des classes."),
                            p(class = "text-muted",
                              "Pour changer de covariables, utilisez le sélecteur de la barre latérale ",
                              "de l'onglet Analyse.")
                          )
                        )
                      ),
                      uiOutput("r3step_results"),
                      uiOutput("cov_plot_ui"),
                      uiOutput("cov_naive_ui"),
                      uiOutput("cov_truth_ui")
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
                            "<li><strong>Résidus des patrons</strong> - Ils montrent les patrons de réponse que le modèle reproduit moins bien. Des résidus standardisés élevés en valeur absolue peuvent signaler un problème d'ajustement local.</li>",
                            "<li><strong>Associations bivariées</strong> - Pour chaque paire d'indicateurs, le tableau croisé observé est comparé au tableau attendu sous le modèle. Le résidu bivarié (BVR = X² / ddl) résume l'écart.</li>",
                            "</ul>",
                            "Les deux diagnostics sont complémentaires. Un BVR supérieur à 3,84 pour une paire d'indicateurs suggère qu'une association résiduelle subsiste après la prise en compte des classes latentes. ",
                            "Attention : les nombreuses paires testées multiplient les occasions de faux positifs; ",
                            "les résidus et les p-values restent des diagnostics exploratoires, ",
                            "non une preuve définitive de violation de l'indépendance locale."
                          )
                        )
                      ),
                      navset_card_tab(
                        nav_panel(
                          "Résidus des patrons",
                          p(
                            "Ces résidus comparent les fréquences observées et attendues des différents patrons de réponse."
                          ),
                          radioButtons(
                            "pattern_sort", "Afficher :",
                            choices = c("Les patrons les plus fréquents" = "freq",
                                        "Les plus grands résidus |z|" = "z"),
                            selected = "freq", inline = TRUE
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
                        "Cette section résume les caractéristiques principales du modèle interprété:<br>",
                        "<ul>",
                        "<li><strong>Nombre de classes</strong> - Le nombre de classes du modèle retenu</li>",
                        "<li><strong>Critères d'ajustement</strong> - Statistiques qui ont guidé la sélection du modèle</li>",
                        "<li><strong>Probabilités des classes</strong> - Tailles relatives estimées des classes latentes</li>",
                        "<li><strong>Tailles prédites</strong> - Nombre d'observations classifiées dans chaque classe</li>",
                        "</ul>",
                        "Le modèle présenté par défaut est celui qui possède le BIC le plus faible parmi les modèles admissibles; vous pouvez en choisir un autre avec le sélecteur en haut de l'onglet."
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
    three_step_class_map = NULL,
    three_step_info = NULL, # modèle, réglages et avertissements du dernier calcul
    data_origin = NULL,
    sim_info = NULL,
    LCA_result = NULL,
    fit_summary = NULL,
    analysis_data = NULL,
    analysis_vars = NULL,
    analysis_rows = NULL, # lignes de data_rv$data effectivement analysées
    missing_info = NULL   # bilan des valeurs manquantes des indicateurs
  )

  # Lot B : un calcul BLRT doit appartenir à la spécification courante.
  # Le jeton invalide aussi un processus asynchrone devenu périmé.
  blrt_job_id <- 0L
  blrt_process <- NULL

  admissible_fit_indices <- function(fit_data) {
    which(is.finite(fit_data$BIC) &
            is.finite(fit_data$LogLik) &
            (is.na(fit_data$DF) | fit_data$DF >= 0) &
            (is.na(fit_data$Iterations) | is.na(fit_data$Limite) |
             fit_data$Iterations < fit_data$Limite))
  }

  # Lot A : les résultats appartiennent à un jeu de données et à une
  # spécification précis. Ne jamais réutiliser une estimation périmée.
  reset_analysis <- function() {
    blrt_job_id <<- blrt_job_id + 1L
    if (!is.null(blrt_process)) {
      try(if (blrt_process$is_alive()) blrt_process$kill(), silent = TRUE)
      blrt_process <<- NULL
    }
    data_rv$analysis_data <- NULL
    data_rv$analysis_vars <- NULL
    data_rv$analysis_rows <- NULL
    data_rv$missing_info <- NULL
    data_rv$models <- list()
    data_rv$LCA_result <- NULL
    data_rv$best_model <- NULL
    data_rv$bic_best_class <- NULL
    data_rv$selected_class <- NULL
    data_rv$fit_summary <- NULL
    data_rv$category_labels <- list()
    data_rv$three_step_model <- NULL
    data_rv$three_step_class_map <- NULL
    data_rv$three_step_info <- NULL

    # Les résultats lancés directement par les boutons LMR/BLRT
    # ne doivent pas demeurer visibles après changement de spécification.
    output$lrt_results <- renderPrint({
      cat("Lancez une analyse puis exécutez le test LMR (approché).")
    })
    output$lrt_interpretation <- renderUI(NULL)
    output$blrt_results <- renderPrint({
      cat("Lancez une analyse puis exécutez le BLRT.")
    })
    output$blrt_interpretation <- renderUI(NULL)
    output$blrt_status <- renderUI(NULL)
  }

  observeEvent(data_rv$data, {
    reset_analysis()
  }, ignoreInit = TRUE)

  observeEvent(
    list(input$formula_vars,
         input$max_classes, input$n_starts, input$max_iter, input$analysis_seed),
    {
      reset_analysis()
    },
    ignoreInit = TRUE
  )

  # Lot B : les covariables n'interviennent pas dans le modèle de mesure.
  # Les changer n'efface que les résultats de l'analyse en trois étapes.
  observeEvent(input$covariables, {
    data_rv$three_step_model <- NULL
    data_rv$three_step_class_map <- NULL
    data_rv$three_step_info <- NULL
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # Une sélection de source différente ne doit pas laisser visibles
  # les anciennes données ni les anciens résultats.
  observeEvent(input$data_source, {
    data_rv$data <- NULL
    data_rv$manifest_vars <- NULL
    data_rv$sim_info <- NULL
    data_rv$data_origin <- NULL
    reset_analysis()
  }, ignoreInit = TRUE)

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

    n_classes <- length(model$P)
    predicted_class <- if (n_classes == 1L) rep(1L, model$N) else as.integer(model$predclass)

    # Seules les lignes effectivement analysées sont comparées
    # (les lignes sans aucune réponse aux indicateurs sont exclues).
    rows <- data_rv$analysis_rows
    if (is.null(rows)) rows <- seq_len(nrow(data_rv$data))
    true_class_numeric <- as.integer(
      gsub("Classe", "", as.character(data_rv$data$true_class[rows]))
    )
    req(length(true_class_numeric) == length(predicted_class))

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
    if (identical(data_rv$data_origin, "simulate") &&
        identical(input$data_source, "simulate") && !is.null(data_rv$data)) {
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
  })

  # Covariables possibles : colonnes numériques qui ne sont pas utilisées
  # comme indicateurs dans la sélection courante (Lot A : la liste suit la
  # sélection des indicateurs; auparavant elle restait vide pour un
  # fichier importé).
  observe({
    req(data_rv$data)
    indicators <- input$formula_vars
    if (is.null(indicators)) indicators <- data_rv$manifest_vars
    numeric_vars <- names(data_rv$data)[vapply(data_rv$data, is.numeric, logical(1))]
    numeric_vars <- setdiff(numeric_vars, c("true_class", indicators))
    current <- isolate(input$covariables)
    updateSelectInput(
      session,
      "covariables",
      choices = numeric_vars,
      selected = intersect(current, numeric_vars)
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

    req(input$simulation_seed)
    simulation_seed <- as.numeric(input$simulation_seed)
    if (!is.finite(simulation_seed) || simulation_seed != floor(simulation_seed) ||
        simulation_seed < 1 || simulation_seed >= .Machine$integer.max) {
      showNotification("Graine de simulation invalide : entrez un entier positif.", type = "error")
      return(NULL)
    }
    set.seed(as.integer(simulation_seed))

    p <- runif(input$n_classes)
    p <- p / sum(p)

    # Profils générateurs : tirés par poLCA (« aléatoire ») ou construits
    # selon le degré de séparation demandé.
    separation <- if (is.null(input$sim_separation)) "random" else input$sim_separation
    sim_probs <- if (separation == "random") NULL else
      lca_sim_probs(input$n_classes, nresp_vector, separation)

    sim_result <- poLCA::poLCA.simdata(
      N = input$n_obs,
      ndv = input$n_items,
      nresp = nresp_vector,
      nclass = input$n_classes,
      probs = sim_probs,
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
    data_rv$data_origin <- "simulate"
    data_rv$manifest_vars <- colnames(simulated_df)[1:input$n_items]

    data_rv$sim_info <- list(
      probs = sim_result$probs, # probabilités conditionnelles
      P = sim_result$P, # proportions de classes
      nresp = sim_result$nresp, # nombre de catégories par item
      pctmiss = sim_result$pctmiss, # pourcentage de données manquantes
      trueclass = sim_result$trueclass, # vraies classes
      b = if (input$n_covariates > 0) sim_result$b else NULL, # effets des covariables (Lot B)
      separation = separation,
      seed = as.integer(simulation_seed)
    )

    updateSelectInput(session, "formula_vars",
      choices = data_rv$manifest_vars,
      selected = data_rv$manifest_vars
    )

    # Plafond de classification : probabilités postérieures calculées avec
    # les vrais paramètres (ce qu'obtiendrait un modèle parfaitement estimé).
    bench <- tryCatch({
      K <- input$n_classes
      prior <- if (!is.null(sim_result$b)) {
        X <- cbind(1, as.matrix(simulated_df[, grep("^X[0-9]+$", names(simulated_df)), drop = FALSE]))
        eta <- X %*% cbind(0, sim_result$b)
        ex <- exp(eta - apply(eta, 1, max)); ex / rowSums(ex)
      } else matrix(sim_result$P, nrow = nrow(simulated_df), ncol = K, byrow = TRUE)
      post <- lca_true_posterior(simulated_df[, seq_len(input$n_items), drop = FALSE],
                                 sim_result$probs, prior)
      ent <- 1 - sum(-post * log(pmax(post, 1e-300))) / (nrow(post) * log(K))
      list(entropy = ent,
           accuracy = mean(max.col(post, ties.method = "first") == sim_result$trueclass),
           mean_max = mean(apply(post, 1, max)))
    }, error = function(e) NULL)
    data_rv$sim_info$benchmark <- bench

    showNotification("Données simulées avec succès!", type = "message")
  })

  # Paramètres génératrices présentés en tableaux (plutôt qu'en sortie console)
  output$sim_class_props <- renderUI({
    req(data_rv$sim_info)
    P <- data_rv$sim_info$P
    display <- data.frame(
      Classe = paste("Classe", seq_along(P)),
      Proportion = formatC(P, format = "f", digits = 3),
      check.names = FALSE
    )
    tagList(
      p(style = "font-size: 1rem;", "Proportions des classes latentes utilisées pour la simulation :"),
      lca_html_table(display)
    )
  })

  output$sim_cond_probs <- renderUI({
    req(data_rv$sim_info)
    probs <- data_rv$sim_info$probs
    K <- nrow(probs[[1]])
    items <- names(data_rv$data)[seq_along(probs)]
    rows <- lapply(seq_along(probs), function(j) {
      pj <- probs[[j]]
      d <- data.frame(Item = items[j], `Catégorie` = seq_len(ncol(pj)), check.names = FALSE)
      for (k in seq_len(K)) d[[paste("Classe", k)]] <- formatC(pj[k, ], format = "f", digits = 3)
      d
    })
    display <- do.call(rbind, rows)
    display$Item[duplicated(display$Item)] <- ""
    tagList(
      p(style = "font-size: 1rem;",
        "Probabilité de chaque catégorie de réponse, pour chaque item et chaque classe génératrice :"),
      lca_html_table(display)
    )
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

  output$sim_benchmark_ui <- renderUI({
    req(data_rv$sim_info)
    si <- data_rv$sim_info
    sep_lab <- c(random = "aléatoire (profils tirés au hasard)", high = "bien séparées",
                 medium = "moyennement séparées", low = "peu séparées")
    sep <- if (is.null(si$separation)) "random" else si$separation
    b <- si$benchmark
    tagList(
      h4("Séparation des classes et plafond de classification"),
      p(style = "font-size: 1rem;", strong("Réglage : "), sep_lab[[sep]],
        if (sep != "random") paste0(" (probabilité de la catégorie dominante d'environ ",
                                    formatC(lca_separation_q[[sep]], format = "f", digits = 2), ")")),
      if (!is.null(b)) tags$ul(
        style = "font-size: 1rem;",
        tags$li("Entropie relative calculée avec les vrais paramètres : ",
                strong(formatC(b$entropy, format = "f", digits = 3))),
        tags$li("Probabilité postérieure maximale moyenne : ",
                strong(formatC(b$mean_max, format = "f", digits = 3))),
        tags$li("Exactitude maximale de la classification modale : ",
                strong(paste0(formatC(100 * b$accuracy, format = "f", digits = 1), " %")))
      ),
      p(class = "text-muted", style = "font-size: 1rem;",
        "Ces valeurs utilisent les paramètres qui ont généré les données. Elles indiquent ",
        "le meilleur résultat possible : même un modèle parfaitement estimé ne peut pas ",
        "classer les observations mieux que cela. Une estimation à partir des données fera ",
        "au mieux aussi bien, et généralement un peu moins bien.")
    )
  })

  output$sim_cov_effects_ui <- renderUI({
    req(data_rv$sim_info$b)
    b <- data_rv$sim_info$b
    K <- length(data_rv$sim_info$P)
    rn <- c("Constante", paste0("X", seq_len(nrow(b) - 1L)))
    df <- data.frame(Paramètre = rn, check.names = FALSE)
    for (k in 2:K) df[[paste("Classe", k, "vs classe 1")]] <- formatC(b[, k - 1L], format = "f", digits = 2)
    tagList(
      h4("Effets des covariables utilisés pour la simulation"),
      lca_html_table(df),
      p(class = "text-muted", style = "font-size: 1rem;",
        "Coefficients du logit multinomial (log des rapports de cotes), classe génératrice 1 ",
        "de référence. Les covariables X1, X2, ... suivent une loi normale centrée réduite. ",
        "Ces valeurs servent de référence dans l'onglet Analyse > Covariables.")
    )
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
      geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5)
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
    data_rv$sim_info <- NULL
    data_rv$data_origin <- "example"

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
      ex1.poLCA <- load_example_rda("ex1.poLCA")
      data_rv$data <- ex1.poLCA
      manifest_cols <- setdiff(names(ex1.poLCA), c("continuous", "categorical"))
      data_rv$manifest_vars <- manifest_cols
    } else if (input$example_data == "ex2.poLCA") {
      ex2.poLCA <- load_example_rda("ex2.poLCA")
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
      data_rv$sim_info <- NULL
      data_rv$data_origin <- "upload"
      data_rv$data <- uploaded_data
      # Présélection : seules les colonnes compatibles avec un indicateur
      # catégoriel (2 à 10 modalités). Les autres restent disponibles
      # comme covariables ou peuvent être ajoutées manuellement.
      data_rv$manifest_vars <- lca_guess_indicators(uploaded_data)

      showNotification(
        paste0(
          "Fichier chargé avec succès! ", length(data_rv$manifest_vars),
          " colonne(s) présélectionnée(s) comme indicateurs (2 à 10 modalités). ",
          "Vérifiez la sélection dans l'onglet Analyse."
        ),
        type = "message", duration = 10
      )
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
    req(data_rv$data, input$formula_vars, input$max_classes, input$analysis_seed)
    analysis_seed <- as.numeric(input$analysis_seed)
    if (!is.finite(analysis_seed) || analysis_seed != floor(analysis_seed) ||
        analysis_seed < 1 || analysis_seed >= .Machine$integer.max) {
      showNotification("Graine de l'estimation invalide : entrez un entier positif.", type = "error")
      return(NULL)
    }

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
    # Valeurs manquantes (Lot A)
    # ------------------------------------------------------------
    # Les observations partiellement incomplètes sont conservées : poLCA
    # utilise toutes les réponses disponibles. Seules les lignes sans
    # aucune réponse aux indicateurs sont exclues (elles n'apportent
    # aucune information sur les classes).
    n_answered <- rowSums(!is.na(data_to_analyze[, valid_vars, drop = FALSE]))
    analysis_rows <- which(n_answered > 0L)
    n_empty <- sum(n_answered == 0L)
    n_partial <- sum(n_answered > 0L & n_answered < length(valid_vars))
    data_to_analyze <- data_to_analyze[analysis_rows, , drop = FALSE]

    if (n_empty > 0L) {
      showNotification(
        paste0(n_empty, " observation(s) sans aucune réponse aux indicateurs ",
               "exclue(s) de l'analyse."),
        type = "warning", duration = 10
      )
    }

    # Photographie des données effectivement transmises à l'estimateur.
    # Le BLRT réutilise ces catégories recodées (et non le fichier brut).
    data_rv$analysis_data <- data_to_analyze
    data_rv$analysis_vars <- valid_vars
    data_rv$analysis_rows <- analysis_rows
    data_rv$missing_info <- list(
      n_total = length(n_answered),
      n_used = length(analysis_rows),
      n_complete = length(analysis_rows) - n_partial,
      n_partial = n_partial,
      n_empty = n_empty
    )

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
    data_rv$three_step_info <- NULL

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

        # Fixer les départs aléatoires de l'optimisation (Lot C).
        # Estimation directe avec poLCA (Lot A), modèle par modèle, dans
        # le même ordre qu'auparavant; na.rm = FALSE conserve les
        # observations partiellement incomplètes.
        set.seed(as.integer(analysis_seed))
        fitted_models <- lca_fit_series(
          formula = formula_obj,
          data = data_to_analyze,
          classes = class_range,
          nrep = input$n_starts,
          maxiter = input$max_iter,
          tol = 1e-5
        )
        data_rv$LCA_result <- list(models = fitted_models)

        progress$set(
          value = 0.8,
          detail = "Traitement des résultats..."
        )

        data_rv$models <- fitted_models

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
            Iterations = numeric(),
            Limite = numeric(),
            Npar = numeric(), saBIC = numeric(), CAIC = numeric(), AIC3 = numeric(),
            Entropie = numeric(), PlusPetite = numeric(),
            stringsAsFactors = FALSE
          )

          for (i in names(data_rv$models)) {
            model <- data_rv$models[[i]]

            model_df <- if (!is.null(model$resid.df)) {
              as.numeric(model$resid.df)
            } else {
              NA_real_
            }

            # Une estimation ayant atteint maxiter n'est pas admise
            # au choix automatique. NA signifie : état non documenté.
            model_iter <- if (length(model$numiter) == 1L &&
                              is.finite(model$numiter)) as.numeric(model$numiter) else NA_real_
            model_limit <- if (length(model$maxiter) == 1L &&
                               is.finite(model$maxiter)) as.numeric(model$maxiter) else NA_real_
            ic <- lca_ic(model)
            sizes <- lca_modal_sizes(model)
            fit_data <- rbind(
              fit_data,
              data.frame(
                Classes = as.integer(i),
                LogLik = model$llik,
                AIC = model$aic,
                BIC = model$bic,
                DF = model_df,
                Iterations = model_iter,
                Limite = model_limit,
                # Lot C : critères complémentaires et qualité de classification
                Npar = model$npar,
                saBIC = unname(ic["saBIC"]),
                CAIC = unname(ic["CAIC"]),
                AIC3 = unname(ic["AIC3"]),
                Entropie = lca_entropy(model),
                PlusPetite = 100 * min(sizes) / sum(sizes)
              )
            )
          }

          fit_data <- fit_data[order(fit_data$Classes), ]

          admissible_idx <- admissible_fit_indices(fit_data)
          if (length(admissible_idx) == 0L) {
            stop(paste(
              "Aucun modèle admissible avec log-vraisemblance et BIC finis.",
              "Vérifiez les données, les degrés de liberté, les départs et les itérations."
            ))
          }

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
          not_converged <- fit_data$Classes[
            !is.na(fit_data$Iterations) & !is.na(fit_data$Limite) &
              fit_data$Iterations >= fit_data$Limite
          ]
          if (length(not_converged)) {
            showNotification(
              paste("Modèle(s) exclus du choix BIC (limite d'itérations atteinte) :",
                    paste(not_converged, collapse = ", ")),
              type = "warning", duration = 12)
          }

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

          # Lot B : l'analyse des covariables n'est plus lancée ici. Elle
          # s'exécute à la demande dans l'onglet Covariables, sur le modèle
          # choisi par l'étudiant·e.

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
        data_rv$LCA_result <- NULL
        data_rv$models <- list()
        data_rv$best_model <- NULL
        data_rv$bic_best_class <- NULL
        data_rv$selected_class <- NULL
        data_rv$fit_summary <- NULL
        data_rv$three_step_model <- NULL
        data_rv$three_step_class_map <- NULL
        data_rv$three_step_info <- NULL
        data_rv$analysis_data <- NULL
        data_rv$analysis_vars <- NULL
        data_rv$analysis_rows <- NULL
        data_rv$missing_info <- NULL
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

    admissible_idx <- admissible_fit_indices(fit_data)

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

  # Lot C : tableau d'ajustement complet (critères d'information,
  # entropie, plus petite classe, convergence)
  output$fit_summary <- renderUI({
    req(data_rv$fit_summary)
    fd <- data_rv$fit_summary
    if (nrow(fd) == 0L) {
      return(p("Aucun modèle n'a été ajusté avec succès. Vérifiez les données et les paramètres."))
    }
    adm <- admissible_fit_indices(fd)
    crit <- c("AIC", "BIC", "saBIC", "CAIC", "AIC3")
    best <- vapply(crit, function(cn) {
      if (!length(adm)) return(NA_integer_)
      fd$Classes[adm][which.min(fd[[cn]][adm])]
    }, integer(1))
    fmt_crit <- function(cn) {
      v <- formatC(fd[[cn]], format = "f", digits = 1)
      ifelse(fd$Classes == best[[cn]], paste0(v, " ★"), v)
    }
    conv <- ifelse(!is.na(fd$Iterations) & !is.na(fd$Limite) & fd$Iterations >= fd$Limite,
                   "non (limite)", "oui")
    display <- data.frame(
      Classes = fd$Classes,
      `Param.` = fd$Npar,
      LL = formatC(fd$LogLik, format = "f", digits = 2),
      AIC = fmt_crit("AIC"), BIC = fmt_crit("BIC"), saBIC = fmt_crit("saBIC"),
      CAIC = fmt_crit("CAIC"), AIC3 = fmt_crit("AIC3"),
      Entropie = ifelse(is.na(fd$Entropie), "—", formatC(fd$Entropie, format = "f", digits = 3)),
      `Plus petite classe` = paste0(formatC(fd$PlusPetite, format = "f", digits = 1), " %"),
      `Convergé` = conv,
      check.names = FALSE
    )
    n_obs <- data_rv$models[[1]]$N
    pen <- c(AIC = 2, AIC3 = 3, saBIC = log((n_obs + 2) / 24), BIC = log(n_obs), CAIC = log(n_obs) + 1)
    pen <- sort(pen)
    mi <- data_rv$missing_info

    tagList(
      lca_html_table(display, highlight = fd$Classes == suppressWarnings(as.integer(data_rv$bic_best_class))),
      p(style = "font-size: 1rem;",
        strong("Solution préférée par chaque critère : "),
        paste0(crit, " : ", best, collapse = " · ")),
      p(class = "text-muted", style = "font-size: 1rem;",
        "★ = valeur minimale parmi les modèles admissibles; ligne surlignée = choix du BIC. ",
        "Pénalité par paramètre avec N = ", n_obs, " : ",
        paste0(names(pen), " ", formatC(pen, format = "f", digits = 2), collapse = " < "),
        ". Plus la pénalité est forte, plus le critère favorise les solutions comportant peu de classes."),
      if (!is.null(mi)) p(
        style = "font-size: 1rem;",
        "Observations analysées : ", mi$n_used, " sur ", mi$n_total,
        if (mi$n_partial > 0L || mi$n_empty > 0L) paste0(
          " (complètes : ", mi$n_complete,
          "; partiellement incomplètes, conservées : ", mi$n_partial,
          if (mi$n_empty > 0L) paste0("; sans aucune réponse, exclues : ", mi$n_empty) else "",
          "). Les réponses manquantes sont traitées par maximum de vraisemblance (hypothèse MAR).")
      )
    )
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

    crit <- input$fit_plot_criteria
    if (is.null(crit) || !length(crit)) crit <- c("AIC", "BIC")
    plot_data <- data.frame(
      Classes = rep(fit_data$Classes, length(crit)),
      Indice = factor(rep(crit, each = nrow(fit_data)), levels = crit),
      Valeur = unlist(lapply(crit, function(cn) fit_data[[cn]]))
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
      theme_minimal(base_size = 15) +
      theme(legend.position = "bottom")

    if (!is.null(data_rv$bic_best_class) && "BIC" %in% crit) {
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
            "Le modèle interprété comporte ",
            strong(n_classes),
            if (n_classes == 1) " classe latente" else " classes latentes",
            if (identical(as.character(n_classes), data_rv$bic_best_class)) {
              " : c'est la solution retenue par le BIC."
            } else {
              paste0(" : c'est votre choix; le BIC retenait la solution à ",
                     data_rv$bic_best_class, " classes.")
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
        predictions <- lca_predict(model)

        n_classes <- length(model$P)
        colnames(predictions) <- c(
          paste("Prob_Classe", 1:n_classes, sep = ""),
          "Classe_Prédite"
        )

        rows <- data_rv$analysis_rows
        if (is.null(rows) || length(rows) != nrow(predictions)) rows <- seq_len(nrow(predictions))
        predictions <- cbind(Observation = rows, predictions)
        predictions <- as.data.frame(predictions)

        for (i in 2:(n_classes + 1)) {
          predictions[, i] <- round(predictions[, i], 4)
        }

        if ("true_class" %in% colnames(data_rv$data)) {
          predictions$Classe_Réelle <- data_rv$data$true_class[rows]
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
        predictions <- lca_predict(model)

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


  # ------------------------------------------------------------------
  # Lot C : probabilités postérieures moyennes (AvePP) et OCC
  # ------------------------------------------------------------------
  output$avepp_ui <- renderUI({
    req(input$predictions_model, data_rv$models)
    model <- data_rv$models[[input$predictions_model]]
    req(model)
    av <- lca_avepp(model)
    if (is.null(av)) return(NULL)
    K <- nrow(av$avepp)
    display <- data.frame(`Classe modale` = paste("Classe", seq_len(K)), n = av$n, check.names = FALSE)
    for (j in seq_len(K)) display[[paste("Pr moy. classe", j)]] <- formatC(av$avepp[, j], format = "f", digits = 3)
    display$OCC <- formatC(av$occ, format = "f", digits = 1)
    weak <- av$diag < 0.70 | av$occ < 5
    card(
      card_header("Probabilités postérieures moyennes par classe modale (AvePP)"),
      card_body(
        lca_html_table(display, highlight = weak),
        p(style = "font-size: 1rem;",
          "Chaque ligne regroupe les observations assignées à une classe et donne la moyenne de ",
          "leurs probabilités postérieures pour chacune des classes. La diagonale indique à quel ",
          "point ces observations appartiennent nettement à leur classe : on recherche des ",
          "valeurs d'au moins ", strong("0,70"), ". La cote de classification correcte (OCC) ",
          "compare cette netteté à ce que donnerait une assignation au hasard selon la taille ",
          "des classes; une valeur d'au moins ", strong("5"), " est habituellement jugée ",
          "satisfaisante (Nagin, 2005)."),
        p(class = "text-muted", style = "font-size: 1rem;",
          if (any(weak)) paste0("Lignes surlignées : classe(s) ",
                                paste(which(weak), collapse = ", "),
                                " sous l'un de ces repères. Les observations de ces classes sont souvent confondues avec d'autres.")
          else "Toutes les classes atteignent les deux repères.")
      )
    )
  })

  # ------------------------------------------------------------------
  # Lot C : données simulées — profils générateurs et profils estimés
  # ------------------------------------------------------------------
  output$truth_profiles_ui <- renderUI({
    req(input$predictions_model, data_rv$models, data_rv$sim_info, data_rv$analysis_vars)
    model <- data_rv$models[[input$predictions_model]]
    req(model)
    K <- lca_k(model)
    K_true <- length(data_rv$sim_info$P)
    if (K != K_true) {
      return(card(card_header("Profils générateurs et profils estimés"),
        card_body(p(style = "font-size: 1rem;",
          "La comparaison des profils exige le même nombre de classes que la simulation (",
          K_true, "). Sélectionnez le modèle à ", K_true, " classes."))))
    }
    vars <- data_rv$analysis_vars
    map <- lca_align_to_truth(model, data_rv$sim_info$probs, vars)
    if (is.null(map)) return(NULL)
    item_idx <- as.integer(sub("^Y", "", vars))
    rows <- list()
    for (j in seq_along(vars)) {
      est <- model$probs[[j]]; gen <- data_rv$sim_info$probs[[item_idx[j]]]
      for (k in seq_len(K)) for (c in seq_len(min(ncol(est), ncol(gen)))) {
        rows[[length(rows) + 1L]] <- data.frame(
          Item = vars[j], Categorie = c, ClasseEst = k, ClasseGen = map[k],
          Generatrice = gen[map[k], c], Estimee = est[k, c])
      }
    }
    pr <- do.call(rbind, rows)
    mad <- mean(abs(pr$Estimee - pr$Generatrice))
    props <- data.frame(
      `Classe estimée` = paste("Classe", seq_len(K)),
      `Classe génératrice` = paste("Classe", map),
      `Proportion génératrice` = formatC(data_rv$sim_info$P[map], format = "f", digits = 3),
      `Proportion estimée` = formatC(model$P, format = "f", digits = 3),
      check.names = FALSE
    )
    tagList(
      card(
        card_header("Profils générateurs et profils estimés (données simulées)"),
        card_body(
          p(style = "font-size: 1rem;",
            "Les classes estimées sont appariées aux classes génératrices par la proximité de ",
            "leurs profils (la numérotation des classes est arbitraire)."),
          lca_html_table(props),
          plotOutput("truth_profiles_plot", height = "420px"),
          p(style = "font-size: 1rem;",
            "Écart absolu moyen entre probabilités générées et estimées : ",
            strong(formatC(mad, format = "f", digits = 3)), ". Chaque point est une probabilité ",
            "conditionnelle (item × catégorie × classe); plus les points sont proches de la ",
            "diagonale, mieux le modèle retrouve la structure qui a produit les données."),
          p(class = "text-muted", style = "font-size: 1rem;",
            "Même un modèle bien spécifié ne retrouve pas exactement les paramètres : l'écart ",
            "reflète la variabilité d'échantillonnage. Il diminue lorsque N augmente.")
        )
      )
    )
  })

  output$truth_profiles_plot <- renderPlot({
    req(input$predictions_model, data_rv$models, data_rv$sim_info, data_rv$analysis_vars)
    model <- data_rv$models[[input$predictions_model]]
    req(model, lca_k(model) == length(data_rv$sim_info$P))
    vars <- data_rv$analysis_vars
    map <- lca_align_to_truth(model, data_rv$sim_info$probs, vars)
    req(map)
    item_idx <- as.integer(sub("^Y", "", vars))
    pr <- do.call(rbind, lapply(seq_along(vars), function(j) {
      est <- model$probs[[j]]; gen <- data_rv$sim_info$probs[[item_idx[j]]]
      do.call(rbind, lapply(seq_len(lca_k(model)), function(k) {
        nc <- min(ncol(est), ncol(gen))
        data.frame(Generatrice = gen[map[k], seq_len(nc)], Estimee = est[k, seq_len(nc)],
                   Classe = paste("Classe", k))
      }))
    }))
    ggplot(pr, aes(x = Generatrice, y = Estimee, colour = Classe)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
      geom_point(size = 3, alpha = 0.8) +
      coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
      labs(x = "Probabilité utilisée pour la simulation", y = "Probabilité estimée",
           colour = "Classe estimée") +
      theme_minimal(base_size = 16) +
      theme(legend.position = "bottom")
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
          Probabilité = "1.0000"
        )
      } else {
        data.frame(
          Classe = paste("Classe", 1:length(model$P)),
          Probabilité = formatC(model$P, format = "f", digits = 4)
        )
      }
    },
    striped = TRUE,
    hover = TRUE,
    bordered = TRUE,
    align = "lr"
  )

  output$class_sizes_table <- renderTable(
    {
      req(input$model_detail_class, data_rv$models)
      model <- data_rv$models[[input$model_detail_class]]

      if (as.integer(input$model_detail_class) == 1) {
        data.frame(
          Classe = "Classe 1",
          Effectif = model$N,
          Pourcentage = "100.00"
        )
      } else if (!is.null(model$predclass)) {
        class_sizes <- table(model$predclass)
        class_pct <- prop.table(class_sizes) * 100
        data.frame(
          Classe = paste("Classe", names(class_sizes)),
          Effectif = as.vector(class_sizes),
          Pourcentage = formatC(as.vector(class_pct), format = "f", digits = 2)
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
    bordered = TRUE,
    align = "lrr"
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

    # Informations complémentaires calculées par l'application (Lot A)
    k_sel <- as.integer(input$model_detail_class)
    cat("\nInformations complémentaires:\n")
    if (k_sel > 1L) {
      cat("Entropie relative:", round(lca_entropy(model), 3), "\n")
    }
    prev <- data_rv$models[[as.character(k_sel - 1L)]]
    if (!is.null(prev)) {
      lrt <- lca_lrt_approx(model, prev)
      cat("Rapport de vraisemblance ajusté (approx. LMR) vs", k_sel - 1L, "classe(s):",
          round(lrt$lr_adj, 3), "; ddl =", lrt$df,
          "; p approx. =", lca_fmt_p(lrt$p), "\n")
    }
    sizes <- lca_modal_sizes(model)
    cat("Effectifs modaux:", paste0("C", names(sizes), " = ", sizes, collapse = ", "), "\n")
    mi <- data_rv$missing_info
    if (!is.null(mi) && mi$n_partial > 0L) {
      cat("Observations complètes (patrons, G², X²):", model$Nobs, "sur", model$N, "\n")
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
      # Graphique en barres 3D de poLCA (plot.poLCA)
      plot(data_rv$models[[input$model_detail_class]])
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
        selectInput(
          "sim_separation", "Séparation des classes :",
          choices = c(
            "Aléatoire (profils tirés au hasard)" = "random",
            "Bien séparées" = "high",
            "Moyennement séparées" = "medium",
            "Peu séparées" = "low"
          ),
          selected = "random"
        ),
        numericInput("n_covariates", "Nombre de covariables:", 0, min = 0, max = 10, step = 1),
        numericInput("pct_missing", "Pourcentage de données manquantes:", 0, min = 0, max = 50, step = 5),
        numericInput("simulation_seed", "Graine de simulation :", 20261215,
          min = 1, max = 2147483646, step = 1),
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
          ),
          selectize = FALSE,
          size = 7  # Afficher les sept jeux d'exemple sans defilement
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

  # ------------------------------------------------------------------
  # Indépendance locale (Lot A) : diagnostics calculés par l'application
  # ------------------------------------------------------------------
  local_model_note <- function(k) {
    div(
      class = "alert alert-secondary",
      style = "font-size: 1rem;",
      icon("circle-info"),
      " Modèle examiné : ", strong(paste(k, if (k == "1") "classe" else "classes")),
      ". Pour en changer, utilisez le sélecteur de l'onglet ",
      tags$em("Détails des modèles"), "."
    )
  }

  output$residual_patterns <- renderUI({
    req(input$model_detail_class, data_rv$models)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      return(p("Veuillez sélectionner un modèle valide."))
    }

    res <- tryCatch(lca_pattern_residuals(model), error = function(e) e)
    if (inherits(res, "error") || is.null(res)) {
      return(p("Impossible de calculer les résidus des patrons : ",
               if (inherits(res, "error")) conditionMessage(res) else "aucun patron complet."))
    }

    tab <- res$table
    sort_mode <- if (is.null(input$pattern_sort)) "freq" else input$pattern_sort
    tab <- if (sort_mode == "z") tab[order(-abs(tab$z)), ] else tab[order(-tab$Observe), ]
    n_show <- min(20L, nrow(tab))
    shown <- tab[seq_len(n_show), , drop = FALSE]
    flag <- abs(shown$z) > 1.96
    display <- data.frame(
      Patron = shown$Patron,
      `Observé` = shown$Observe,
      Attendu = formatC(shown$Attendu, format = "f", digits = 2),
      z = formatC(shown$z, format = "f", digits = 2),
      ` ` = ifelse(flag, "|z| > 1,96", ""),
      check.names = FALSE
    )

    mi <- data_rv$missing_info
    tagList(
      local_model_note(input$model_detail_class),
      card(
        card_header("Résidus des patrons de réponse"),
        card_body(
          p(
            "Chaque patron donne les réponses aux indicateurs dans l'ordre suivant : ",
            strong(paste(res$items, collapse = " – ")),
            " (codes 1, 2, ... des catégories). Les ", n_show, " patrons affichés sont ",
            if (sort_mode == "z") "ceux dont le résidu |z| est le plus élevé." else "les plus fréquents."
          ),
          lca_html_table(display, highlight = flag),
          tags$ul(
            style = "font-size: 1rem;",
            tags$li("Observations complètes utilisées : ", res$n_complete,
                    if (!is.null(mi) && mi$n_partial > 0L)
                      paste0(" (", mi$n_partial, " observations incomplètes ne figurent pas dans ce tableau)")),
            tags$li("Patrons observés : ", res$n_observed_patterns,
                    " sur ", format(res$n_possible_patterns, big.mark = " "), " patrons possibles"),
            tags$li("Part de la fréquence attendue couverte par les patrons observés : ",
                    round(100 * res$expected_covered / res$n_complete, 1), " %")
          ),
          if (res$expected_covered / res$n_complete < 0.5) p(
            class = "text-warning", style = "font-size: 1rem;",
            icon("triangle-exclamation"),
            " Les patrons possibles sont beaucoup plus nombreux que les observations : ",
            "la plupart des patrons ne sont jamais observés et leurs fréquences attendues ",
            "sont minuscules. Ce tableau est alors peu informatif; appuyez-vous surtout ",
            "sur les résidus bivariés."
          )
        )
      ),
      card(
        card_header("Comment lire ce diagnostic?"),
        card_body(
          p(
            "La colonne z contient les résidus standardisés (observé - attendu) / √attendu. ",
            "Une valeur absolue élevée indique qu'un patron de réponse est moins bien ",
            "reproduit par le modèle."
          ),
          p(
            strong("Repère pratique : "),
            "les patrons dont |z| dépasse 1,96 sont surlignés."
          ),
          p(
            class = "text-muted",
            "Lorsque les patrons possibles sont nombreux par rapport à l'échantillon, la plupart ",
            "ont de très petites fréquences attendues et les résidus deviennent instables. Avec de ",
            "nombreux patrons examinés, le seuil de 1,96 n'est qu'un repère descriptif. Ce ",
            "diagnostic se lit avec les résidus bivariés."
          )
        )
      )
    )
  })

  output$local_independence_bivariate <- renderUI({
    req(input$model_detail_class, data_rv$models, data_rv$analysis_data, data_rv$analysis_vars)

    model <- data_rv$models[[input$model_detail_class]]

    if (is.null(model)) {
      return(p("Veuillez sélectionner un modèle valide."))
    }

    bvr <- tryCatch(
      lca_bvr(model, data_rv$analysis_data, data_rv$analysis_vars),
      error = function(e) e
    )
    if (inherits(bvr, "error")) {
      return(p("Impossible de calculer les résidus bivariés : ", conditionMessage(bvr)))
    }
    if (is.null(bvr) || nrow(bvr) == 0L) {
      return(p("Au moins deux indicateurs sont nécessaires."))
    }

    flag <- bvr$BVR > 3.84
    n_flag <- sum(flag)
    display <- data.frame(
      Paire = bvr$Paire,
      n = bvr$n,
      `X²` = formatC(bvr$X2, format = "f", digits = 2),
      ddl = bvr$ddl,
      BVR = formatC(bvr$BVR, format = "f", digits = 2),
      `p (approx.)` = lca_fmt_p(bvr$p),
      check.names = FALSE
    )

    # Ajustement global du modèle (poLCA, observations complètes)
    global_ui <- NULL
    if (!is.null(model$Gsq) && is.finite(model$resid.df) && model$resid.df > 0) {
      p_g2 <- stats::pchisq(model$Gsq, model$resid.df, lower.tail = FALSE)
      sparse <- prod(vapply(model$probs, ncol, integer(1))) > model$Nobs / 5
      global_ui <- card(
        card_header("Ajustement global (pour mémoire)"),
        card_body(
          layout_column_wrap(
            width = 1 / 3,
            div(strong("G²"), p(round(model$Gsq, 2))),
            div(strong("ddl"), p(model$resid.df)),
            div(strong("p (khi-deux)"), p(lca_fmt_p(p_g2)))
          ),
          if (sparse) p(
            class = "text-warning",
            icon("triangle-exclamation"),
            " Le nombre de patrons possibles est grand par rapport à l'échantillon : ",
            "le tableau des patrons est clairsemé et cette valeur p n'est pas fiable. ",
            "C'est précisément pourquoi on examine les paires d'indicateurs."
          )
        )
      )
    }

    interpretation_ui <- if (n_flag == 0L) {
      p(
        "Aucune paire d'indicateurs ne dépasse le repère BVR > 3,84. ",
        strong("Lecture : "),
        "ce diagnostic ne met pas en évidence d'association résiduelle marquée ",
        "entre les indicateurs, une fois les classes prises en compte."
      )
    } else {
      tagList(
        p(
          n_flag, " paire(s) dépasse(nt) le repère BVR > 3,84 (lignes surlignées). ",
          strong("Lecture : "),
          "une association subsiste entre ces indicateurs après la prise en compte des ",
          "classes. Le modèle ne l'explique pas entièrement."
        ),
        p(
          "Pistes : ajouter une classe (si les autres critères le justifient), ",
          "vérifier si les deux indicateurs mesurent presque la même chose, ",
          "ou envisager un modèle qui autorise cette dépendance locale."
        )
      )
    }

    tagList(
      local_model_note(input$model_detail_class),
      card(
        card_header("Résidus bivariés (BVR) par paire d'indicateurs"),
        card_body(
          p(
            "Pour chaque paire, le tableau croisé observé est comparé au tableau attendu ",
            "sous le modèle. BVR = X² / ddl. Les paires sont classées de la plus forte ",
            "à la plus faible association résiduelle."
          ),
          lca_html_table(display, highlight = flag)
        )
      ),
      card(
        card_header("Interprétation"),
        card_body(
          interpretation_ui,
          p(
            class = "text-muted",
            "Le repère 3,84 correspond à la valeur critique d'un khi-deux à 1 ddl au seuil ",
            "de 5 %. Comme les paramètres sont estimés sur les mêmes données et que plusieurs ",
            "paires sont examinées, les valeurs p sont approximatives : lisez surtout le ",
            "classement des paires et l'ordre de grandeur des BVR."
          )
        )
      ),
      global_ui
    )
  })

  # Observer unifié pour mettre à jour tous les sélecteurs de modèles
  observe({
    if (length(data_rv$models) > 0) {
      model_choices <- names(data_rv$models)
      names(model_choices) <- paste("Modèle à", model_choices,
                                    ifelse(model_choices == "1", "classe", "classes"))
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
          "Ce test exige deux solutions adjacentes : ",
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
        result <- lca_lrt_approx(model1, model2)

        output$lrt_results <- renderPrint({
          cat(
            "Test du rapport de vraisemblance ajusté (approximation de type LMR)\n\n",
            classes1, " ", classe_label(classes1),
            " vs ",
            classes2, " ", classe_label(classes2),
            "\n\n",
            sep = ""
          )
          cat("Log-vraisemblances : ", round(model1$llik, 3), " vs ",
              round(model2$llik, 3), "\n", sep = "")
          cat("Rapport de vraisemblance 2(LL1 - LL0) : ", round(result$lr, 3), "\n", sep = "")
          cat("Statistique ajustée (correction de Lo-Mendell-Rubin) : ",
              round(result$lr_adj, 3), "\n", sep = "")
          cat("Paramètres ajoutés (ddl) : ", result$df, "\n", sep = "")
          cat("Valeur p approximative (khi-deux) : ", lca_fmt_p(result$p), "\n", sep = "")
        })

        output$lrt_interpretation <- renderUI({
          if (is.finite(result$p) && result$p < 0.05) {
            interpretation <- tagList(
              p(
                strong("Interprétation : "),
                "la solution à ",
                strong(paste(classes1, classe_label(classes1))),
                " semble améliorer l'ajustement par rapport ",
                "à la solution à ",
                strong(paste(classes2, classe_label(classes2))),
                " selon cette approximation."
              )
            )
          } else {
            interpretation <- tagList(
              p(
                strong("Interprétation : "),
                "cette approximation ne fournit pas suffisamment d'éléments ",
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
            div(
              class = "alert alert-warning",
              style = "font-size: 1rem;",
              strong("Pourquoi « approximatif »? "),
              "Pour comparer K et K - 1 classes, la statistique du rapport de ",
              "vraisemblance ne suit pas une loi du khi-deux : le modèle plus simple ",
              "correspond à une valeur limite des paramètres du modèle plus complexe. ",
              "Le véritable test de Lo-Mendell-Rubin utilise une autre loi de référence. ",
              "La valeur p affichée ici n'est donc qu'un ordre de grandeur. ",
              "Pour une valeur p fiable, utilisez le ", strong("BLRT"), "."
            ),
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
            "Impossible d'exécuter le test : ",
            conditionMessage(e),
            "\n",
            sep = ""
          )
        })

        output$lrt_interpretation <- renderUI(NULL)
      }
    )
  })
  # ==================================================================
  # Lot B — Covariables : analyse en trois étapes à la demande
  # ==================================================================

  output$cov_selected_info <- renderUI({
    covs <- input$covariables
    if (is.null(covs) || length(covs) == 0L) {
      div(class = "alert alert-warning", style = "font-size: 1rem;",
          "Aucune covariable sélectionnée. Choisissez-les dans la barre latérale ",
          "de l'onglet Analyse (variables numériques).")
    } else {
      p(style = "font-size: 1rem;", strong("Covariables : "), paste(covs, collapse = ", "))
    }
  })

  # Modèles disponibles : au moins deux classes; par défaut, le modèle
  # retenu dans l'onglet Interprétation.
  observe({
    req(length(data_rv$models) > 0)
    ks <- names(data_rv$models)
    ks <- ks[as.integer(ks) >= 2L]
    if (length(ks) == 0L) {
      updateSelectInput(session, "cov_model", choices = character(0))
      return()
    }
    choices <- stats::setNames(ks, paste("Modèle à", ks, "classes"))
    default <- data_rv$selected_class
    if (is.null(default) || !(default %in% ks)) default <- data_rv$bic_best_class
    if (is.null(default) || !(default %in% ks)) default <- ks[1]
    updateSelectInput(session, "cov_model", choices = choices, selected = default)
  })

  output$cov_ref_ui <- renderUI({
    req(input$cov_model)
    K <- as.integer(input$cov_model)
    selectInput("cov_ref", "Classe de référence :",
                choices = stats::setNames(seq_len(K), paste("Classe", seq_len(K))),
                selected = 1)
  })

  observeEvent(input$run_covariates, {
    covs <- input$covariables
    if (is.null(covs) || length(covs) == 0L) {
      showNotification("Sélectionnez au moins une covariable (onglet Analyse).", type = "error")
      return()
    }
    req(input$cov_model, data_rv$analysis_data, data_rv$analysis_vars)
    if (!requireNamespace("tseLCA", quietly = TRUE)) {
      showNotification("Le package tseLCA n'est pas installé sur ce serveur.", type = "error")
      return()
    }
    model <- data_rv$models[[input$cov_model]]
    req(model)
    K <- lca_k(model)
    vars <- data_rv$analysis_vars
    se_type <- input$cov_se_type

    tse_data <- data_rv$analysis_data[, c(vars, covs), drop = FALSE]
    for (v in vars) {
      x <- tse_data[[v]]
      tse_data[[v]] <- if (is.factor(x)) as.integer(as.character(x)) - 1L else as.integer(x) - 1L
    }
    for (v in covs) tse_data[[v]] <- as.numeric(tse_data[[v]])

    args <- list(
      data = tse_data, Y.names = vars, n_classes = K, Zp.names = covs,
      use.two.step = TRUE, use.modal.assignment = FALSE,
      use.simple.cov = identical(se_type, "simple"),
      incomplete = anyNA(tse_data[, vars, drop = FALSE]),
      rebase = "C1", verbose = FALSE
    )
    # Étape 1 lancée à partir de la classification poLCA choisie, si la
    # version installée de tseLCA le permet.
    if ("startval" %in% names(formals(tseLCA::three_step))) {
      args$startval <- as.integer(model$predclass)
    }

    warns <- character(0)
    fit <- withProgress(message = "Analyse en trois étapes...", value = 0.3, {
      tryCatch(
        withCallingHandlers(
          do.call(tseLCA::three_step, args),
          warning = function(w) {
            warns <<- c(warns, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) e
      )
    })

    if (inherits(fit, "error")) {
      data_rv$three_step_model <- NULL
      data_rv$three_step_class_map <- NULL
      data_rv$three_step_info <- NULL
      showNotification(paste("Erreur lors de l'analyse en trois étapes :", conditionMessage(fit)),
                       type = "error", duration = NULL)
      return()
    }

    match <- tryCatch(
      lca_match_tse(fit$measurement_model$fit0$mPhi, model, vars),
      error = function(e) e
    )
    if (inherits(match, "error")) {
      showNotification(paste("Impossible d'apparier les classes :", conditionMessage(match)),
                       type = "error", duration = NULL)
      return()
    }

    data_rv$three_step_model <- fit
    data_rv$three_step_class_map <- match$map
    data_rv$three_step_info <- list(
      k = input$cov_model, covariates = covs, se_type = se_type,
      warnings = unique(warns[!grepl("deprecated", warns, ignore.case = TRUE)]),
      max_diff = match$max_diff,
      startval = !is.null(args$startval),
      n_used = sum(stats::complete.cases(tse_data[, covs, drop = FALSE]))
    )
    showNotification("Analyse en trois étapes terminée.", type = "message")
  })

  # Coefficients exprimés par rapport à la classe de référence choisie
  cov_contrasts <- reactive({
    req(data_rv$three_step_model, data_rv$three_step_class_map, data_rv$three_step_info)
    fit <- data_rv$three_step_model
    info <- data_rv$three_step_info
    K <- as.integer(info$k)
    ref <- as.integer(if (is.null(input$cov_ref)) 1L else input$cov_ref)
    if (is.na(ref) || ref > K) ref <- 1L
    lca_cov_contrasts(fit$three_step, fit$three_step_vcov,
                      data_rv$three_step_class_map, ref, info$covariates)
  })

  output$r3step_results <- renderUI({
    req(data_rv$three_step_info)
    info <- data_rv$three_step_info
    if (!identical(info$k, input$cov_model)) {
      return(div(class = "alert alert-secondary", style = "font-size: 1rem;",
                 "Le modèle sélectionné a changé : cliquez sur ",
                 strong("Estimer les effets des covariables"), "."))
    }
    fit <- data_rv$three_step_model
    res <- cov_contrasts()
    ref <- as.integer(input$cov_ref)

    display <- data.frame(
      Comparaison = res$Comparaison,
      Paramètre = res$Parametre,
      b = formatC(res$b, format = "f", digits = 3),
      ES = formatC(res$ES, format = "f", digits = 3),
      z = formatC(res$z, format = "f", digits = 2),
      p = lca_fmt_p(res$p),
      `Rapport de cotes` = ifelse(res$Parametre == "Constante", "—",
                                  formatC(res$RC, format = "f", digits = 2)),
      `IC 95 %` = ifelse(res$Parametre == "Constante", "—",
                         paste0("[", formatC(res$RC_inf, format = "f", digits = 2), " ; ",
                                formatC(res$RC_sup, format = "f", digits = 2), "]")),
      check.names = FALSE
    )
    flag <- res$Parametre != "Constante" & res$p < 0.05

    effects <- res[res$Parametre != "Constante" & res$p < 0.05, ]
    sentences <- if (nrow(effects) == 0L) {
      p("Aucune covariable n'est associée de façon statistiquement significative (5 %) ",
        "à l'appartenance à une classe plutôt qu'à la classe de référence.")
    } else {
      tags$ul(lapply(seq_len(nrow(effects)), function(i) {
        e <- effects[i, ]
        tags$li(
          "Une augmentation d'une unité de ", strong(e$Parametre),
          " multiplie par ",
          strong(formatC(e$RC, format = "f", digits = 2)),
          " la cote d'appartenir à la classe ", e$Cible,
          " plutôt qu'à la classe ", ref,
          if (e$RC < 1) " (la cote diminue)." else " (la cote augmente)."
        )
      }))
    }

    se_label <- if (identical(info$se_type, "simple")) {
      "robustes simples (sans correction de l'étape 1)"
    } else "corrigées pour l'incertitude de l'étape 1"

    tagList(
      card(
        card_header(paste0("Effets des covariables — modèle à ", info$k,
                           " classes, référence : classe ", ref)),
        card_body(
          tags$ul(
            style = "font-size: 1rem;",
            tags$li("Observations utilisées à l'étape 3 : ",
                    if (length(fit$nobs) == 1L) fit$nobs else info$n_used,
                    " (les observations sans valeur pour une covariable sont exclues)"),
            tags$li("Estimateur : ", fit$estimator, "; erreurs standard ", se_label),
            if (!is.null(fit$entropy.R2))
              tags$li("R² d'entropie (ajusté pour les covariables) : ",
                      formatC(fit$entropy.R2, format = "f", digits = 3)),
            tags$li("Concordance des classes poLCA et tseLCA : écart maximal entre profils = ",
                    formatC(info$max_diff, format = "f", digits = 3),
                    if (info$max_diff > 0.05) " (écart notable : les deux estimations ne sont pas identiques)")
          ),
          lca_html_table(display, highlight = flag),
          p(class = "text-muted", style = "font-size: 1rem;",
            "b : coefficient du logit multinomial (log du rapport de cotes). ",
            "Rapport de cotes = exp(b) : effet multiplicatif d'une augmentation d'une unité ",
            "de la covariable sur la cote d'appartenir à la classe cible plutôt qu'à la ",
            "classe de référence. Lignes surlignées : p < 0,05.")
        )
      ),
      card(
        card_header("Lecture des résultats"),
        card_body(
          style = "font-size: 1rem;",
          sentences,
          p(class = "text-muted",
            "Une association entre une covariable et l'appartenance aux classes ne démontre ",
            "pas un effet causal. Changer la classe de référence ne change pas le modèle : ",
            "seules les comparaisons affichées changent.")
        )
      ),
      if (length(info$warnings)) div(
        class = "alert alert-warning", style = "font-size: 1rem;",
        strong("Avertissements de tseLCA : "),
        tags$ul(lapply(info$warnings, tags$li))
      )
    )
  })

  # Probabilités d'appartenance prédites selon une covariable
  output$cov_plot_ui <- renderUI({
    req(data_rv$three_step_info, identical(data_rv$three_step_info$k, input$cov_model))
    covs <- data_rv$three_step_info$covariates
    card(
      card_header("Probabilités d'appartenance prédites selon une covariable"),
      card_body(
        selectInput("cov_plot_var", "Covariable :", choices = covs, selected = covs[1]),
        plotOutput("cov_prob_plot", height = "420px"),
        p(class = "text-muted", style = "font-size: 1rem;",
          "Courbes calculées à partir des coefficients de l'étape 3, les autres ",
          "covariables étant fixées à leur moyenne. L'axe horizontal couvre les ",
          "valeurs observées (du 5e au 95e centile).")
      )
    )
  })

  output$cov_prob_plot <- renderPlot({
    req(data_rv$three_step_info, input$cov_plot_var)
    info <- data_rv$three_step_info
    res <- cov_contrasts()
    K <- as.integer(info$k)
    ref <- as.integer(input$cov_ref)
    rows <- unique(res$Parametre)
    G <- lca_cov_G(res, K, ref, rows)
    cd <- data_rv$analysis_data[, info$covariates, drop = FALSE]
    xv <- cd[[input$cov_plot_var]]
    rng <- stats::quantile(xv, c(0.05, 0.95), na.rm = TRUE)
    grid <- seq(rng[1], rng[2], length.out = 100)
    Z <- matrix(colMeans(cd, na.rm = TRUE), nrow = length(grid), ncol = length(info$covariates),
                byrow = TRUE, dimnames = list(NULL, info$covariates))
    Z[, input$cov_plot_var] <- grid
    Zfull <- cbind(Constante = 1, Z)[, rows, drop = FALSE]
    pr <- lca_softmax_probs(Zfull, G)
    df <- data.frame(x = rep(grid, K), Probabilite = as.vector(pr),
                     Classe = factor(rep(paste("Classe", seq_len(K)), each = length(grid))))
    ggplot(df, aes(x = x, y = Probabilite, colour = Classe)) +
      geom_line(linewidth = 1.4) +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
      labs(x = input$cov_plot_var, y = "Probabilité d'appartenance prédite", colour = NULL) +
      theme_minimal(base_size = 16) +
      theme(legend.position = "bottom")
  })

  # Comparaison avec l'approche naïve
  output$cov_naive_ui <- renderUI({
    req(data_rv$three_step_info, isTRUE(input$cov_naive),
        identical(data_rv$three_step_info$k, input$cov_model))
    info <- data_rv$three_step_info
    model <- data_rv$models[[info$k]]
    ref <- as.integer(input$cov_ref)
    naive <- tryCatch(
      lca_naive_multinom(model$predclass,
                         data_rv$analysis_data[, info$covariates, drop = FALSE], ref),
      error = function(e) e)
    if (inherits(naive, "error")) {
      return(p("Approche naïve impossible : ", conditionMessage(naive)))
    }
    res <- cov_contrasts()
    m <- merge(res[res$Parametre != "Constante", c("Cible", "Comparaison", "Parametre", "b", "ES")],
               naive, by = c("Cible", "Parametre"))
    if (nrow(m) == 0L) return(NULL)
    m <- m[order(m$Cible, m$Parametre), ]
    display <- data.frame(
      Comparaison = m$Comparaison, Covariable = m$Parametre,
      `b (trois étapes)` = formatC(m$b, format = "f", digits = 3),
      `b (naïf)` = formatC(m$b_naif, format = "f", digits = 3),
      `ES (trois étapes)` = formatC(m$ES, format = "f", digits = 3),
      `ES (naïf)` = formatC(m$ES_naif, format = "f", digits = 3),
      check.names = FALSE
    )
    card(
      card_header("Comparaison avec l'approche naïve"),
      card_body(
        lca_html_table(display),
        p(style = "font-size: 1rem;",
          "L'approche naïve assigne chaque observation à sa classe modale, puis traite ",
          "cette classe comme si elle était observée sans erreur. Les erreurs de ",
          "classification diluent alors les associations : les coefficients naïfs sont ",
          "généralement ", strong("plus proches de zéro"), " et leurs erreurs standard ",
          "trop optimistes. L'écart est d'autant plus grand que l'entropie est faible."),
        p(class = "text-muted", style = "font-size: 1rem;",
          "Entropie relative du modèle : ", formatC(lca_entropy(model), format = "f", digits = 3), ".")
      )
    )
  })

  # Données simulées : effets véritables des covariables
  output$cov_truth_ui <- renderUI({
    req(data_rv$three_step_info, data_rv$sim_info$b,
        identical(data_rv$three_step_info$k, input$cov_model))
    info <- data_rv$three_step_info
    b_true <- data_rv$sim_info$b
    K_true <- length(data_rv$sim_info$P)
    K <- as.integer(info$k)
    if (K != K_true) {
      return(card(card_header("Comparaison avec les effets véritables"),
                  card_body(p(style = "font-size: 1rem;",
                    "Les données ont été simulées avec ", K_true, " classes; le modèle examiné en ",
                    "comporte ", K, ". Les effets véritables ne peuvent pas être comparés classe à classe."))))
    }
    model <- data_rv$models[[info$k]]
    rows_used <- data_rv$analysis_rows
    true_cl <- as.integer(gsub("Classe", "", as.character(data_rv$data$true_class[rows_used])))
    agree <- as.matrix(table(factor(model$predclass, levels = seq_len(K)),
                             factor(true_cl, levels = seq_len(K))))
    est_to_true <- lca_solve_assignment(-agree)        # classe estimée -> classe génératrice
    rn <- c("Constante", paste0("X", seq_len(nrow(b_true) - 1L)))
    Gtrue <- cbind(0, b_true); rownames(Gtrue) <- rn   # colonnes : classes génératrices
    ref <- as.integer(input$cov_ref)
    res <- cov_contrasts()
    res <- res[res$Parametre %in% intersect(rn[-1], info$covariates), ]
    if (nrow(res) == 0L) return(NULL)
    res$vrai <- mapply(function(k, v) Gtrue[v, est_to_true[k]] - Gtrue[v, est_to_true[ref]],
                       res$Cible, res$Parametre)
    display <- data.frame(
      Comparaison = res$Comparaison, Covariable = res$Parametre,
      `Effet véritable` = formatC(res$vrai, format = "f", digits = 2),
      `Estimation (trois étapes)` = formatC(res$b, format = "f", digits = 3),
      `IC 95 % de b` = paste0("[", formatC(res$b - 1.96 * res$ES, format = "f", digits = 2), " ; ",
                             formatC(res$b + 1.96 * res$ES, format = "f", digits = 2), "]"),
      check.names = FALSE
    )
    covered <- abs(res$b - res$vrai) <= 1.96 * res$ES
    omitted <- setdiff(rn[-1], info$covariates)
    card(
      card_header("Comparaison avec les effets véritables (données simulées)"),
      card_body(
        lca_html_table(display, highlight = !covered),
        p(style = "font-size: 1rem;",
          sum(covered), " intervalle(s) de confiance sur ", length(covered),
          " contiennent l'effet véritable (lignes surlignées : non couvert). Les classes ",
          "estimées ont été appariées aux classes génératrices."),
        if (length(omitted)) p(class = "text-warning", style = "font-size: 1rem;",
          "Covariable(s) de la simulation non incluse(s) : ", paste(omitted, collapse = ", "),
          ". Les effets estimés peuvent alors différer des effets véritables.")
      )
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
    req(data_rv$LCA_result, data_rv$analysis_data, data_rv$analysis_vars)
    req(input$blrt_min_class, input$blrt_max_class, input$n_bootstrap)

    min_class <- as.integer(input$blrt_min_class)
    max_class <- as.integer(input$blrt_max_class)
    n_reps <- as.integer(input$n_bootstrap)
    n_boot_starts <- as.integer(if (is.null(input$blrt_starts)) 3L else input$blrt_starts)
    stop_first <- isTRUE(input$blrt_stop_first)
    fitted_k <- as.integer(names(data_rv$models))
    if (is.na(min_class) || is.na(max_class) || min_class < 1L ||
        min_class >= max_class || !all(min_class:max_class %in% fitted_k) ||
        !is.finite(n_reps) || n_reps < 1L || !is.finite(n_boot_starts) || n_boot_starts < 1L) {
      showNotification(
        paste("Plage de classes ou réglages BLRT invalides. Les deux bornes doivent",
              "correspondre à des solutions estimées (1 à", max(fitted_k), "classes)."),
        type = "error")
      return(NULL)
    }

    # Capture isolée des modèles déjà estimés (ceux que l'étudiant·e
    # consulte) et des données analysées. Le BLRT ne réestime pas les
    # solutions observées : il simule sous chaque modèle à K classes.
    models_snapshot <- lapply(
      data_rv$models[as.character(min_class:max_class)],
      function(m) list(P = m$P, probs = m$probs, llik = m$llik, npar = m$npar)
    )
    data_snapshot <- data_rv$analysis_data
    vars_snapshot <- data_rv$analysis_vars
    iterations_snapshot <- as.integer(input$max_iter)
    seed_snapshot <- as.integer(input$analysis_seed)
    progress_file <- tempfile("blrt_", fileext = ".txt")

    # Un deuxième BLRT remplace le premier et ne doit jamais afficher
    # une réponse issue d'une ancienne analyse.
    blrt_job_id <<- blrt_job_id + 1L
    job_id <- blrt_job_id
    if (!is.null(blrt_process)) {
      try(if (blrt_process$is_alive()) blrt_process$kill(), silent = TRUE)
      blrt_process <<- NULL
    }
    output$blrt_interpretation <- renderUI(NULL)
    output$blrt_results <- renderPrint({
      cat("BLRT en cours :", min_class, "à", max_class, "classes;",
          n_reps, "réplications bootstrap;", n_boot_starts, "départ(s) par réplication.\n")
    })

    process <- tryCatch(
      callr::r_bg(
        function(worker, ...) worker(...),
        args = list(
          worker = lca_blrt_worker,
          models = models_snapshot, data = data_snapshot, vars = vars_snapshot,
          comparisons = min_class:(max_class - 1L), B = n_reps,
          nrep_boot = n_boot_starts, maxiter = iterations_snapshot,
          seed = seed_snapshot, stop_first = stop_first, alpha = 0.05,
          progress_file = progress_file
        )
      ),
      error = function(e) e
    )
    if (inherits(process, "error")) {
      output$blrt_status <- renderUI(NULL)
      output$blrt_results <- renderPrint({
        cat("Impossible de démarrer le BLRT :", conditionMessage(process), "\n")
      })
      return(NULL)
    }
    blrt_process <<- process

    local({
      worker <- process
      token <- job_id
      started <- Sys.time()
      watcher <- observe({
        if (token != blrt_job_id) {
          watcher$destroy()
          return(invisible(NULL))
        }
        if (worker$is_alive()) {
          prog <- if (file.exists(progress_file)) {
            tryCatch(suppressWarnings(readLines(progress_file, warn = FALSE)),
                     error = function(e) character(0))
          } else character(0)
          detail <- if (length(prog) == 1L) {
            v <- as.integer(strsplit(prog, "|", fixed = TRUE)[[1]])
            sprintf("Comparaison %d contre %d classes : réplication %d sur %d.", v[1], v[2], v[3], v[4])
          } else "Démarrage..."
          elapsed <- round(as.numeric(difftime(Sys.time(), started, units = "secs")))
          output$blrt_status <- renderUI({
            div(class = "d-flex align-items-center gap-2 my-3",
                div(class = "spinner-border", role = "status",
                    tags$span(class = "visually-hidden", "Calcul en cours")),
                div(strong("BLRT en cours..."), br(),
                    span(detail), br(),
                    span(class = "text-muted", paste("Temps écoulé :", elapsed, "s"))))
          })
          invalidateLater(1000, session)
          return(invisible(NULL))
        }
        result <- tryCatch(worker$get_result(), error = function(e) e)
        watcher$destroy()
        try(unlink(progress_file), silent = TRUE)
        if (token != blrt_job_id) return(invisible(NULL))
        blrt_process <<- NULL
        output$blrt_status <- renderUI(NULL)
        if (inherits(result, "error")) {
          error_text <- conditionMessage(result)
          output$blrt_results <- renderPrint({
            cat("Échec du calcul BLRT :", error_text, "\n")
          })
          output$blrt_interpretation <- renderUI(NULL)
        } else {
          res <- result
          output$blrt_results <- renderPrint({
            cat("Test du rapport de vraisemblance par bootstrap paramétrique (BLRT)\n")
            cat("Réplications :", n_reps, "| départs par réplication :", n_boot_starts, "\n\n")
            display <- data.frame(
              Comparaison = paste(res$H1, "vs", res$H0),
              LR = round(res$LR, 2),
              `Param.` = res$Parametres,
              `Moy. boot` = round(res$Moyenne_boot, 2),
              `ET boot` = round(res$ET_boot, 2),
              `Répl. valides` = res$B_valides,
              p = ifelse(res$N_depasse == 0L,
                         paste0("< ", formatC(1 / res$B_valides, format = "f", digits = 3)),
                         lca_fmt_p(res$p, 3)),
              check.names = FALSE
            )
            print(display, row.names = FALSE)
            if (any(res$N_depasse == 0L)) {
              cat("\n« < 1/B » : aucune réplication n'a atteint le LR observé. Avec B réplications,",
                  "la valeur p ne peut pas être estimée plus finement que 1/B.\n")
            }
            if (any(res$LR_negatifs > 0)) {
              cat("\nRéplications où le modèle à K + 1 classes ajuste moins bien que celui à K",
                  "classes (maximum local probable) :",
                  paste0(res$LR_negatifs, collapse = ", "),
                  "\nAugmentez le nombre de départs par réplication.\n")
            }
          })
          output$blrt_interpretation <- renderUI({
            nonsig <- which(res$p >= 0.05)
            conclusion <- if (length(nonsig) == 0L) {
              p(strong("Lecture : "), "chaque comparaison examinée appuie l'ajout d'une classe ",
                "(p < 0,05) jusqu'à ", res$H1[nrow(res)], " classes. Élargissez la plage pour ",
                "savoir où l'amélioration cesse d'être appuyée.")
            } else {
              r <- nonsig[1]
              p(strong("Lecture : "), "la première comparaison non significative est ",
                res$H1[r], " contre ", res$H0[r], " classes (p = ", lca_fmt_p(res$p[r], 3), "). ",
                "Selon le BLRT, la solution à ", strong(paste(res$H0[r], if (res$H0[r] == 1) "classe" else "classes")),
                " suffit.")
            }
            tagList(
              conclusion,
              p("Pour chaque comparaison, des données sont simulées sous le modèle à K classes, ",
                "puis les modèles à K et K + 1 classes y sont réestimés. La valeur p est la ",
                "proportion de réplications dont le rapport de vraisemblance atteint ou dépasse ",
                "celui des données observées."),
              if (stop_first) p(class = "text-muted",
                "Le calcul s'arrête à la première comparaison non significative : les ",
                "comparaisons suivantes ne sont pas calculées."),
              p(strong("À retenir : "),
                "interprétez le BLRT avec le BIC, la classification et le sens des classes.")
            )
          })
        }
      })
    })
  })

  # Tableau de comparaison des solutions (Lot A : calculé par l'application)
  output$anova_results <- renderUI({
    req(data_rv$LCA_result, data_rv$models)

    if (length(data_rv$models) <= 1) {
      return(p("Au moins deux modèles sont nécessaires pour comparer les solutions."))
    }

    tab <- tryCatch(lca_compare_table(data_rv$models), error = function(e) e)
    if (inherits(tab, "error")) {
      return(p("Impossible d'effectuer la comparaison des solutions : ", conditionMessage(tab)))
    }

    display <- data.frame(
      Classes = tab$Classes,
      `Param.` = tab$Parametres,
      ddl = tab$ddl,
      LL = formatC(tab$LL, format = "f", digits = 2),
      AIC = formatC(tab$AIC, format = "f", digits = 2),
      BIC = formatC(tab$BIC, format = "f", digits = 2),
      Entropie = ifelse(is.na(tab$Entropie), "—", formatC(tab$Entropie, format = "f", digits = 3)),
      `LR ajusté` = ifelse(is.na(tab$LR_ajuste), "—", formatC(tab$LR_ajuste, format = "f", digits = 2)),
      `p approx.` = lca_fmt_p(tab$p_approx),
      `Tailles modales` = tab$Tailles,
      check.names = FALSE
    )
    best <- tab$Classes == suppressWarnings(as.integer(data_rv$bic_best_class))

    tagList(
      lca_html_table(display, highlight = best),
      p(
        class = "text-muted",
        style = "font-size: 1rem;",
        "Ligne surlignée : solution retenue par le BIC. ",
        "LR ajusté et p approx. comparent chaque solution à celle qui comporte une classe ",
        "de moins (approximation de type LMR; voir l'onglet ", tags$em("Test LMR (approché)"),
        "). Les tailles modales sont les pourcentages d'observations assignées à chaque ",
        "classe selon leur probabilité postérieure maximale."
      )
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
        "Une petite p-value (approximative) indique que l'ajout d'une classe est appuyé ",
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
