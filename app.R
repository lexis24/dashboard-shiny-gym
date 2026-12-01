library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)
library(readr)
library(DT)
library(shinythemes)
library(shinyjs)
library(rsconnect)
library(htmltools)  
library(reticulate) 
library(vroom)


# Importation des données
base <- read_csv("gym_members_exercise_tracking.csv")

base <- base %>%
  mutate(Age_rec = case_when(
    Age >= 18 & Age <= 28 ~ "[18-29[",
    Age >= 29 & Age <= 39 ~ "[29-40[",
    Age >= 40 ~ "[40 et +[",
    TRUE ~ NA_character_
  ))
base <- base %>%
  mutate(Experience_Level_rec = case_when(
    Experience_Level == 1 ~ "Beginner",
    Experience_Level == 2 ~ "Intermediate",
    Experience_Level == 3 ~ "Expert",
  ))

base$Workout_Type=as.factor(base$Workout_Type)
base$Gender=as.factor(base$Gender)

base <- base|>
  mutate(BMI_class = case_when(
    BMI < 18.5 ~ "Insuffisance pondérale (< 18.5)",
    BMI >= 18.5 & BMI <=24.99 ~ "Corpulence normale (18.50 – 24.99)",
    BMI >= 25.00 & BMI <= 29.99 ~ "Surpoids (25.00 - 29.99)",
    BMI >= 30 ~ "Obésité (≥ 30.00)"
  ))

# Calcul des proportions
gender_distribution <- base %>%
  group_by(Gender) %>%
  summarise(Count = n()) %>%
  mutate(Percentage = round(100 * Count / sum(Count), 1)) %>%
  arrange(desc(Percentage)) 

# Calcul des positions pour les étiquettes
gender_distribution <- gender_distribution %>%
  mutate(ypos = cumsum(Percentage) - (Percentage / 2))



## Calcul des proportions des sportifs selon le niveau d'experience

experience_distribution <- base %>%
  group_by(Experience_Level_rec) %>%
  summarise(Count = n()) %>%
  mutate(Percentage1 = round(100 * Count / sum(Count), 1)) 



#Matrice de correlation

#Sélection des colonnes numériques
vars <- base %>%
  select(Age, `Weight (kg)`, `Height (m)`, Max_BPM, Avg_BPM, Resting_BPM)

#Calcul de la matrice de corrélation
cor_matrix <- cor(vars, use = "complete.obs")



# Interface utilisateur ---------------------------------------------------


ui <- dashboardPage(
  dashboardHeader(title = "Dashboard Gym"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Accueil", tabName = "home", icon = icon("dashboard")),
      menuItem("Graphiques interactifs", tabName = "graphs", icon = icon("chart-bar")),
      menuItem("Graphiques statiques", tabName = "graphs2", icon = icon("chart-pie")),
      menuItem("Table des données", tabName = "table", icon = icon("table")),
      menuItem("Construction de graphiques", tabName = "custom_graphs", icon = icon("paint-brush")),
      menuItem("Paramètres", tabName = "settings", icon = icon("cogs"))
      
    )
  ),
  
  
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .animated-title {
          font-size: 30px;
          font-weight: bold;
          color: orange;
          animation: pulse 2s infinite;
          text-align: center;
          margin-top: 20px;
        }
        @keyframes scroll {
          0% { transform: translateX(100%); }
          100% { transform: translateX(-100%); }
        }
      "))
    ),
    useShinyjs(),
    tags$style(HTML("
  /* Style général pour le mode sombre */
  body.skin-black {
    background-color: #2b2b2b;
    color: white;
  }
  .skin-black .main-header .logo {
    background-color: #222d32;
    color: white;
  }
  .skin-black .main-header .navbar {
    background-color: #222d32;
  }
  .skin-black .main-sidebar {
    background-color: #222d32;
  }
  .skin-black .sidebar-menu > li > a {
    color: white;
  }
  .skin-black .sidebar-menu > li.active > a {
    background-color: #444;
  }
  .skin-black .box {
    background-color: #000; /* Couleur de fond noire */
    border: 1px solid #000; /* Bordure noire */
}

  }
  .skin-black .box-header {
    background-color: #555;
  }
  .skin-black .value-box {
    background-color: #000; /* Couleur de fond noire */
    border: 1px solid #000; /* Bordure noire */
  }
  .ma-div {
    background-color: black; /* Définit le fond en noir */
    color: white; /* Texte en blanc pour le contraste */
    padding: 20px; /* Optionnel : ajoute de l'espace à l'intérieur de la div */
}

  .skin-black .content-wrapper {
    background-color: #2b2b2b;
  }

  /* Style des tables */
  .skin-black .dataTables_wrapper .dataTables_paginate .paginate_button {
    color: white;
    background-color: #444;
    border: 1px solid #666;
  }
  .skin-black .dataTables_wrapper .dataTables_info {
    color: white;
  }
  .skin-black .dataTables_wrapper .dataTables_length select {
    background-color: #444;
    color: white;
    border: 1px solid #666;
  }
  
  /* Assurez-vous que le texte dans les boîtes soit aussi visible */
  .skin-black .box-body {
    color: white;
  }

  /* Pour les graphiques */
  .plotly .main {
    color: white !important;
  }
  .skin-black .shiny-input-container .form-control {
    background-color: #444;
    color: white;
    border: 1px solid #666;
  }
  
  .skin-black .btn {
    background-color: #555;
    color: white;
    border: 1px solid #666;
  }
  
  .skin-black .btn:hover {
    background-color: #666;
    color: white;
  }
  
  /* Style spécifique pour les tables */
  .skin-black .dataTables_wrapper {
    background-color: #333;
    color: white;
  }
  .skin-black .dataTables_wrapper table {
    background-color: #444;
    color: white;
    border-collapse: collapse;
  }
  .skin-black .dataTables_wrapper table th, .skin-black .dataTables_wrapper table td {
    padding: 8px;
    border: 1px solid #666;
  }
  .skin-black .dataTables_wrapper table th {
    background-color: #555;
    color: white;
  }
  .skin-black .dataTables_wrapper table td {
    background-color: #444;
  }

  /* Style des titres */
  h1, h2, h3, h4, h5, h6 {
    color: white;
  }

  /* Titres spécifiques */
  .skin-black .box-header h3 {
    color: white;
  }

  /* Titres dans la sidebar */
  .skin-black .sidebar-menu .active a {
    color: white;
  }
  /* Styles généraux pour le mode sombre */
  .skin-black .content-div {
  background-color: #333; /* Fond sombre */
  color: white; /* Texte blanc */
  padding: 20px;
  border-radius: 10px;
  }
  .skin-black .content-div h3 {
  color: #ff6600; /* Couleur orange pour le titre */
  }
  /* Couleur de fond si non en mode sombre */
  .content-div {
  background-color: #f9f9f9; /* Fond clair par défaut */
  color: black; /* Texte noir par défaut */
      }
")),
    tabItems(
      
      # Page d'accueil
      tabItem(
        tabName = "home",
        fluidRow(
          column(
            width = 12,
            tags$div(
              class = "animated-title",
              style = "overflow: hidden; white-space: nowrap; width: 95%;",
              tags$span(
                style = "display: inline-block; animation: scroll 15s linear infinite; padding-left: 50%;",
                "Bienvenue sur le tableau de bord des performances en salle de gym"
              )
            )
          )
        ),
        fluidRow(
          column(
            width = 12, 
            HTML("<div class='content-div'>
           <p style='font-size: 16px; font-family: Arial, sans-serif;'>
  Vous trouverez ici un ensemble de données fournissant un aperçu détaillé sur les routines d’exercice et des mesures de condition physique des membres de la salle de sport. Vous y trouverez également des indicateurs clés de performance, notamment la fréquence cardiaque, les calories brûlées, la durée des entraînements, ainsi que des graphiques interactifs pour une analyse approfondie.
</p>
<p style='font-size: 16px; font-family: Arial, sans-serif;'>
  Naviguez dans les différentes sections pour explorer les informations disponibles et obtenir des insights précieux sur les activités des membres.
</p>
         </div>")
          )
        ),
        fluidRow(
          valueBoxOutput("total_members",),
          valueBoxOutput("best_workout"),
          valueBoxOutput("total_sessions")),
        fluidRow(
          valueBoxOutput("max_calories_burned"),
          valueBoxOutput("min_calories_burned")),
        valueBoxOutput("max_duration"),
        fluidRow(
          valueBoxOutput("min_duration"),
          valueBoxOutput("max_weight"),
          valueBoxOutput("min_weight")
        ),
        
        fluidRow(
          box(
            title = "Durée des sessions par niveau d'expérience",
            width = 13,
            solidHeader = TRUE,
            collapsible = TRUE,
            status = "success",
            plotlyOutput("home_experience_duration"),
            actionButton("interpret_graphs", "Afficher l'interprétation"),
            uiOutput("ac_interpretation")
          )
        ),
        
        
        # Personnalisation de l'onglet Afficher l'interprétation  
        dashboardBody(
          tags$head(
            tags$style(HTML("
      #interpret_graphs {
        background-color: #4CAF50; /* Couleur de fond */
        color: white;             /* Couleur du texte */
        border: none;             /* Supprime la bordure */
        padding: 10px 20px;       /* Taille du bouton */
        font-size: 18px;          /* Taille du texte */
        cursor: pointer;          /* Curseur au survol */
        border-radius: 5px;       /* Coins arrondis */
      }
      #interpret_graphs:hover {
        background-color: #45a049; /* Couleur au survol */
      }
    "))
          ),
          
        )
      ),
      
      # Page des graphiques interactifs
      tabItem(tabName = "graphs",
              fluidRow(
                box(
                  title = "Graphiques interactifs",
                  status = "primary",
                  width = 12,
                  selectInput(
                    "graphs", "Choisissez un graphique :", 
                    choices = c(
                      "Calories vs Durée de session" = "calories_duration",
                      "Matrice de correlation" = "Matrice",
                      "Répartition des calories brulées selon la tranche d’âge" = "Rep_cal",
                      "Calories brulées en fonction de la consommation d’eau par niveau d’expérience" = "Cal_bru",
                      "Consommation en eau selon le type d’activité" = "Con_eau"
                      
                    )
                  ),
                  uiOutput("age_group_ui"),
                  plotlyOutput("main_plot"),
                  actionButton("interpret_graphs", "Afficher l'interprétation du graphique")
                )
              ),
              fluidRow(
                uiOutput("graph_interpretation")
              )
      ),
      
      # Page des graphiques statiques
      tabItem(tabName = "graphs2",
              fluidRow(
                box(
                  title = "Graphiques statiques",
                  status = "primary",
                  width = 12,
                  selectInput(
                    "graphs_static", "Choisissez un graphique :", 
                    choices = c(
                      "Répartition par sexe" = "gender",
                      "Répartition des sportifs selon le niveau d'expérience" = "experience",
                      "Répartition des types d'entrainement par sexe" = "type_entrai", 
                      "Evolution de la taille en fonction du poids" = "taille",
                      "Pourcentage moyen de graisse par sexe" = "graisse",
                      "Distribution des calories brûlées par type d'entraînement" = "cal",
                      "Frequence cardiaque moyenne par âge et par sexe" = "Frequence"
                    )
                  ),
                  plotOutput("main_plot2"),
                  actionButton("interpret_static", "Afficher l'interprétation du graphique")
                )
              ),
              fluidRow(
                uiOutput("static_interpretation")
              )
      ),
      
      # Page des données
      tabItem(tabName = "table",
              fluidRow(
                box(
                  title = "Table des données",
                  width = 12,
                  status = "primary",
                  DTOutput("data_table")
                )
              )
      ),
      # Construction de graphiques
      tabItem(tabName = "custom_graphs",
              fluidRow(
                box(
                  title = "Options de personnalisation",
                  width = 4,
                  solidHeader = TRUE,
                  status = "primary",
                  selectInput("x_var", "Variable X :", choices = NULL),
                  selectInput("y_var", "Variable Y :", choices = NULL),
                  selectInput("color_var", "Variable de couleur :", choices = NULL),
                  selectInput("plot_type", "Type de graphique :", 
                              choices = c("Nuage de points" = "scatter",
                                          "Graphique en barres" = "bar",
                                          "Graphique en lignes" = "line",
                                          "Boxplot" = "boxplot",
                                          "Histogramme" = "histogram",
                                          "Heatmap" = "heatmap"
                              )),
                  selectInput("color_palette", "Palette de couleurs :", 
                              choices = c("Viridis", "Plasma", "Inferno", "Magma")),
                  
                  numericInput("point_size", "Taille des points :", value = 3, min = 1, max = 10),
                  
                  selectInput("line_type", "Style de ligne :", 
                              choices = c("Solide" = "solid", "Pointillé" = "dotted", "Tirets" = "dashed")),
                  
                  actionButton("update_plot", "Mettre à jour le graphique")
                ),
                box(
                  title = "Aperçu des types de graphiques",
                  width = 8,
                  solidHeader = TRUE,
                  status = "info",
                  tags$p("Choisissez un type de graphique ci-dessus. Les options incluent :"),
                  tags$ul(
                    tags$li(tags$strong("Nuage de points :"), " Affiche les relations entre deux variables."),
                    tags$li(tags$strong("Graphique en barres :"), " Montre les comparaisons de catégories."),
                    tags$li(tags$strong("Graphique en lignes :"), " Visualise les tendances au fil du temps."),
                    tags$li(tags$strong("Boxplot :"), " Représente la distribution des données."),
                    tags$li(tags$strong("Histogramme :"), " Montre la fréquence des valeurs."),
                    tags$li(tags$strong("Heatmap :"), " Représente une matrice de valeurs sous forme de chaleur.")
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Graphique généré",
                  width = 12,
                  solidHeader = TRUE,
                  status = "success",
                  plotlyOutput("custom_plot", height = "500px")
                )
              )
      ),
      # Page des paramètres
      tabItem(tabName = "settings",
              fluidRow(
                box(
                  title = "Personnalisation",
                  status = "primary",
                  width = 12,
                  selectInput("theme_mode", "Choisissez le mode d'affichage :", 
                              choices = c("Clair" = "light", "Sombre" = "dark")),
                  actionButton("apply_theme", "Appliquer le thème")
                )
              )
      )
    )
  )
)


# Serveur -----------------------------------------------------------------

server <- function(input, output, session) {
  
  
  # Indicateurs clés
  output$total_members <- renderValueBox({
    valueBox(
      value = nrow(base),
      subtitle = "Effectif total",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$best_workout <- renderValueBox({
    best_workout <- base %>%
      count(Workout_Type) %>%
      arrange(desc(n)) %>%
      slice(1) %>%
      pull(Workout_Type)
    
    valueBox(
      value = best_workout,
      subtitle = "Activité la plus pratiquée",
      icon = icon("dumbbell"),
      color = "green"
    )
  })
  
  output$total_sessions <- renderValueBox({
    total_sessions <- nrow(base %>% filter(`Session_Duration (hours)` > 0))
    valueBox(
      value = total_sessions,
      subtitle = "Sessions enregistrées",
      icon = icon("clock"),
      color = "black"
    )
  })
  
  
  output$max_calories_burned <- renderValueBox({
    max_calories_burned <- round(max(base$Calories_Burned, na.rm = TRUE), 1)
    valueBox(
      value = max_calories_burned,
      subtitle = "Maximum de calories brûlées en une séance",
      icon = icon("fire"),
      color = "red"
    )
  })  
  output$min_calories_burned <- renderValueBox({
    min_calories_burned = round(min(base$Calories_Burned, na.rm = TRUE), 1)
    valueBox(
      value = min_calories_burned,
      subtitle = "Minimum de calories brulées en une séance",
      icon = icon("fire"),
      color = "yellow"
    )
  })
  
  
  output$max_duration <- renderValueBox({
    max_duration = round(max(base$`Session_Duration (hours)`),1)
    valueBox(
      value = max_duration,
      subtitle = "Durée maximale d'une session",
      icon = icon("clock"),
      color = "maroon"
    )
  })
  
  output$min_duration <- renderValueBox({
    min_duration = round(min(base$`Session_Duration (hours)`),1)
    valueBox(
      value = min_duration,
      subtitle = "Durée minimale d'une session",
      icon = icon("clock"),
      color = "fuchsia")
  })
  
  output$max_weight <- renderValueBox({
    max_weight = round(max(base$`Weight (kg)`),1)
    valueBox(
      value = max_weight,
      subtitle = "Poids maximum",
      icon = icon("balance-scale"),
      color = "orange"
    )
  })
  
  output$min_weight <- renderValueBox({
    min_weight = round(min(base$`Weight (kg)`),1)
    valueBox(
      value = min_weight,
      subtitle = "Poids minimum",
      icon = icon("balance-scale")
    )
  })
  
  
  # Graphique : Durée des sessions par niveau d'expérience
  output$home_experience_duration <- renderPlotly({
    plot_ly(
      data = base,
      x = ~Experience_Level_rec,
      y = ~`Session_Duration (hours)`,
      type = "box",
      color = ~Experience_Level_rec,
      colors = "Set2"
    ) %>%
      layout(
        title = "Durée des sessions par niveau d'expérience",
        xaxis = list(title = "Niveau d'expérience"),
        yaxis = list(title = "Durée (heures)")
      )
  })
  
  output$ac_interpretation <- renderUI({
    req(input$interpret_graphs)  # Attendre que le bouton soit cliqué
    
    if (input$interpret_graphs > 0) {
      isolate({
        HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>On remarque que les sportifs ayant un niveau Expert ont une duré de sessions plus 
          elévée que les autres niveaux d'expérience. Les debutants et les intermediaires
          ont une même durée de sessions maximale.
          Par ailleurs; la durée médiane des sessions la plus grande parmi les trois catégories étant de 1.77 heures, cela veut
          dire que 50 % des sportifs experts ont une durée supérieure  à 1,77 heure
          tandis que les 50 % restants ont une durée inférieure à 1,77 heures. Cela montre
          une tendance à des entraînements plus longs (au dessus de 1.77 heures) pour  une partie des experts</p>")
      })
    }
  })
  
  
  # Graphiques interactifs
  
  output$main_plot <- renderPlotly({
    if (input$graphs == "calories_duration") {
      fig <- plot_ly(
        data = base,
        x = ~`Session_Duration (hours)`,
        y = ~Calories_Burned,
        color = ~Experience_Level_rec,
        type = 'scatter',
        mode = 'markers',
        marker = list(size = 10, opacity = 0.7)
      )
      
      fig <- fig |>
        layout(
          title = list(
            text = "Calories Brûlées vs Durée de la Session par Niveau d'Expérience",
            font = list(size = 16, face = "bold")
          ),
          xaxis = list(title = "Durée de la Session (heures)"),
          yaxis = list(title = "Calories Brûlées"),
          legend = list(title = list(text = "Niveau d'Expérience"))
        )
      
      fig
    } else if (input$graphs == "Matrice") {
      plot_ly(
        x = colnames(cor_matrix), # Noms des variables
        y = colnames(cor_matrix), # Les mêmes noms pour les axes X et Y
        z = cor_matrix, # Matrice de corrélation
        type = "heatmap", # Type de graphique
        colorscale = "Blues" # Palette de couleurs plus douce
      )
    } else if (input$graphs == "Rep_cal") {
      cols <- c("yellow", "blue", "darkred")
      gg3 <- ggplot(base, aes(x =Calories_Burned, fill = Age_rec)) +
        geom_density(alpha = 0.4)+ 
        scale_fill_manual(values = cols)+
        theme(
          panel.background = element_rect(fill = "pink", color = NA), 
          plot.background = element_rect(fill = "white", color = "darkblue", size = 5), 
          plot.title = element_text(color = "darkblue", size = 16, face = "bold"), # Style du titre
          axis.title.x = element_text(color = "darkred", size = 14), # Couleur de l'axe X
          axis.title.y = element_text(color = "darkgreen", size = 14), # Couleur de l'axe Y
          axis.text = element_text(color = "black", size = 12), # Couleur des textes des axes
          legend.background = element_rect(fill = "white", color = "black")) # Couleur du fond de la légende
      ggplotly(gg3)
    } else if (input$graphs == "Cal_bru") {
      scat <- plot_ly(
        data = base,
        x = ~`Water_Intake (liters)`,
        y = ~Calories_Burned,
        color = ~Experience_Level_rec,
        type = 'scatter',
        mode = 'markers',  # Points
        marker = list(size = 10, opacity = 0.7)  # Taille et transparence des points
      )
      
      # Ajouter des lignes de régression par niveau d'expérience
      scat <- scat %>%
        add_trace(
          type = 'scatter',
          mode = 'lines',
          x = ~`Water_Intake (liters)`,
          y = fitted(lm(Calories_Burned ~ `Water_Intake (liters)`, data = base)), # Calcul de la régression
          line = list(dash = 'dash', width = 2),  # Style de ligne en pointillé
          showlegend = FALSE
        )
      
      # Ajouter des annotations et un style
      scat <- scat %>%
        layout(
          title = list(
            text = "Calories Brûlées vs Consommation d'Eau (par Niveau d'Expérience)",
            font = list(size = 16, bold = TRUE),
            x = 0.5
          ),
          xaxis = list(title = "Consommation d'Eau (litres)", tickfont = list(size = 12)),
          yaxis = list(title = "Calories Brûlées", tickfont = list(size = 12)),
          legend = list(
            title = list(text = "Niveau d'Expérience"),
            orientation = "v",  # "v" pour une orientation verticale
            x = 1.05,           # Positionner la légende à droite du graphique
            y = 0.5,            # Positionner la légende au centre vertical du graphique
            xanchor = "left",   # Ancrer la légende à gauche
            yanchor = "middle"  # Ancrer la légende au milieu verticalement
          )
        )
      
      # Afficher le graphique
      scat
    } else if (input$graphs == "Con_eau") {
      violon <- plot_ly(
        data = base,
        x = ~Workout_Type,                # Type d'activité sur l'axe X
        y = ~`Water_Intake (liters)`,     # Consommation d'eau sur l'axe Y
        type = 'violin',                  # Type de graphique : violon
        box = list(visible = FALSE),       # Affiche le boxplot à l'intérieur du violon
        line = list(color = 'black'),     # Couleur des lignes du violon
        color = ~Workout_Type,            # Couleur des violons par type d'activité
        hoverinfo = 'y+name',             # Information affichée au survol
        scalegroup = 1                    # Regroupe les violons
      )
      
      # Ajouter des titres et des axes
      violon <- violon %>%
        layout(
          title = "Distribution de la Consommation d'Eau par Type d'Activité Physique",
          xaxis = list(title = "Type d'Activité", tickangle = 45),  # Rotation des labels sur l'axe X
          yaxis = list(title = "Consommation d'Eau (litres)"),
          legend = list(title = list(text = "Type d'Activité"))
        )
      
      # Afficher le graphique
      violon
    }
  })
  
  #Interpretation
  output$graph_interpretation <- renderUI({
    if (input$interpret_graphs > 0) {
      isolate({
        if (input$graphs == "calories_duration") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>On observe une tendance générale à la hausse : plus la durée de la session augmente, plus le nombre de calories brûlées est élevé.
                  On constate également que les experts effectuent les sessions les plus longues et sont ceux qui brulent le plus de calories. Il sont suivi par les gens de niveau intermediaire.
                  Quant à la classe des débutants, il exsite certaines personnes qui ont tendnce à ressembler aux intermédiaires à cause de la durée de leurs sessions et de la quantité de calorie brulée.</p>")
        } else if (input$graphs == "Matrice") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Ce graphique nous revèle une correlation positive relativement élevée entre le poids et la taille. De ce fait, les indivis avec une grande taille ont tendance à avoir un poids élevé.
                  Par ailleur on remarque qu’il n’existe pas de lien significatif entre les autres variables.</p>")
        } else if (input$graphs == "Rep_cal") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Les jeunes adultes (18-29 ans) ont une distribution plus étendue des calories brûlées, tandis que les adultes plus âgés (40 ans et plus) ont tendance à brûler moins de calories en moyenne.
               Les sportifs âgés de 29 à 40 ans ont des niveaux de calories brûlées plus élevés que ceux de la tranche 18-29 ans, mais avec une distribution plus large.</p>")
        } else if (input$graphs == "Cal_bru") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Il existe des pics de consommation d’eau autour de 3,5 litres dans la catégorie Expert. Ces individus semblent brûler également un nombre élevé de calories (souvent autour de 1500). Les individus débutants semblent consommer moins d’eau (autour de 2 litres) et brûler des calories dans une plage relativement plus basse, autour de 1000.
                  Il semble y avoir une corrélation modérée entre la consommation d’eau et les calories brûlées dans le cas des experts, où une consommation d’eau plus élevée est associée à une plus grande dépense calorique. Cependant, cette tendance n’est pas aussi claire pour les débutants ou les intermédiaires.
                  En résumé, les individus avec un niveau d’expérience élevé (experts) consomment davantage d’eau et brûlent généralement plus de calories, tandis que les débutants consomment moins d’eau et brûlent moins de calories.</p>")
        } else if (input$graphs == "Con_eau") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Certaines activités physiques entraînent une consommation d’eau plus importante que d’autres. Par exemple, les activités de cardio nécessitent une hydratation plus importante que le yoga.
              La consommation d’eau varie au sein d’un même groupe d’activité. Cela peut s’expliquer par des facteurs individuels comme le poids, l’intensité de l’effort, la durée de la séance, etc.</p>")
        }
      })
    }
  })
  
  
  # Graphique statique 
  
  #Répartition par sexe (nouveau graphique)
  output$gender_distribution_plot <- renderPlot({
    # Créer la table de répartition des genres
    gender_distribution <- base %>%
      group_by(Gender) %>%
      summarise(Percentage = n() / nrow(base) * 100) %>%
      mutate(ypos = cumsum(Percentage) - 0.5 * Percentage)
    
  })
  
  output$main_plot2 <- renderPlot({
    # Condition pour le graphique "gender"
    if (input$graphs_static == "gender") {
      ggplot(gender_distribution, aes(x = 1.5, y = Percentage, fill = Gender)) +
        geom_bar(stat = "identity", width = 1, color = "black") +
        coord_polar("y", start = 0) +
        geom_text(aes(y = ypos, label = paste0(Percentage, "%")),
                  color = "white", size = 5, fontface = "bold") +
        scale_fill_manual(values = c("pink", "blue")) +
        theme_void() +
        theme(
          plot.background = element_rect(fill = "grey", color = NA),
          legend.position = "bottom",
          legend.text = element_text(color = "white", size = 12),
          legend.title = element_text(color = "white", size = 14, face = "bold"),
          plot.title = element_text(color = "white", hjust = 0.5, size = 16)
        ) +
        annotate("text", x = 0, y = 0, label = "Gender", 
                 color = "white", size = 8, fontface = "bold")
      
      # Condition pour le graphique "experience"
    } else if (input$graphs_static == "experience") {
      ggplot(experience_distribution, mapping = aes(x = "", y = Percentage1, fill = Experience_Level_rec)) + 
        geom_bar(stat = "identity", width = 1) +
        coord_polar("y") +  
        geom_text(aes(label = paste0(Percentage1, "%")),  
                  position = position_stack(vjust = 0.5),  
                  color = "white", size = 5, fontface = "bold") +  
        theme_void()
      
      # Condition pour le graphique "type_entrai"
    } else if (input$graphs_static == "type_entrai") {
      base |> 
        ggplot(aes(x = Workout_Type, fill = Workout_Type)) +
        geom_bar() +
        facet_wrap(~ Gender) +
        labs(
          title = "Répartition des types d'entraînement par sexe",
          x = "Type d'entraînement",
          y = "Fréquence"
        ) +
        theme_minimal()
      
      # Evolution de la taille en fonction du poids
    } else if (input$graphs_static == "taille") {
      ggplot(base, aes(x =`Weight (kg)` , y = `Height (m)`)) +
        geom_point(color = "blue", alpha = 0.7) +
        geom_smooth(method = "lm", color = "red", se = FALSE) +
        theme_minimal() +
        labs(title = "Évolution de la taille en fonction du poids",
             x = "Poids (kg)",
             y = "Hauteur (m)")
      
      # Pourcentage moyen de graisse par sexe
    } else if (input$graphs_static == "graisse") {
      base %>%
        group_by(Gender) %>%
        summarise(Mean_Fat = mean(Fat_Percentage, na.rm = TRUE)) %>%
        ggplot(aes(x = Gender, y = Mean_Fat, fill = Gender)) +
        geom_col() +
        labs(title = "Pourcentage moyen de graisse par sexe",
             x = "Sexe",
             y = "Pourcentage de graisse (%)") +
        theme_minimal() 
      
    } else if (input$graphs_static == "cal") {
      base |> 
        ggplot(aes(x = Workout_Type, y = Calories_Burned, fill = Workout_Type)) +
        geom_boxplot() +
        theme_minimal() +
        labs(title = "Distribution des calories brûlées par type d'entraînement")
    } else if (input$graphs_static == "Frequence") {
      base |>
        ggplot(aes(x = Gender, y = Avg_BPM, fill = Age_rec))+
        geom_boxplot()+
        labs(title = "Distribution de la fréquence cardiaque moyenne par sexe")+
        theme_minimal()
    }
  })
  
  
  output$static_interpretation <- renderUI({
    if (input$interpret_static > 0) {
      isolate({
        if (input$graphs_static == "gender") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Ce graphique illustre la répartition des sportifs selon le sexe. Les proportions sont relativement équilibrées, avec 52,5 % de sportifs hommes et 47,5 % de sportives femmes. Bien que les hommes soient légèrement majoritaires, cette répartition montre une participation significative des femmes dans les activités sportives, témoignant d'une certaine parité dans ce domaine.</p>")
        } else if (input$graphs_static == "experience") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Ce graphique nous montre que le groupe est majoritairement composé de personnes ayant un niveau d'expérience intermédiaire, suivi des débutants. Les experts sont moins nombreux.</p>")
        }else if (input$graphs_static == "type_entrai") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Les femmes sont plus attirées par le cardio et la musculation lorsqu’elles arrivent pour des entrainements. Quant aux hommes, ils sont plus attirés par des exercices de musculation et de cardio.</p>")
        }else if (input$graphs_static == "taille") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Le nuage de points montre la relation entre le poids et la taille de chaque participant. La courbe de tendance (en rouge) ajoute une régression linéaire pour visualiser la tendance générale. On remarque que lorsque le poids augmente, la taille aussi augmente. La courbe de tendance étant ascendante, cela indique que les participants plus lourds tendent également à être plus grands.</p>")
        }else if (input$graphs_static == "graisse") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Chaque barre du graphique montre le pourcentage moyen de graisse corporelle pour un sexe donné. La barre associée aux femmes étant plus haute, cela suggère que, dans l’échantillon, les femmes ont un pourcentage moyen de graisse corporelle plus élevé que les hommes.</p>")
        }else if (input$graphs_static == "cal") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>La quantité typique de calories brûlées lors des séances HIIT est plus importante comparée aux autres entraînements comme le Cardio, le Strength, et le Yoga. La médiane du Cardio et du Strength étant plus basse signifie que, bien qu’ils soient efficaces, ils nécessitent des séances plus longues pour atteindre les mêmes résultats que le HIIT. Si l’objectif principal est de brûler un maximum de calories, le HIIT est une option intéressante.</p>")
        }else if (input$graphs_static == "Frequence") {
          HTML("<p style='font-size: 16px; font-family: Arial, sans-serif;'>Lorsqu’on considère le groupe des femmes, les femmes agées de 40+ ont une fréquence cardiaque moyenne plus élévée que les femme de 18-29 et de 29-40 qui ont eux pratiquement les mêmes fréquences cardiaque.
               Cette situation est également observée chez les homme. En effet, les 18-29 et 40+ ont tendance à avoir une fréquence cardiaque élévée.</p>")
        }
      })
    }
  })
  
  # Table des données
  output$data_table <- renderDT({
    datatable(base, options = list(
      scrollX =TRUE
    ))
  })
  
  # Création de graphique
  
  # Charger les données
  data <- reactive({
    # Remplacez par votre dataset
    donnee <- base
    return(donnee)
    
  })
  
  # Mise à jours des choix des variables
  
  observe({
    dataset <- data()
    updateSelectInput(session, "x_var", choices = names(dataset))
    updateSelectInput(session, "y_var", choices = names(dataset))
    updateSelectInput(session, "color_var", choices = c("Aucune" , names(dataset)))
    
  })
  
  # Rendu du graphique
  output$custom_plot <- renderPlotly({
    req(input$x_var, input$y_var)
    dataset <- base
    
    # Palette de couleurs
    color_palette <- switch(input$color_palette, 
                            Viridis = "viridis", Plasma = "plasma", 
                            Inferno = "inferno", Magma = "magma")
    
    # Créez l'esthétique dynamiquement
    aes_mapping <- aes(
      x = !!sym(input$x_var),
      y = !!sym(input$y_var)
    )
    
    # Ajoutez la couleur si spécifiée
    if (input$color_var != "Aucune") {
      aes_mapping <- modifyList(aes_mapping, aes(color = !!sym(input$color_var)))
    }
    
    # Sélection du type de graphique
    graph <- ggplot(dataset, aes_mapping)
    
    if (input$plot_type == "scatter") {
      graph <- graph + geom_point(size = input$point_size)
    } else if (input$plot_type == "bar") {
      graph <- graph + geom_bar(stat = "identity")
    } else if (input$plot_type == "line") {
      graph <- graph + geom_line(linetype = input$line_type)
    } else if (input$plot_type == "boxplot") {
      graph <- graph + geom_boxplot()
    } else if (input$plot_type == "histogram") {
      graph <- graph + geom_histogram(bins = 30, fill = input$color_palette)
    } else if (input$plot_type == "heatmap") {
      graph <- ggplot(dataset, aes(
        x = !!sym(input$x_var),
        y = !!sym(input$y_var),
        fill = !!sym(input$color_var)
      )) + 
        geom_tile() +
        scale_fill_viridis_c(option = color_palette)
    }
    
    # Conversion en graphique Plotly
    ggplotly(graph)
  })
  
  # Parmètres
  
  # Appliquer le thème choisi
  observeEvent(input$apply_theme, {
    if (input$theme_mode == "dark") {
      shinyjs::addClass(selector = "body", class = "skin-black")
    } else {
      shinyjs::removeClass(selector = "body", class = "skin-black")
    }
  })
  
}


# Lancement de l'application ----------------------------------------------


shinyApp(ui = ui, server = server)
