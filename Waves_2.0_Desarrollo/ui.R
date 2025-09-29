# ---- ui.R (versión para Waves 2.0) ----
# installed.packages("plotly ")
# install.packages("googlesheets4")

library(shiny)
library(shinydashboard)
library(shinyjs)
library(plotly)

# ---- Cargar m√≥dulos reutilizables ----
source("login_module.R")
source("admin_module.R")


# --- Estilos y Scripts JS (se mantienen de momento) ---
tags_head <- tags$head(
  tags$link(rel = "stylesheet", type = "text/css", href = "css_ISPD.css"), # Puedes renombrar este CSS más adelante
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/jquery.mask/1.14.16/jquery.mask.min.js"),
  # ... (otros scripts se mantienen)
)

# --- Header con el nuevo logo de Waves ---
header <- dashboardHeader(
  title = div(
    tags$img(src = "ISPD_Waves2.0_White.png", alt = "Waves 2.0", # <-- NUEVO LOGO
             width = "200px", style = "margin-right: 2px;")
  ),
  tags$li(class = "dropdown",
          div(
            style = "display: flex; align-items: center; gap: 10px; padding: 5px 15px;",
            actionButton("btn_save_project", "", icon = icon("save"), class = "btn-primary"),
            shinyjs::disabled(
              downloadButton("btn_download_project", "")
            ),
            div(
              style = "display: flex; flex-direction: column;",
              span(textOutput("usuario_activo"), style = "color: white; font-weight: bold; font-size: 14px;"),
              span("Mi Nueva App", style = "color: #D0D6FF; font-size: 13px;") # T√≠tulo est√°tico
            ),
            htmlOutput("selector_idioma_links", inline = TRUE),
            tagList(
              actionLink("change_password_link", "", icon = icon("key"),
                         style = "color: white; font-size: 20px; padding: 0 5px; display: flex; align-items: center;"),
              actionLink("logout_btn_header", "", icon = icon("door-open"),
                         style = "color: white; font-size: 20px; padding: 0 5px; display: flex; align-items: center;")
            ),
            tags$img(src = "ISPD_Logotype_White.png", alt = "ISPD Logo", width = "80px")
          ),
    
    # Esto es nuevo pero no me gusta mucho......      
    tags$li(class = "dropdown",
            style = "padding: 8px;",
            uiOutput("model_selector_ui") # Espacio para el futuro selector multi-modelo
    ),
          
  )
)





# --- Barra Lateral con la nueva estructura de navegación ---
sidebar <- dashboardSidebar(
  tags$style(HTML("/* ... Estilos de la sidebar ... */")),
  sidebarMenu(id = "tabs",
              menuItem(textOutput("tab_home", inline = TRUE), tabName = "home", icon = icon("home")),
              menuItem(textOutput("tab_data_loading", inline = TRUE), tabName = "data_loading", icon = icon("upload")),
              menuItem(textOutput("tab_descriptive", inline = TRUE), tabName = "descriptive", icon = icon("chart-pie")),
              menuItem(textOutput("tab_model", inline = TRUE), tabName = "model", icon = icon("cogs")),
              menuItem(textOutput("tab_optimization", inline = TRUE), tabName = "optimization", icon = icon("bullseye")),
              menuItem(textOutput("tab_deep_dive", inline = TRUE), tabName = "deep_dive", icon = icon("search-plus")),
              uiOutput("admin_panel_menu_ui")
  )
)

# --- Cuerpo de la App con las nuevas pestañas ---
body <- dashboardBody(
  useShinyjs(),
  tags_head,
  tabItems(
    # --- Pestaña Home (Placeholder) ---
    tabItem(tabName = "home",
            div(
              style = "display: flex; justify-content: center; align-items: center; height: 80vh;",
              fluidRow(
                column(width = 10, offset = 1,
                       box(
                         width = NULL,
                         style = "text-align: center; padding: 40px; box-shadow: 0 4px 8px 0 rgba(0,0,0,0.2);",
                         
                         # 1. Logo principal
                         tags$img(src = "ISPD_Waves2.0_Blue.png", width = "500px", style = "margin-bottom: 20px;"),
                         
                         # 2. Títulos y Descripción
                         #h2(textOutput("titulo_app"), style = "color: #2645F5; font-weight: bold;"),
                         h4(textOutput("subtitulo_app"), style = "color: #555;"),
                         br(),
                         p(textOutput("descripcion_app"), style = "font-size: 16px; max-width: 700px; margin: auto;"),
                         br(),tags$img(src = "ISPD_Logotype_Blue.png", height = "10px"), br(), br(), br(),
                         
                         # 3. Botones de Acción
                         fluidRow(
                           column(6, uiOutput("btn_nuevo_proyecto_ui")),
                           column(6, uiOutput("btn_cargar_proyecto_ui"))
                         ),
                         br(),
                         
                         # 4. Copyright
                         hr(),
                         p(textOutput("copyright"), style = "font-size: 12px; color: grey;")
                       )
                )
              )
            )
    ),
    
    tabItem(tabName = "data_loading",
            fluidRow(
              column(width = 4,
                     box(
                       title = tagList(icon("upload"), "Paso 1: Cargar Fichero"),
                       class = "box-ispd", solidHeader = TRUE, width = NULL,
                       
                       fileInput("file_upload", "Selecciona un fichero (.csv o .xlsx)",
                                 accept = c(".csv", ".xlsx"), buttonLabel = "Examinar...",
                                 placeholder = "Ningún fichero seleccionado"),
                       hr(),
                       
                       # Selector de formato EU/EN
                       radioButtons("number_format", "Formato numérico del fichero:",
                                    choices = c("EN (1,234.56)" = "EN", "EU (1.234,56)" = "EU"),
                                    selected = "EN", inline = TRUE),
                       
                       actionButton("btn_load_preview", "Cargar y Previsualizar",
                                    icon = icon("eye"), class = "btn-success", width = "100%")
                     )
              ),
              column(width = 8,
                     # Ocultamos estas cajas hasta que se carguen los datos
                     shinyjs::hidden(
                       div(id = "post_load_ui",
                           box(
                             title = tagList(icon("table"), "Previsualización de Datos"),
                             status = "primary", solidHeader = TRUE, width = NULL,
                             DT::dataTableOutput("data_preview_table")
                           ),
                           box(
                             title = tagList(icon("tasks"), "Editor de Variables"),
                             status = "primary", solidHeader = TRUE, width = NULL,
                             p("Selecciona múltiples variables con los checkboxes para asignarlas en masa."),
                             div(style="display: flex; gap: 10px; align-items: center; margin-bottom: 15px;",
                                 uiOutput("bulk_assign_role_ui"),
                                 actionButton("btn_apply_bulk_assign", "Aplicar", icon = icon("check"))
                             ),
                             # Contenedor para el editor de metadatos
                             uiOutput("variable_editor_ui")
                           )
                       )
                     )
              )
            )
    ),
    
    # --- Pestañas vacías para el resto de secciones ---
#    tabItem(tabName = "data_loading", h2("Aquí irá la carga de datos")),
    tabItem(tabName = "descriptive", h2("Aquí irá el análisis descriptivo")),
    tabItem(tabName = "model", h2("Aquí irá la construcción del modelo MMM")),
    tabItem(tabName = "optimization", h2("Aquí irá la optimización de presupuesto")),
    tabItem(tabName = "deep_dive", h2("Aquí irá el análisis detallado"))
  )
)

# --- UI Final (sin cambios) ---
ShinyUi <- tagList(
  useShinyjs(),
  loginUI("login"), # Muestra el modal de login primero
  
  # Oculta la app principal por defecto
  shinyjs::hidden(
    div(
      id = "main_app_container", # Añadimos el ID que el servidor espera
      dashboardPage(
        title = "ISPD - Waves 2.0",
        skin = "blue",
        header = header,
        sidebar = sidebar,
        body = body
      )
    )
  )
)