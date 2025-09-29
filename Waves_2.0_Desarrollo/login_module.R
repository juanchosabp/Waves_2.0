### Fichero: login_module.R (Versión Definitiva y Corregida)

source("auth_helpers.R")

loginUI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("login_ui"))
  )
}

loginServer <- function(id, idioma_activo, log_activity) {
  
  print("--- Intentando entrar en la función loginServer ---")
  
  moduleServer(id, function(input, output, session) {
    
    print("✅ 4. El módulo loginServer ha comenzado a ejecutarse.")
    
    ns <- session$ns
    user_data <- reactiveVal(NULL)
    
    # --- Lógica de cambio de idioma ---
    observeEvent(input$idioma_ES, { idioma_activo("ES") })
    observeEvent(input$idioma_EN, { idioma_activo("EN") })
    observeEvent(input$idioma_IT, { idioma_activo("IT") })
    
    # --- Interfaz del modal ---
    output$login_ui <- renderUI({
      
      print("✅ 5. Intentando renderizar la UI del pop-up de login...")
      
      idioma <- idioma_activo()
      txt <- diccionario[[idioma]]
      
      print("✅ 6. Diccionario y idioma cargados para la UI.")
      
      # Código completo para construir el pop-up
      tags$div(
        id = ns("login_modal"), class = "modal fade in",
        style = "display: block; background: rgba(0,0,0,0.8); z-index: 9999; position: fixed; top: 0; left: 0; width: 100%; height: 100%;",
        div(
          style = "width: 400px; margin: 10% auto; background: white; padding: 30px; border-radius: 10px; box-shadow: 0 0 15px rgba(0,0,0,0.3);",
          div(style = "text-align: center;", tags$img(src = "ISPD_Waves2.0_Blue.png", height = "40px")), # Logo
          br(), h3(txt$titulo_login, style = "text-align: center; color: #2645F5;"),
          div(style = "text-align: center;",
              actionLink(ns("idioma_ES"), "ES"), " | ",
              actionLink(ns("idioma_EN"), "EN"), " | ",
              actionLink(ns("idioma_IT"), "IT")
          ),
          br(), textInput(ns("user"), txt$usuario, placeholder = txt$usuario),
          passwordInput(ns("password"), txt$pass, placeholder = txt$pass),
          br(), actionButton(ns("login_btn"), txt$btn, class = "btn-primary", style = "width: 100%;"),
          br(), br(), div(style = "text-align: center; color: red;", textOutput(ns("login_error")))
        )
      )
    })
    
    # --- Lógica de verificación ---
    observeEvent(input$login_btn, {
      req(input$user, input$password)
      verified_user <- verify_user(input$user, input$password)
      
      if (!is.null(verified_user)) {
        log_activity(
          user = verified_user$usuario, session_token = session$token, event = "LOGIN_SUCCESS",
          details = "User logged in successfully.", pais = verified_user$pais, compania = verified_user$compania
        )
        user_data(verified_user)
        shinyjs::hide("login_modal")
        showNotification(paste(diccionario[[idioma_activo()]]$bienvenido, verified_user$usuario), type = "message")
      } else {
        log_activity(
          user = input$user, session_token = session$token, event = "LOGIN_FAILED",
          details = "Incorrect username or password."
        )
        output$login_error <- renderText(diccionario[[idioma_activo()]]$error_login)
      }
    })
    
    return(user_data)
  })
}