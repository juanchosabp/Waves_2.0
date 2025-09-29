# ---- server.R (versión para Waves 2.0) ----

# --- Carga de librerías y fuentes ---
library(shiny)
library(shinyjs)
library(data.table)
library(purrr)
library(DT)
library(googlesheets4)

source("_auth.R")
source("diccionario.R")
source("login_module.R")
source("admin_module.R") # Aseguramos que se carga el módulo de admin
source("helper_functions.R")
source("logger.R") # Se carga el nuevo logger
source("data_loader.R")

initialize_user_db() # <-- usuarios_seguros inicializador


ShinyServer <- function(input, output, session) {
  
  print("✅ 1. ShinyServer ha comenzado a ejecutarse.") # <-- CHIVATO 1
  
  # --- Variables reactivas y configuración inicial ---
  rv <- reactiveValues(
    credenciales = reactiveValues(usuario = NULL, rol = NULL),
    proyecto_actual     = reactiveVal(NULL),
    idioma_activo = reactiveVal("EN"),
    datos_cargados = reactiveVal(NULL),
    metadata_variables = reactiveVal(NULL),
    log_data = reactiveVal(NULL)
  )
  
  logout_trigger <- reactiveVal(0)
  
  print("✅ 2. Las variables reactivas (rv) se han creado.") # <-- CHIVATO 2
  
  # --- Lógica de Login (actualizada para pasar el logger) ---
  user_data_from_module <- loginServer("login",
                                       idioma_activo = rv$idioma_activo,
                                       log_activity = log_activity)
  
  print("✅ 3. La llamada a loginServer() se ha completado.") # <-- CHIVATO 3
  
  observeEvent(user_data_from_module(), {
    user_info <- user_data_from_module()
    if (!is.null(user_info)) {
      rv$credenciales$usuario <- user_info$usuario
      rv$credenciales$rol     <- user_info$rol
      rv$credenciales$pais    <- user_info$pais
      rv$credenciales$compania <- user_info$compania
      shinyjs::show("main_app_container", anim = TRUE, animType = "fade")
    }
  }, ignoreNULL = TRUE)
  
  # ---- L√≥gica de Logout (Cierre de Sesi√≥n) ----
  observeEvent(input$logout_btn_header, {
    req(rv$credenciales$usuario)
    # Muestra un modal de confirmaci√≥n antes de cerrar sesi√≥n
    showModal(modalDialog(
      title = diccionario[[idioma_activo()]]$modal_titulo_logout,
      p(diccionario[[idioma_activo()]]$modal_texto_logout),
      footer = tagList(
        modalButton(diccionario[[idioma_activo()]]$modal_cancelar),
        actionButton("confirm_logout_btn",
                     label = diccionario[[idioma_activo()]]$modal_confirmar_logout,
                     class = "btn-danger")
      ),
      easyClose = TRUE
    ))
  })
  
  observeEvent(input$confirm_logout_btn, {
    removeModal()
    logout_trigger(logout_trigger() + 1)
  })
  
  observeEvent(logout_trigger(), {
    req(logout_trigger() > 0)
    # Recarga la p√°gina para reiniciar la sesi√≥n completamente
    shinyjs::runjs("location.reload();")
  })
  
  # ============================================================
  # ---- 3. Conexión con Módulos (Admin) ----
  # ============================================================
  # --- Conexión con Módulo Admin (actualizada) ---
  adminPanelServer("admin",
                   rv = rv,
                   logout_trigger = logout_trigger,
                   lista_paises = c("España", "México"),
                   lista_companias = c("ISPD", "Rebold"),
                   log_activity = log_activity,     # <-- CORRECCIÓN 2.1
                   LOG_SHEET_ID = LOG_SHEET_ID,   # <-- CORRECCIÓN 2.2
                   log_data = rv$log_data
  )
  
  # --- NUEVO: Cargar datos para el panel de admin ---
  observeEvent(input$tabs, {
    if (input$tabs == "admin_panel" && !is.null(rv$credenciales$rol) && rv$credenciales$rol == "admin") {
      tryCatch({
        datos_gsheet <- read_sheet(LOG_SHEET_ID)
        rv$log_data(datos_gsheet)
        showNotification("Log de actividad actualizado.", type = "message")
      }, error = function(e) {
        showNotification("Error al cargar el log de actividad.", type = "error")
      })
    }
  })
  
  # --- NUEVO: Renderizado dinámico del menú de Admin ---
  output$admin_panel_menu_ui <- renderUI({
    req(rv$credenciales$rol == "admin")
    menuItem("Gestión (Admin)", tabName = "admin_panel", icon = icon("user-shield"))
  })
  
  # ============================================================
  # RENDERIZADO DE TEXTOS PARA LA UI (EXISTENTE)
  # ============================================================
  
  output$tab_home          <- renderText({ diccionario[[rv$idioma_activo()]]$tab_home })
  output$tab_data_loading  <- renderText({ diccionario[[rv$idioma_activo()]]$tab_data_loading })
  output$tab_descriptive   <- renderText({ diccionario[[rv$idioma_activo()]]$tab_descriptive })
  output$tab_model         <- renderText({ diccionario[[rv$idioma_activo()]]$tab_model })
  output$tab_optimization  <- renderText({ diccionario[[rv$idioma_activo()]]$tab_optimization })
  output$tab_deep_dive     <- renderText({ diccionario[[rv$idioma_activo()]]$tab_deep_dive })
  output$titulo_app      <- renderText({ diccionario[[rv$idioma_activo()]]$titulo_app })
  output$subtitulo_app   <- renderText({ diccionario[[rv$idioma_activo()]]$subtitulo_app })
  output$descripcion_app <- renderText({ diccionario[[rv$idioma_activo()]]$descripcion_app })
  output$copyright       <- renderText({ diccionario[[rv$idioma_activo()]]$copyright })
  output$btn_nuevo_proyecto_ui <- renderUI({
    label <- diccionario[[rv$idioma_activo()]]$nuevo_proyecto
    actionButton("btn_nuevo_proyecto", label = label, icon = icon("plus-circle"), class = "btn-primary btn-lg", width = "80%")
  })
  output$btn_cargar_proyecto_ui <- renderUI({
    label <- diccionario[[rv$idioma_activo()]]$cargar_proyecto
    actionButton("btn_cargar_proyecto", label = label, icon = icon("folder-open"), class = "btn-success btn-lg", width = "80%")
  })
  
  
  # ====================================================================
  # RENDERIZADO DE ELEMENTOS DEL HEADER (EXISTENTE)
  # ====================================================================
  
  output$usuario_activo <- renderText({
    user <- rv$credenciales$usuario
    if (!is.null(user)) paste(diccionario[[rv$idioma_activo()]]$usuario_activo, user)
  })
  
  # ============================================================
  # LÓGICA SELECTOR DE IDIOMA (EXISTENTE)
  # ============================================================
  
  output$selector_idioma_ui <- renderUI({
    idioma_actual <- rv$idioma_activo()
    idiomas_disponibles <- names(diccionario)
    tags$div(
      style = "color: white; font-size: 14px;",
      HTML(paste0(
        "🌐 ",
        paste0(sapply(idiomas_disponibles, function(lang) {
          if (lang == idioma_actual) {
            sprintf("<strong>%s</strong>", lang)
          } else {
            sprintf("<a href='#' onclick='Shiny.setInputValue(\"selector_idioma\", \"%s\", {priority: \"event\"})' style='color: white; text-decoration: underline;'>%s</a>", lang, lang)
          }
        }), collapse = " | ")
      ))
    )
  })
  
  observeEvent(input$selector_idioma, {
    req(input$selector_idioma)
    rv$idioma_activo(input$selector_idioma)
  })
  
  # ====================================================================
  # --- NUEVO BLOQUE: LÓGICA DE LA PESTAÑA "CARGA DE DATOS" ---
  # ====================================================================
  
  # 1. Cargar y procesar los datos al pulsar el botón
  observeEvent(input$btn_load_preview, {
    req(input$file_upload)
    
    # --- LÍNEA CORREGIDA ---
    # Leemos la selección del usuario directamente desde la UI
    # en lugar de basarnos en el idioma de la app.
    dec_sep <- ifelse(input$number_format == "EN", ".", ",")
    
    tryCatch({
      # Leer los datos usando el separador decimal correcto
      datos <- data.table::fread(
        input$file_upload$datapath,
        dec = dec_sep,
        encoding = "UTF-8",
        stringsAsFactors = FALSE
      )
      
      # El resto de la lógica sigue igual
      metadata <- generar_metadata_inicial(datos)
      
      rv$datos_cargados(datos)
      rv$metadata_variables(metadata)
      
      shinyjs::show("post_load_ui", anim = TRUE)
      showNotification("Fichero leído correctamente. Edita las variables.", type = "message")
      
    }, error = function(e) {
      # En caso de que falle la lectura, mostrar un error claro
      showNotification(
        paste("Error al leer el fichero:", e$message, ". Asegúrate de que el formato numérico seleccionado es el correcto."),
        type = "error",
        duration = 10
      )
    })
  })
  
  # 2. Renderizar la tabla de previsualización
  output$data_preview_table <- DT::renderDataTable({
    req(rv$datos_cargados())
    DT::datatable(head(rv$datos_cargados(), 50), options = list(scrollX = TRUE, pageLength = 5), rownames = FALSE)
  })
  
  # 3. Renderizar el editor de variables dinámico
  output$variable_editor_ui <- renderUI({
    req(rv$metadata_variables())
    metadata <- rv$metadata_variables()
    
    purrr::pmap(list(id = metadata$variable, tipo = metadata$tipo_dato, rol = metadata$rol, formato = metadata$formato_visual), 
                function(id, tipo, rol, formato) {
                  fluidRow(
                    style = "border-bottom: 1px solid #eee; padding: 10px; display: flex; align-items: center;",
                    column(1, checkboxInput(paste0("check_", id), label = NULL)),
                    column(3, strong(id), br(), code(tipo)),
                    column(4, selectInput(paste0("role_", id), label = NULL,
                                          choices = c("Variable Dependiente", "Canal de Media", "Variable de Contexto", "Variable de Fecha", "No incluir"),
                                          selected = rol)),
                    column(4, selectInput(paste0("format_", id), label = NULL,
                                          choices = c("Automático", "Número Entero", "Número con 2 Decimales", "Porcentaje"),
                                          selected = formato))
                  )
                })
  })
  
  # 4. Lógica para la asignación en masa
  output$bulk_assign_role_ui <- renderUI({
    selectInput("bulk_role_selector", label = NULL,
                choices = c("Canal de Media", "Variable de Contexto", "No incluir"))
  })
  
  observeEvent(input$btn_apply_bulk_assign, {
    metadata <- rv$metadata_variables()
    selected_vars <- map_lgl(metadata$variable, function(id) isTRUE(input[[paste0("check_", id)]]))
    
    if(any(selected_vars)) {
      metadata$rol[selected_vars] <- input$bulk_role_selector
      rv$metadata_variables(metadata)
      showNotification("Roles actualizados en masa.", type = "message")
    } else {
      showNotification("Por favor, selecciona al menos una variable.", type = "warning")
    }
  })

  
  
  # ####################################
  # Depuración y apunte al cierre sesión
  # ####################################  
  
  # ---- Output de ejemplo para depuraci√≥n ----
  output$sesion_info_debug <- renderPrint({
    paste("Usuario:", rv$credenciales$usuario, "| Rol:", rv$credenciales$rol, "| Idioma:", rv$idioma_activo()) # <-- CORRECCIÓN 3
  })
    
    
  
}
