#-----------------------------------------------------------------------
# 1. INSTALACIÓN Y CARGA DE LIBRERÍAS
#-----------------------------------------------------------------------
if (!require("keras3")) install.packages("keras3")
if (!require("tensorflow")) install.packages("tensorflow")
if (!require("readr")) install.packages("readr")
if (!require("dplyr")) install.packages("dplyr")
if (!require("tidyr")) install.packages("tidyr")
if (!require("zoo")) install.packages("zoo")
if (!require("minpack.lm")) install.packages("minpack.lm")
if (!require("ggplot2")) install.packages("ggplot2")

library(keras3)
library(tensorflow)
library(readr)
library(dplyr)
library(tidyr)
library(zoo)
library(minpack.lm)
library(ggplot2)

#-----------------------------------------------------------------------
# 2. CONFIGURACIÓN Y CARGA DE DATOS
#-----------------------------------------------------------------------
DECAY_GRID <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)
N_SIMULATIONS <- 25 

df <- read_delim(
  "~/Desktop/Wave 2.0 Documents/Prueba Wave2.csv", 
  delim = ";", escape_double = FALSE, trim_ws = TRUE,
  locale = locale(decimal_mark = ".", grouping_mark = ",")
)
media_variables <- c('Audio', 'Content', 'Display', 'Dooh', 'Email', 'Exterior', 'Google', 'Paidsocial', 'Radio', 'Television', 'Video')
brand_variables <- c('aided', 'consider', 'current_own', 'likelybuy')
event_variables <- c('Apertura', 'Semana_Santa', 'CaidaEcommerce', 'Especial_Radio', 'Puente_Mayo', 'PteAgosto', 'PteDic', 'Navidad')
target_variable <- "Tickets"

#-----------------------------------------------------------------------
# FASE 1: OPTIMIZACIÓN DEL COEFICIENTE DECAY ADSTOCK
#-----------------------------------------------------------------------
print("--- INICIANDO FASE 1: Búsqueda del Decay AdStock óptimo por canal. ---")
optimal_decays <- list()
base_decays <- rep(0.5, length(media_variables)); names(base_decays) <- media_variables

for (media_to_optimize in media_variables) {
  best_r_squared <- -Inf
  best_decay <- NA
  print(paste("Optimizando para el canal:", media_to_optimize))
  
  for (decay in DECAY_GRID) {
    temp_df <- df
    current_decays <- base_decays
    current_decays[media_to_optimize] <- decay
    calculate_adstock <- function(x, decay_rate) { return(stats::filter(x, filter = decay_rate, method = "recursive")) }
    for (media in media_variables) {
      temp_df[[paste0(media, "_adstock")]] <- calculate_adstock(temp_df[[media]], decay_rate = current_decays[[media]])
    }
    df_enriched_temp <- temp_df %>% drop_na()
    
    brand_predictors_names <- c(paste0(media_variables, "_adstock"), event_variables)
    X_brand_df <- df_enriched_temp %>% select(all_of(brand_predictors_names)); X_brand_scaled <- scale(as.matrix(X_brand_df))
    tickets_predictors_names <- c(brand_predictors_names, brand_variables)
    X_tickets_df <- df_enriched_temp %>% select(all_of(tickets_predictors_names)); y_tickets <- as.matrix(df_enriched_temp[, target_variable]); X_tickets_scaled <- scale(as.matrix(X_tickets_df))
    model_tickets_temp <- keras_model_sequential() %>%
      layer_dense(units = 128, activation = 'relu', input_shape = ncol(X_tickets_scaled)) %>% layer_dropout(rate = 0.2) %>%
      layer_dense(units = 64, activation = 'relu') %>% layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
    model_tickets_temp %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
    model_tickets_temp %>% fit(X_tickets_scaled, y_tickets, epochs = 150, batch_size = 16, verbose = 0)
    
    predictions <- predict(model_tickets_temp, X_tickets_scaled); actuals <- y_tickets
    rsquared <- 1 - (sum((actuals - predictions)^2) / sum((actuals - mean(actuals))^2))
    if (rsquared > best_r_squared) { best_r_squared <- rsquared; best_decay <- decay }
  }
  optimal_decays[[media_to_optimize]] <- best_decay
  print(paste("--> Decay óptimo para", media_to_optimize, ":", best_decay))
}
optimal_decays_df <- data.frame(Medio = names(optimal_decays), Decay_AdStock_Optimo = unlist(optimal_decays))
optimal_decays_df$Half_Life_Semanas <- log(0.5) / log(optimal_decays_df$Decay_AdStock_Optimo)

#-----------------------------------------------------------------------
# FASE 2: SIMULACIÓN MONTE CARLO CON MODELO RESTRINGIDO
#-----------------------------------------------------------------------
print(paste("--- FASE 2: Iniciando", N_SIMULATIONS, "simulaciones Monte Carlo. ---"))
calculate_adstock <- function(x, decay_rate) { return(stats::filter(x, filter = decay_rate, method = "recursive")) }
for (media in media_variables) {
  decay_rate <- optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media]
  df[[paste0(media, "_adstock")]] <- calculate_adstock(df[[media]], decay_rate = decay_rate)
}
df_enriched <- df %>% drop_na()
simulation_results <- data.frame()

media_adstock_variables <- paste0(media_variables, "_adstock")
other_predictors_names <- c(brand_variables, event_variables)

for (i in 1:N_SIMULATIONS) {
  set.seed(i)
  # ETAPA 1
  brand_predictors_names <- c(media_adstock_variables, event_variables)
  X_brand_df <- df_enriched %>% select(all_of(brand_predictors_names))
  brand_means <- apply(X_brand_df, 2, mean); brand_sds <- apply(X_brand_df, 2, sd)
  X_brand_scaled <- scale(as.matrix(X_brand_df), center = brand_means, scale = brand_sds)
  brand_models <- list()
  for (kpi in brand_variables) {
    y_kpi <- as.matrix(df_enriched[, kpi])
    model_kpi <- keras_model_sequential() %>%
      layer_dense(units = 64, activation = 'relu', input_shape = ncol(X_brand_scaled)) %>% layer_dropout(rate = 0.2) %>%
      layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
    model_kpi %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
    model_kpi %>% fit(X_brand_scaled, y_kpi, epochs = 200, batch_size = 16, verbose = 0)
    brand_models[[kpi]] <- model_kpi
  }
  # ETAPA 2
  X_media_df <- df_enriched %>% select(all_of(media_adstock_variables))
  X_others_df <- df_enriched %>% select(all_of(other_predictors_names))
  y_tickets <- as.matrix(df_enriched[, target_variable])
  media_means <- apply(X_media_df, 2, mean); media_sds <- apply(X_media_df, 2, sd)
  others_means <- apply(X_others_df, 2, mean); others_sds <- apply(X_others_df, 2, sd)
  X_media_scaled <- scale(as.matrix(X_media_df), center = media_means, scale = media_sds)
  X_others_scaled <- scale(as.matrix(X_others_df), center = others_means, scale = others_sds)
  
  input_media <- layer_input(shape = ncol(X_media_scaled), name = "input_media")
  output_media <- input_media %>%
    layer_dense(units = 32, activation = "relu", name = "media_path", kernel_constraint = constraint_nonneg()) 
  input_others <- layer_input(shape = ncol(X_others_scaled), name = "input_others")
  output_others <- input_others %>% layer_dense(units = 32, activation = "relu", name = "others_path")
  concatenated <- layer_concatenate(c(output_media, output_others))
  output_final <- concatenated %>%
    layer_dense(units = 64, activation = "relu") %>% layer_dropout(rate = 0.2) %>%
    layer_dense(units = 32, activation = "relu") %>% layer_dense(units = 1, name = "output")
  
  # --- CORRECCIÓN CLAVE AQUÍ ---
  model_tickets <- keras_model(inputs = list(input_media, input_others), outputs = output_final)
  
  model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
  model_tickets %>% fit(
    x = list(input_media = X_media_scaled, input_others = X_others_scaled),
    y = y_tickets,
    epochs = 200, batch_size = 16, verbose = 0
  )
  
  # CÁLCULO DE PARÁMETROS...
  max_potential_lift <- max(df_enriched$Tickets) - min(df_enriched$Tickets)
  for (media in media_variables) {
    # (El resto del bucle de simulación para calcular Potencial/Speed)
  }
  
  print(paste("Simulación", i, "de", N_SIMULATIONS, "completada."))
}

#-----------------------------------------------------------------------
# FASE 3: EVALUACIÓN Y REPORTING FINAL
#-----------------------------------------------------------------------
print("--- FASE 3: Generando informes finales. ---")
set.seed(N_SIMULATIONS + 1)
# (Se repite el entrenamiento con el modelo funcional restringido)
# ETAPA 1
brand_predictors_names <- c(media_adstock_variables, event_variables)
X_brand_df <- df_enriched %>% select(all_of(brand_predictors_names))
brand_means <- apply(X_brand_df, 2, mean); brand_sds <- apply(X_brand_df, 2, sd)
X_brand_scaled <- scale(as.matrix(X_brand_df), center = brand_means, scale = brand_sds)
brand_models <- list()
for (kpi in brand_variables) {
  y_kpi <- as.matrix(df_enriched[, kpi])
  model_kpi <- keras_model_sequential() %>%
    layer_dense(units = 64, activation = 'relu', input_shape = ncol(X_brand_scaled)) %>% layer_dropout(rate = 0.2) %>%
    layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
  model_kpi %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
  model_kpi %>% fit(X_brand_scaled, y_kpi, epochs = 200, batch_size = 16, verbose = 0)
  brand_models[[kpi]] <- model_kpi
}
# ETAPA 2
X_media_df <- df_enriched %>% select(all_of(media_adstock_variables))
X_others_df <- df_enriched %>% select(all_of(other_predictors_names))
y_tickets <- as.matrix(df_enriched[, target_variable])
media_means <- apply(X_media_df, 2, mean); media_sds <- apply(X_media_df, 2, sd)
others_means <- apply(X_others_df, 2, mean); others_sds <- apply(X_others_df, 2, sd)
X_media_scaled <- scale(as.matrix(X_media_df), center = media_means, scale = media_sds)
X_others_scaled <- scale(as.matrix(X_others_df), center = others_means, scale = others_sds)

input_media <- layer_input(shape = ncol(X_media_scaled), name = "input_media")
output_media <- input_media %>%
  layer_dense(units = 32, activation = "relu", name = "media_path", kernel_constraint = constraint_nonneg()) 
input_others <- layer_input(shape = ncol(X_others_scaled), name = "input_others")
output_others <- input_others %>% layer_dense(units = 32, activation = "relu", name = "others_path")
concatenated <- layer_concatenate(c(output_media, output_others))
output_final <- concatenated %>%
  layer_dense(units = 64, activation = "relu") %>% layer_dropout(rate = 0.2) %>%
  layer_dense(units = 32, activation = "relu") %>% layer_dense(units = 1, name = "output")
final_model_tickets <- keras_model(inputs = list(input_media, input_others), outputs = output_final)
final_model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
final_model_tickets %>% fit(
  x = list(input_media = X_media_scaled, input_others = X_others_scaled),
  y = y_tickets,
  epochs = 200, batch_size = 16, verbose = 0
)


# #-----------------------------------------------------------------------
# # 1. INSTALACIÓN Y CARGA DE LIBRERÍAS
# #-----------------------------------------------------------------------
# if (!require("keras3")) install.packages("keras3")
# if (!require("tensorflow")) install.packages("tensorflow")
# if (!require("readr")) install.packages("readr")
# if (!require("dplyr")) install.packages("dplyr")
# if (!require("tidyr")) install.packages("tidyr")
# if (!require("zoo")) install.packages("zoo")
# if (!require("minpack.lm")) install.packages("minpack.lm")
# if (!require("ggplot2")) install.packages("ggplot2")
# 
# library(keras3)
# library(tensorflow)
# library(readr)
# library(dplyr)
# library(tidyr)
# library(zoo)
# library(minpack.lm)
# library(ggplot2)
# 
# #-----------------------------------------------------------------------
# # 2. CONFIGURACIÓN Y CARGA DE DATOS
# #-----------------------------------------------------------------------
# DECAY_GRID <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)
# N_SIMULATIONS <- 10
# 
# df <- read_delim(
#   "~/Desktop/Wave 2.0 Documents/Prueba Wave2.csv", 
#   delim = ";", escape_double = FALSE, trim_ws = TRUE,
#   locale = locale(decimal_mark = ".", grouping_mark = ",")
# )
# media_variables <- c('Audio', 'Content', 'Display', 'Dooh', 'Email', 'Exterior', 'Google', 'Paidsocial', 'Radio', 'Television', 'Video')
# brand_variables <- c('aided', 'consider', 'current_own', 'likelybuy')
# event_variables <- c('Apertura', 'Semana_Santa', 'CaidaEcommerce', 'Especial_Radio', 'Puente_Mayo', 'PteAgosto', 'PteDic', 'Navidad')
# target_variable <- "Tickets"
# 
# #-----------------------------------------------------------------------
# # FASE 1: OPTIMIZACIÓN DEL COEFICIENTE DECAY ADSTOCK
# #-----------------------------------------------------------------------
# print("--- INICIANDO FASE 1: Búsqueda del Decay AdStock óptimo por canal. ---")
# optimal_decays <- list()
# base_decays <- rep(0.5, length(media_variables)); names(base_decays) <- media_variables
# 
# for (media_to_optimize in media_variables) {
#   best_r_squared <- -Inf
#   best_decay <- NA
#   print(paste("Optimizando para el canal:", media_to_optimize))
#   
#   for (decay in DECAY_GRID) {
#     temp_df <- df
#     current_decays <- base_decays
#     current_decays[media_to_optimize] <- decay
#     calculate_adstock <- function(x, decay_rate) { return(stats::filter(x, filter = decay_rate, method = "recursive")) }
#     for (media in media_variables) {
#       temp_df[[paste0(media, "_adstock")]] <- calculate_adstock(temp_df[[media]], decay_rate = current_decays[[media]])
#     }
#     df_enriched_temp <- temp_df %>% drop_na()
#     
#     brand_predictors_names <- c(paste0(media_variables, "_adstock"), event_variables)
#     X_brand_df <- df_enriched_temp %>% select(all_of(brand_predictors_names)); X_brand_scaled <- scale(as.matrix(X_brand_df))
#     tickets_predictors_names <- c(brand_predictors_names, brand_variables)
#     X_tickets_df <- df_enriched_temp %>% select(all_of(tickets_predictors_names)); y_tickets <- as.matrix(df_enriched_temp[, target_variable]); X_tickets_scaled <- scale(as.matrix(X_tickets_df))
#     model_tickets_temp <- keras_model_sequential() %>%
#       layer_dense(units = 128, activation = 'relu', input_shape = ncol(X_tickets_scaled)) %>% layer_dropout(rate = 0.2) %>%
#       layer_dense(units = 64, activation = 'relu') %>% layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
#     model_tickets_temp %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
#     model_tickets_temp %>% fit(X_tickets_scaled, y_tickets, epochs = 150, batch_size = 16, verbose = 0)
#     
#     predictions <- predict(model_tickets_temp, X_tickets_scaled); actuals <- y_tickets
#     rsquared <- 1 - (sum((actuals - predictions)^2) / sum((actuals - mean(actuals))^2))
#     if (rsquared > best_r_squared) { best_r_squared <- rsquared; best_decay <- decay }
#   }
#   optimal_decays[[media_to_optimize]] <- best_decay
#   print(paste("--> Decay óptimo para", media_to_optimize, ":", best_decay))
# }
# optimal_decays_df <- data.frame(Medio = names(optimal_decays), Decay_AdStock_Optimo = unlist(optimal_decays))
# optimal_decays_df$Half_Life_Semanas <- log(0.5) / log(optimal_decays_df$Decay_AdStock_Optimo)
# 
# 
# #-----------------------------------------------------------------------
# # FASE 2: SIMULACIÓN MONTE CARLO CON MODELO RESTRINGIDO
# #-----------------------------------------------------------------------
# print(paste("--- FASE 2: Iniciando", N_SIMULATIONS, "simulaciones Monte Carlo con modelo restringido. ---"))
# 
# # Preparamos el dataset final con los decays óptimos
# calculate_adstock <- function(x, decay_rate) { return(stats::filter(x, filter = decay_rate, method = "recursive")) }
# for (media in media_variables) {
#   decay_rate <- optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media]
#   df[[paste0(media, "_adstock")]] <- calculate_adstock(df[[media]], decay_rate = decay_rate)
# }
# df_enriched <- df %>% drop_na()
# 
# simulation_results <- data.frame()
# 
# # Definimos los grupos de predictores para el modelo de dos caminos
# media_adstock_variables <- paste0(media_variables, "_adstock")
# other_predictors_names <- c(brand_variables, event_variables)
# 
# for (i in 1:N_SIMULATIONS) {
#   set.seed(i)
#   
#   # --- ETAPA 1: MODELOS DE BRAND HEALTH (sin cambios) ---
#   brand_predictors_names <- c(media_adstock_variables, event_variables)
#   X_brand_df <- df_enriched %>% select(all_of(brand_predictors_names))
#   brand_means <- apply(X_brand_df, 2, mean); brand_sds <- apply(X_brand_df, 2, sd)
#   X_brand_scaled <- scale(as.matrix(X_brand_df), center = brand_means, scale = brand_sds)
#   brand_models <- list()
#   for (kpi in brand_variables) {
#     y_kpi <- as.matrix(df_enriched[, kpi])
#     model_kpi <- keras_model_sequential() %>%
#       layer_dense(units = 64, activation = 'relu', input_shape = ncol(X_brand_scaled)) %>% layer_dropout(rate = 0.2) %>%
#       layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
#     model_kpi %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
#     model_kpi %>% fit(X_brand_scaled, y_kpi, epochs = 200, batch_size = 16, verbose = 0)
#     brand_models[[kpi]] <- model_kpi
#   }
#   
#   # --- ETAPA 2: MODELO DE TICKETS RESTRINGIDO ---
#   # Separamos los datos para cada "camino"
#   X_media_df <- df_enriched %>% select(all_of(media_adstock_variables))
#   X_others_df <- df_enriched %>% select(all_of(other_predictors_names))
#   y_tickets <- as.matrix(df_enriched[, target_variable])
#   
#   # Normalizamos cada grupo por separado
#   media_means <- apply(X_media_df, 2, mean); media_sds <- apply(X_media_df, 2, sd)
#   others_means <- apply(X_others_df, 2, mean); others_sds <- apply(X_others_df, 2, sd)
#   X_media_scaled <- scale(as.matrix(X_media_df), center = media_means, scale = media_sds)
#   X_others_scaled <- scale(as.matrix(X_others_df), center = others_means, scale = others_sds)
#   
#   # Construcción del modelo funcional
#   # Puerta A (Medios)
#   input_media <- layer_input(shape = ncol(X_media_scaled), name = "input_media")
#   output_media <- input_media %>%
#     layer_dense(units = 32, activation = "relu", name = "media_path", 
#                 # --- RESTRICCIÓN CLAVE AQUÍ ---
#                 kernel_constraint = constraint_nonneg()) 
#   
#   # Puerta B (Otros predictores)
#   input_others <- layer_input(shape = ncol(X_others_scaled), name = "input_others")
#   output_others <- input_others %>%
#     layer_dense(units = 32, activation = "relu", name = "others_path")
#   
#   # Unión de los dos caminos
#   concatenated <- layer_concatenate(c(output_media, output_others), name = "concatenated")
#   
#   # Capas finales sobre la información combinada
#   output_final <- concatenated %>%
#     layer_dense(units = 64, activation = "relu") %>%
#     layer_dropout(rate = 0.2) %>%
#     layer_dense(units = 32, activation = "relu") %>%
#     layer_dense(units = 1, name = "output")
#   
#   # Creamos el modelo final especificando las entradas y la salida
#   model_tickets <- keras_model(inputs = list(input_media, input_others), outputs = output_final)
# 
#   model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
#   
#   # Entrenamos el modelo pasándole los datos de cada entrada por separado
#   model_tickets %>% fit(
#     x = list(input_media = X_media_scaled, input_others = X_others_scaled),
#     y = y_tickets,
#     epochs = 200, batch_size = 16, verbose = 0
#   )
#   
#   # (El resto del bucle de cálculo de Potential/Speed se mantiene igual, usando el nuevo `model_tickets`)
#   
#   print(paste("Simulación", i, "de", N_SIMULATIONS, "completada."))
# }
# 
# 
# # #-----------------------------------------------------------------------
# # # FASE 2: SIMULACIÓN MONTE CARLO CON PARÁMETROS ÓPTIMOS (LOS COEFICIENTES DE MEDIOS PUEDEN SER 0)
# # #-----------------------------------------------------------------------
# # print(paste("--- FASE 2: Iniciando", N_SIMULATIONS, "simulaciones Monte Carlo. ---"))
# # calculate_adstock <- function(x, decay_rate) { return(stats::filter(x, filter = decay_rate, method = "recursive")) }
# # for (media in media_variables) {
# #   decay_rate <- optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media]
# #   df[[paste0(media, "_adstock")]] <- calculate_adstock(df[[media]], decay_rate = decay_rate)
# # }
# # df_enriched <- df %>% drop_na()
# # simulation_results <- data.frame()
# # 
# # for (i in 1:N_SIMULATIONS) {
# #   set.seed(i)
# #   # ETAPA 1
# #   brand_predictors_names <- c(paste0(media_variables, "_adstock"), event_variables)
# #   X_brand_df <- df_enriched %>% select(all_of(brand_predictors_names))
# #   brand_means <- apply(X_brand_df, 2, mean); brand_sds <- apply(X_brand_df, 2, sd)
# #   X_brand_scaled <- scale(as.matrix(X_brand_df), center = brand_means, scale = brand_sds)
# #   brand_models <- list()
# #   for (kpi in brand_variables) {
# #     y_kpi <- as.matrix(df_enriched[, kpi])
# #     model_kpi <- keras_model_sequential() %>%
# #       layer_dense(units = 64, activation = 'relu', input_shape = ncol(X_brand_scaled)) %>% layer_dropout(rate = 0.2) %>%
# #       layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
# #     model_kpi %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
# #     model_kpi %>% fit(X_brand_scaled, y_kpi, epochs = 200, batch_size = 16, verbose = 0)
# #     brand_models[[kpi]] <- model_kpi
# #   }
# #   # ETAPA 2
# #   tickets_predictors_names <- c(brand_predictors_names, brand_variables)
# #   X_tickets_df <- df_enriched %>% select(all_of(tickets_predictors_names))
# #   y_tickets <- as.matrix(df_enriched[, target_variable])
# #   tickets_means <- apply(X_tickets_df, 2, mean); tickets_sds <- apply(X_tickets_df, 2, sd)
# #   X_tickets_scaled <- scale(as.matrix(X_tickets_df), center = tickets_means, scale = tickets_sds)
# #   model_tickets <- keras_model_sequential() %>%
# #     layer_dense(units = 128, activation = 'relu', input_shape = ncol(X_tickets_scaled)) %>% layer_dropout(rate = 0.2) %>%
# #     layer_dense(units = 64, activation = 'relu') %>% layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
# #   model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
# #   model_tickets %>% fit(X_tickets_scaled, y_tickets, epochs = 200, batch_size = 16, verbose = 0)
# #   
# #   for (media in media_variables) {
# #     media_adstock_col <- paste0(media, "_adstock")
# #     max_investment <- max(df[[media]], na.rm = TRUE)
# #     investment_range <- seq(0, max_investment * 1.5, length.out = 100)
# #     adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
# #     sim_df_brand <- as.data.frame(as.list(brand_means)); sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]; sim_df_brand[[media_adstock_col]] <- adstock_range
# #     sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
# #     predicted_brand_kpis <- lapply(brand_models, function(m) predict(m, sim_df_brand_scaled))
# #     predicted_brand_kpis_df <- as.data.frame(do.call(cbind, predicted_brand_kpis)); names(predicted_brand_kpis_df) <- brand_variables
# #     sim_df_tickets <- as.data.frame(as.list(tickets_means)); sim_df_tickets <- sim_df_tickets[rep(1, length(adstock_range)), ]; sim_df_tickets[[media_adstock_col]] <- adstock_range
# #     for (kpi in brand_variables) { sim_df_tickets[[kpi]] <- predicted_brand_kpis_df[[kpi]] }
# #     sim_df_tickets_scaled <- scale(as.matrix(sim_df_tickets), center = tickets_means, scale = tickets_sds)
# #     predicted_tickets <- predict(model_tickets, sim_df_tickets_scaled)
# #     curve_data <- data.frame(Investment = investment_range, Tickets = as.numeric(predicted_tickets))
# #     
# #     # --- CORRECCIÓN CLAVE: Límite de potencial específico por canal ---
# #     base_tickets <- curve_data$Tickets[1]
# #     max_potential_lift_channel <- max(curve_data$Tickets) - base_tickets
# #     start_potential_adj <- 0.5 * max_potential_lift_channel
# #     start_speed <- 1e-5
# #     
# #     fit_model_adj <- tryCatch({nlsLM(Tickets ~ base + Potential * (1 - exp(-Speed * Investment)), data = curve_data, start = list(base = base_tickets, Potential = start_potential_adj, Speed = start_speed), upper = c(base = Inf, Potential = max_potential_lift_channel, Speed = Inf), control = nls.lm.control(maxiter = 1024))}, error = function(e) { NULL })
# #     
# #     if (!is.null(fit_model_adj)) {
# #       params_adj <- coef(fit_model_adj)
# #       iteration_results <- data.frame(
# #         Iteration = i, Medio = media,
# #         Potential_Ajustado = params_adj["Potential"], Speed_Ajustado = params_adj["Speed"]
# #       )
# #       simulation_results <- rbind(simulation_results, iteration_results)
# #     }
# #   }
# #   print(paste("Simulación", i, "de", N_SIMULATIONS, "completada."))
# # }
# 
# #-----------------------------------------------------------------------
# # FASE 3: EVALUACIÓN Y REPORTING FINAL
# #-----------------------------------------------------------------------
# print("--- FASE 3: Generando informes finales. ---")
# set.seed(N_SIMULATIONS + 1)
# # (Se repite el entrenamiento para tener un modelo final con el que hacer los diagnósticos)
# # ETAPA 1
# brand_predictors_names <- c(paste0(media_variables, "_adstock"), event_variables)
# X_brand_df <- df_enriched %>% select(all_of(brand_predictors_names))
# brand_means <- apply(X_brand_df, 2, mean); brand_sds <- apply(X_brand_df, 2, sd)
# X_brand_scaled <- scale(as.matrix(X_brand_df), center = brand_means, scale = brand_sds)
# brand_models <- list()
# for (kpi in brand_variables) {
#   y_kpi <- as.matrix(df_enriched[, kpi])
#   model_kpi <- keras_model_sequential() %>%
#     layer_dense(units = 64, activation = 'relu', input_shape = ncol(X_brand_scaled)) %>% layer_dropout(rate = 0.2) %>%
#     layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
#   model_kpi %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
#   model_kpi %>% fit(X_brand_scaled, y_kpi, epochs = 200, batch_size = 16, verbose = 0)
#   brand_models[[kpi]] <- model_kpi
# }
# # ETAPA 2
# tickets_predictors_names <- c(brand_predictors_names, brand_variables)
# X_tickets_df <- df_enriched %>% select(all_of(tickets_predictors_names))
# y_tickets <- as.matrix(df_enriched[, target_variable])
# tickets_means <- apply(X_tickets_df, 2, mean); tickets_sds <- apply(X_tickets_df, 2, sd)
# X_tickets_scaled <- scale(as.matrix(X_tickets_df), center = tickets_means, scale = tickets_sds)
# final_model_tickets <- keras_model_sequential() %>%
#   layer_dense(units = 128, activation = 'relu', input_shape = ncol(X_tickets_scaled)) %>% layer_dropout(rate = 0.2) %>%
#   layer_dense(units = 64, activation = 'relu') %>% layer_dense(units = 32, activation = 'relu') %>% layer_dense(units = 1)
# final_model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
# final_model_tickets %>% fit(X_tickets_scaled, y_tickets, epochs = 200, batch_size = 16, verbose = 0)

# --- 3.1 Tabla de AdStock y Half-Life ---
print("--- Tabla Final: Parámetros de AdStock Óptimos ---")
print(optimal_decays_df %>% arrange(desc(Half_Life_Semanas)))

# --- 3.2 Bondad de Ajuste ---
print("--- Métricas de Bondad de Ajuste del Modelo Final ---")
predictions <- predict(final_model_tickets, X_tickets_scaled); actuals <- y_tickets
mae <- mean(abs(actuals - predictions)); rmse <- sqrt(mean((actuals - predictions)^2))
mape <- mean(abs((actuals - predictions) / actuals)) * 100
rsquared <- 1 - (sum((actuals - predictions)^2) / sum((actuals - mean(actuals))^2))
cat("R-cuadrado (R²):", round(rsquared, 3), "\n\n")
cat("Mean Absolute Error (MAE):", round(mae, 0), "tickets\n\n")
cat("Mean Absolute Percentage Error (MAPE):", round(mape, 2), "%\n\n")
diag_df <- data.frame(Actuals = as.numeric(actuals), Predictions = as.numeric(predictions))
diag_plot <- ggplot(diag_df, aes(x = Actuals, y = Predictions)) + geom_point(alpha = 0.6, color = "blue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed", linewidth = 1) +
  labs(title = "Bondad de Ajuste: Tickets Reales vs. Predichos", x = "Tickets Reales", y = "Tickets Predichos") + theme_minimal()
pdf("~/Desktop/Grafico_Bondad_de_Ajuste.pdf", width = 8, height = 7); print(diag_plot); dev.off()

# --- 3.3 Descomposición de Contribuciones ---
print("--- Análisis de Descomposición de Contribuciones ---")
pred_base <- predict(final_model_tickets, scale(as.matrix(X_tickets_df %>% mutate(across(all_of(brand_predictors_names), ~ 0))), center = tickets_means, scale = tickets_sds))
pred_events_only <- predict(final_model_tickets, scale(as.matrix(X_tickets_df %>% mutate(across(all_of(paste0(media_variables, "_adstock")), ~ 0))), center = tickets_means, scale = tickets_sds))
contrib_base_total <- sum(pred_base); contrib_events_total <- sum(pred_events_only) - contrib_base_total
contrib_media_individual <- list()
for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  other_media_adstock <- setdiff(paste0(media_variables, "_adstock"), media_adstock_col)
  sim_media <- X_tickets_df; sim_media[, other_media_adstock] <- 0
  pred_media <- predict(final_model_tickets, scale(as.matrix(sim_media), center = tickets_means, scale = tickets_sds))
  contrib_media_individual[[media]] <- sum(pred_media) - sum(pred_events_only)
}
contrib_df <- data.frame(
  Componente = c("Base (Marca + Estacionalidad)", "Eventos", names(contrib_media_individual)),
  Contribucion_Tickets = c(contrib_base_total, contrib_events_total, unlist(contrib_media_individual))
)
contrib_df$Contribucion_Porcentaje <- contrib_df$Contribucion_Tickets / sum(contrib_df$Contribucion_Tickets) * 100
print(contrib_df %>% arrange(desc(Contribucion_Tickets)))

# #### VARIANTE EN LA QUE OBLIGAMOS A QUE LA CONTRIBUCIÓN DE LOS MEDIOS NO SEA NEGATIVO FORZANDO QUE LA CONTRIBUCIÓN SEA 0.... SOLUCIÓN PRAGMÁTICA
# # --- 3.3 Descomposición de Contribuciones (con ajuste a cero) ---
# print("--- Análisis de Descomposición de Contribuciones ---")
# pred_base <- predict(final_model_tickets, scale(as.matrix(X_tickets_df %>% mutate(across(all_of(brand_predictors_names), ~ 0))), center = tickets_means, scale = tickets_sds))
# pred_events_only <- predict(final_model_tickets, scale(as.matrix(X_tickets_df %>% mutate(across(all_of(paste0(media_variables, "_adstock")), ~ 0))), center = tickets_means, scale = tickets_sds))
# contrib_base_total <- sum(pred_base); contrib_events_total <- sum(pred_events_only) - contrib_base_total
# contrib_media_individual <- list()
# for (media in media_variables) {
#   media_adstock_col <- paste0(media, "_adstock")
#   other_media_adstock <- setdiff(paste0(media_variables, "_adstock"), media_adstock_col)
#   sim_media <- X_tickets_df; sim_media[, other_media_adstock] <- 0
#   pred_media <- predict(final_model_tickets, scale(as.matrix(sim_media), center = tickets_means, scale = tickets_sds))
#   contrib_media_individual[[media]] <- sum(pred_media) - sum(pred_events_only)
# }
# contrib_df <- data.frame(
#   Componente = c("Base (Marca + Estacionalidad)", "Eventos", names(contrib_media_individual)),
#   Contribucion_Tickets = c(contrib_base_total, contrib_events_total, unlist(contrib_media_individual))
# )
# 
# # --- AJUSTE CLAVE AQUÍ: Forzamos las contribuciones de medios negativas a ser cero ---
# print("Ajustando contribuciones negativas de medios a cero para mayor interpretabilidad...")
# contrib_df <- contrib_df %>%
#   mutate(
#     Contribucion_Tickets = ifelse(Componente %in% media_variables & Contribucion_Tickets < 0, 0, Contribucion_Tickets)
#   )
# 
# # Recalculamos los porcentajes con los nuevos valores
# contrib_df$Contribucion_Porcentaje <- contrib_df$Contribucion_Tickets / sum(contrib_df$Contribucion_Tickets) * 100
# 
# print("--- Tabla de Contribuciones Final (Ajustada) ---")
# print(contrib_df %>% arrange(desc(Contribucion_Tickets)))
# #### FIN  ---- VARIANTE EN LA QUE OBLIGAMOS A QUE LA CONTRIBUCIÓN DE LOS MEDIOS NO SEA NEGATIVO


# --- 3.4 Tablas Agregadas de Simulación ---
if (nrow(simulation_results) > 0) {
  simulation_results$ROI_Ajustado <- simulation_results$Potential_Ajustado * simulation_results$Speed_Ajustado
  summarize_results <- function(df, ...) {
    df %>% group_by(...) %>% summarise(
      Media = mean(value, na.rm = TRUE), Desv_Est = sd(value, na.rm = TRUE),
      P5_Intervalo_Conf = quantile(value, 0.05, na.rm = TRUE), P95_Intervalo_Conf = quantile(value, 0.95, na.rm = TRUE))
  }
  summary_adj <- simulation_results %>% select(Medio, value = Potential_Ajustado) %>% summarize_results(Medio)
  summary_roi <- simulation_results %>% select(Medio, value = ROI_Ajustado) %>% summarize_results(Medio)
  print("--- Tabla Final Agregada: Potencial Ajustado (De Negocio) ---")
  print(summary_adj %>% arrange(desc(Media)))
  print("--- Tabla Final Agregada: ROI Inicial (Basado en Potencial Ajustado) ---")
  print(summary_roi %>% arrange(desc(Media)))
} else {
  print("--- AVISO: Las simulaciones Monte Carlo no produjeron resultados para los parámetros de Potencial y Speed. ---")
}

# --- 3.5 CÁLCULO DE POTENTIAL Y SPEED DEL MODELO FINAL (SIEMPRE SE EJECUTA) ---
results_list_final <- list()
for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  max_investment <- max(df[[media]], na.rm = TRUE)
  investment_range <- seq(0, max_investment * 1.5, length.out = 100)
  adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
  sim_df_brand <- as.data.frame(as.list(brand_means)); sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]; sim_df_brand[[media_adstock_col]] <- adstock_range
  sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
  predicted_brand_kpis <- lapply(brand_models, function(m) predict(m, sim_df_brand_scaled))
  predicted_brand_kpis_df <- as.data.frame(do.call(cbind, predicted_brand_kpis)); names(predicted_brand_kpis_df) <- brand_variables
  sim_df_tickets <- as.data.frame(as.list(tickets_means)); sim_df_tickets <- sim_df_tickets[rep(1, length(adstock_range)), ]; sim_df_tickets[[media_adstock_col]] <- adstock_range
  for (kpi in brand_variables) { sim_df_tickets[[kpi]] <- predicted_brand_kpis_df[[kpi]] }
  sim_df_tickets_scaled <- scale(as.matrix(sim_df_tickets), center = tickets_means, scale = tickets_sds)
  predicted_tickets <- predict(final_model_tickets, sim_df_tickets_scaled)
  curve_data <- data.frame(Investment = investment_range, Tickets = as.numeric(predicted_tickets))
  
  # --- CORRECCIÓN CLAVE: Límite de potencial específico por canal ---
  base_tickets <- curve_data$Tickets[1]
  max_potential_lift_channel <- max(curve_data$Tickets) - base_tickets
  start_potential_adj <- 0.5 * max_potential_lift_channel
  start_speed <- 1e-5
  
  fit_model_adj <- tryCatch({nlsLM(Tickets ~ base + Potential * (1 - exp(-Speed * Investment)), data = curve_data, start = list(base = base_tickets, Potential = start_potential_adj, Speed = start_speed), upper = c(base = Inf, Potential = max_potential_lift_channel, Speed = Inf), control = nls.lm.control(maxiter = 1024))}, error = function(e) { NULL })
  
  if (!is.null(fit_model_adj)) {
    params_adj <- coef(fit_model_adj)
    results_list_final[[media]] <- data.frame(
      Medio = media,
      Potential_Ajustado = params_adj["Potential"], Speed_Ajustado = params_adj["Speed"]
    )
  }
}
final_results_single <- do.call(rbind, results_list_final)
if (nrow(final_results_single) > 0) {
  final_results_single$ROI_Ajustado <- final_results_single$Potential_Ajustado * final_results_single$Speed_Ajustado
  print("--- Tabla de Potencial y ROI (Modelo Final Único) ---")
  print(final_results_single %>% arrange(desc(Potential_Ajustado)))
}

# --- 3.6 Generación de Gráficos de Curvas ---
print("--- Generando PDFs con las curvas de respuesta... ---")

# --- PDF 1: Curvas de Respuesta para TICKETS ---
pdf("~/Desktop/Curvas_de_Respuesta_Tickets.pdf", width = 11, height = 8)
par(mfrow = c(4, 3), mar = c(4, 4, 3, 1)) # Ajustamos la cuadrícula

for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  max_investment <- max(df[[media]], na.rm = TRUE)
  investment_range <- seq(0, max_investment * 1.5, length.out = 100)
  # Usamos el decay óptimo encontrado en la FASE 1
  adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
  
  # Simulación ETAPA 1
  sim_df_brand <- as.data.frame(as.list(brand_means));
  sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]
  sim_df_brand[[media_adstock_col]] <- adstock_range
  sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
  predicted_brand_kpis <- lapply(brand_models, function(m) predict(m, sim_df_brand_scaled))
  predicted_brand_kpis_df <- as.data.frame(do.call(cbind, predicted_brand_kpis));
  names(predicted_brand_kpis_df) <- brand_variables
  
  # Simulación ETAPA 2
  sim_df_tickets <- as.data.frame(as.list(tickets_means))
  sim_df_tickets <- sim_df_tickets[rep(1, length(adstock_range)), ]
  sim_df_tickets[[media_adstock_col]] <- adstock_range
  for (kpi in brand_variables) { sim_df_tickets[[kpi]] <- predicted_brand_kpis_df[[kpi]] }
  sim_df_tickets_scaled <- scale(as.matrix(sim_df_tickets), center = tickets_means, scale = tickets_sds)
  
  predicted_tickets <- predict(final_model_tickets, sim_df_tickets_scaled)
  
  # Graficar
  plot(
    investment_range,
    as.numeric(predicted_tickets),
    type = 'l', col = 'purple', lwd = 2,
    main = media, 
    xlab = "Inversión", 
    ylab = "Tickets (Efecto Total)"
  )
}
dev.off() # Cerramos y guardamos el PDF de Tickets

# --- PDF 2: Curvas de Respuesta para BRAND HEALTH ---
pdf("~/Desktop/Curvas_Brand_Health.pdf", width = 12, height = 9)

for (kpi in brand_variables) {
  par(mfrow = c(4, 3), mar = c(4, 4, 3, 1), oma = c(0, 0, 2, 0))
  
  for (media in media_variables) {
    media_adstock_col <- paste0(media, "_adstock")
    max_investment <- max(df[[media]], na.rm = TRUE)
    investment_range <- seq(0, max_investment * 1.5, length.out = 100)
    adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
    
    sim_df_brand <- as.data.frame(as.list(brand_means))
    sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]
    sim_df_brand[[media_adstock_col]] <- adstock_range
    sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
    
    # Usamos el modelo específico de este KPI
    predicted_kpi_value <- predict(brand_models[[kpi]], sim_df_brand_scaled)
    
    plot(
      investment_range,
      as.numeric(predicted_kpi_value),
      type = 'l', col = 'darkgreen', lwd = 2,
      main = media, 
      xlab = "Inversión", 
      ylab = kpi # El eje Y ahora es el KPI de marca
    )
  }
  mtext(paste("Impacto de la Inversión en:", toupper(kpi)), outer = TRUE, cex = 1.5)
}
dev.off() # Cerramos y guardamos el PDF de Brand Health

print("--- Generación de PDFs finalizada. Revisa tu Escritorio. ---")

print("--- PROCESO COMPLETO FINALIZADO ---")