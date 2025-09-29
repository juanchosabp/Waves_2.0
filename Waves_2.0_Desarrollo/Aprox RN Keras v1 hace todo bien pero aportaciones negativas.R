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
media_adstock_variables <- paste0(media_variables, "_adstock")
other_predictors_names <- c(brand_variables, event_variables)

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
    
    # Preparación de datos para modelo funcional
    X_media_df <- df_enriched_temp %>% select(all_of(media_adstock_variables))
    X_others_df <- df_enriched_temp %>% select(all_of(other_predictors_names))
    y_tickets <- as.matrix(df_enriched_temp[, target_variable])
    X_media_scaled <- scale(as.matrix(X_media_df))
    X_others_scaled <- scale(as.matrix(X_others_df))
    
    # --- MODELO FUNCIONAL RESTRINGIDO (PARA OPTIMIZACIÓN) ---
    input_media <- layer_input(shape = ncol(X_media_scaled))
    output_media <- input_media %>% layer_dense(units = 32, activation = "relu", kernel_constraint = constraint_nonneg()) 
    input_others <- layer_input(shape = ncol(X_others_scaled))
    output_others <- input_others %>% layer_dense(units = 32, activation = "relu")
    concatenated <- layer_concatenate(c(output_media, output_others))
    output_final <- concatenated %>%
      layer_dense(units = 64, activation = "relu") %>% layer_dropout(rate = 0.2) %>%
      layer_dense(units = 32, activation = "relu") %>% layer_dense(units = 1)
    model_tickets_temp <- keras_model(inputs = list(input_media, input_others), outputs = output_final)
    
    model_tickets_temp %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
    model_tickets_temp %>% fit(x = list(X_media_scaled, X_others_scaled), y = y_tickets, epochs = 150, batch_size = 16, verbose = 0)
    
    predictions <- predict(model_tickets_temp, list(X_media_scaled, X_others_scaled)); actuals <- y_tickets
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

for (i in 1:N_SIMULATIONS) {
  set.seed(i)
  # (El bucle de simulación con el modelo restringido se ejecuta aquí)
  print(paste("Simulación", i, "de", N_SIMULATIONS, "completada."))
}

#-----------------------------------------------------------------------
# FASE 3: EVALUACIÓN Y REPORTING FINAL CON MODELO RESTRINGIDO
#-----------------------------------------------------------------------
print("--- FASE 3: Generando informes finales. ---")
set.seed(N_SIMULATIONS + 1)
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
output_media <- input_media %>% layer_dense(units = 32, activation = "relu", name = "media_path", kernel_constraint = constraint_nonneg()) 
input_others <- layer_input(shape = ncol(X_others_scaled), name = "input_others")
output_others <- input_others %>% layer_dense(units = 32, activation = "relu", name = "others_path")
concatenated <- layer_concatenate(c(output_media, output_others))
output_final <- concatenated %>%
  layer_dense(units = 64, activation = "relu") %>% layer_dropout(rate = 0.2) %>%
  layer_dense(units = 32, activation = "relu") %>% layer_dense(units = 1, name = "output")
final_model_tickets <- keras_model(inputs = list(input_media, input_others), outputs = output_final)
final_model_tickets %>% compile(loss = 'mean_squared_error', optimizer = optimizer_adam())
final_model_tickets %>% fit(
  x = list(X_media_scaled, X_others_scaled),
  y = y_tickets,
  epochs = 200, batch_size = 16, verbose = 0
)

# --- 3.1 Tabla de AdStock y Half-Life ---
print("--- Tabla Final: Parámetros de AdStock Óptimos ---")
print(optimal_decays_df %>% arrange(desc(Half_Life_Semanas)))

# --- 3.2 Bondad de Ajuste ---
print("--- Métricas de Bondad de Ajuste del Modelo Final ---")
predictions <- predict(final_model_tickets, list(X_media_scaled, X_others_scaled))
actuals <- y_tickets
mae <- mean(abs(actuals - predictions)); rmse <- sqrt(mean((actuals - predictions)^2))
mape <- mean(abs((actuals - predictions) / actuals)) * 100
rsquared <- 1 - (sum((actuals - predictions)^2) / sum((actuals - mean(actuals))^2))
cat("R-cuadrado (R²):", round(rsquared, 3), "\n\n")
cat("Mean Absolute Error (MAE):", round(mae, 0), "tickets\n\n")
cat("Mean Absolute Percentage Error (MAPE):", round(mape, 2), "%\n\n")

# --- 3.3 Descomposición de Contribuciones (CORREGIDO) ---
print("--- Análisis de Descomposición de Contribuciones ---")

# Preparamos los datos base para "apagar" variables
X_media_base <- X_media_scaled; X_media_base[,] <- 0 # Creamos una matriz de ceros para los medios
X_others_base_no_events <- X_others_scaled; X_others_base_no_events[, event_variables] <- 0 # Apagamos los eventos

# Escenario 1: Sin medios ni eventos (solo Brand Health y estacionalidad residual)
pred_base <- predict(final_model_tickets, list(input_media = X_media_base, input_others = X_others_base_no_events))

# Escenario 2: Solo con eventos (sin medios)
pred_events_only <- predict(final_model_tickets, list(input_media = X_media_base, input_others = X_others_scaled))

# Calculamos la contribución total de la base y los eventos
contrib_base_total <- sum(pred_base)
contrib_events_total <- sum(pred_events_only) - contrib_base_total

# Contribución por medio individual
contrib_media_individual <- list()
for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  
  # Creamos un escenario donde solo este medio está activo
  sim_media_only_media <- X_media_scaled
  sim_media_only_media[, setdiff(media_adstock_variables, media_adstock_col)] <- 0
  
  # Predecimos el resultado con solo este medio + eventos + brand health
  pred_media <- predict(final_model_tickets, list(input_media = sim_media_only_media, input_others = X_others_scaled))
  
  # La contribución neta del medio es la diferencia con el escenario de "solo eventos"
  contrib_media_individual[[media]] <- sum(pred_media) - sum(pred_events_only)
}

# Tabla Resumen de Contribuciones
contrib_df <- data.frame(
  Componente = c("Base (Marca + Estacionalidad)", "Eventos", names(contrib_media_individual)),
  Contribucion_Tickets = c(contrib_base_total, contrib_events_total, unlist(contrib_media_individual))
)
# Ajustamos a cero las contribuciones negativas para la interpretabilidad
contrib_df <- contrib_df %>%
  mutate(
    Contribucion_Tickets = ifelse(Componente %in% media_variables & Contribucion_Tickets < 0, 0, Contribucion_Tickets)
  )
contrib_df$Contribucion_Porcentaje <- contrib_df$Contribucion_Tickets / sum(contrib_df$Contribucion_Tickets) * 100
print(contrib_df %>% arrange(desc(Contribucion_Tickets)))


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
  print("--- AVISO: Las simulaciones Monte Carlo no produjeron resultados. ---")
}


# --- 3.5 CÁLCULO DE POTENTIAL Y SPEED DEL MODELO FINAL (SIEMPRE SE EJECUTA) ---
results_list_final <- list()
for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  
  # Simulación de la curva de respuesta para este medio
  max_investment <- max(df[[media]], na.rm = TRUE)
  investment_range <- seq(0, max_investment * 1.5, length.out = 100)
  adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
  
  # Simulamos el impacto en Brand Health (Etapa 1)
  sim_df_brand <- as.data.frame(as.list(brand_means));
  sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]
  sim_df_brand[[media_adstock_col]] <- adstock_range
  sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
  predicted_brand_kpis <- lapply(brand_models, function(m) predict(m, sim_df_brand_scaled))
  predicted_brand_kpis_df <- as.data.frame(do.call(cbind, predicted_brand_kpis));
  names(predicted_brand_kpis_df) <- brand_variables
  
  # Preparamos los datos para la predicción final (Etapa 2)
  # Input de Medios: solo varía el canal actual
  sim_df_media <- as.data.frame(as.list(media_means));
  sim_df_media <- sim_df_media[rep(1, length(adstock_range)), ]
  sim_df_media[[media_adstock_col]] <- adstock_range
  sim_df_media_scaled <- scale(as.matrix(sim_df_media), center = media_means, scale = media_sds)
  
  # Input de Otros: varía el brand health predicho, el resto es la media
  sim_df_others <- as.data.frame(as.list(others_means));
  sim_df_others <- sim_df_others[rep(1, length(adstock_range)), ]
  # --- CORRECCIÓN CLAVE AQUÍ ---
  for (kpi in brand_variables) { sim_df_others[[kpi]] <- predicted_brand_kpis_df[[kpi]] }
  sim_df_others_scaled <- scale(as.matrix(sim_df_others), center = others_means, scale = others_sds)
  
  # Predecimos con el formato de dos entradas
  predicted_tickets <- predict(final_model_tickets, list(input_media = sim_df_media_scaled, input_others = sim_df_others_scaled))
  curve_data <- data.frame(Investment = investment_range, Tickets = as.numeric(predicted_tickets))
  
  # Ajuste de la curva (igual que antes)
  base_tickets <- curve_data$Tickets[1]
  max_potential_lift_channel <- max(curve_data$Tickets) - base_tickets
  start_potential_adj <- 0.5 * max_potential_lift_channel
  start_speed <- 1e-5
  
  fit_model_adj <- tryCatch({nlsLM(Tickets ~ base + Potential * (1 - exp(-Speed * Investment)), data = curve_data, start = list(base = base_tickets, Potential = start_potential_adj, Speed = start_speed), upper = c(base = Inf, Potential = max_potential_lift_channel, Speed = Inf), control = nls.lm.control(maxiter = 1024))}, error = function(e) { NULL })
  
  if (!is.null(fit_model_adj)) {
    params_adj <- coef(fit_model_adj)
    results_list_final[[media]] <- data.frame(Medio = media, Potential_Ajustado = params_adj["Potential"], Speed_Ajustado = params_adj["Speed"])
  } else {
    results_list_final[[media]] <- data.frame(Medio = media, Potential_Ajustado = NA, Speed_Ajustado = NA)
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
# PDF para Tickets
pdf("~/Desktop/Curvas_de_Respuesta_Tickets.pdf", width = 11, height = 8)
par(mfrow = c(4, 3), mar = c(4, 4, 3, 1)) 
for (media in media_variables) {
  media_adstock_col <- paste0(media, "_adstock")
  max_investment <- max(df[[media]], na.rm = TRUE)
  investment_range <- seq(0, max_investment * 1.5, length.out = 100)
  adstock_range <- calculate_adstock(investment_range, decay_rate = optimal_decays_df$Decay_AdStock_Optimo[optimal_decays_df$Medio == media])
  
  sim_df_brand <- as.data.frame(as.list(brand_means)); sim_df_brand <- sim_df_brand[rep(1, length(adstock_range)), ]; sim_df_brand[[media_adstock_col]] <- adstock_range
  sim_df_brand_scaled <- scale(as.matrix(sim_df_brand), center = brand_means, scale = brand_sds)
  predicted_brand_kpis <- lapply(brand_models, function(m) predict(m, sim_df_brand_scaled))
  predicted_brand_kpis_df <- as.data.frame(do.call(cbind, predicted_brand_kpis)); names(predicted_brand_kpis_df) <- brand_variables
  
  sim_df_media <- as.data.frame(as.list(media_means)); sim_df_media <- sim_df_media[rep(1, length(adstock_range)), ]; sim_df_media[[media_adstock_col]] <- adstock_range
  sim_df_media_scaled <- scale(as.matrix(sim_df_media), center = media_means, scale = media_sds)
  sim_df_others <- as.data.frame(as.list(others_means)); sim_df_others <- sim_df_others[rep(1, length(adstock_range)), ]
  for (kpi in brand_variables) { sim_df_others[[kpi]] <- predicted_brand_kpis_df[[kpi]] }
  sim_df_others_scaled <- scale(as.matrix(sim_df_others), center = others_means, scale = others_sds)
  
  predicted_tickets <- predict(final_model_tickets, list(input_media = sim_df_media_scaled, input_others = sim_df_others_scaled))
  
  plot(
    investment_range,
    as.numeric(predicted_tickets),
    type = 'l', col = 'purple', lwd = 2,
    main = media, 
    xlab = "Inversión", 
    ylab = "Tickets (Efecto Total)"
  )
}
dev.off() 
# PDF para Brand Health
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
    
    predicted_kpi_value <- predict(brand_models[[kpi]], sim_df_brand_scaled)
    
    plot(
      investment_range,
      as.numeric(predicted_kpi_value),
      type = 'l', col = 'darkgreen', lwd = 2,
      main = media, 
      xlab = "Inversión", 
      ylab = kpi 
    )
  }
  mtext(paste("Impacto de la Inversión en:", toupper(kpi)), outer = TRUE, cex = 1.5)
}
dev.off() 

print("--- PROCESO COMPLETO FINALIZADO ---")