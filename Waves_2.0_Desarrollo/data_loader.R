# Fichero: data_loader.R

library(readxl)
library(dplyr)

#' Carga todas las hojas de la plantilla MMM desde un fichero Excel.
#'
#' @param excel_path Ruta al fichero .xlsx.
#'
#' @return Una lista con los siguientes data.frames:
#'         - metadata: Hoja "Metadata".
#'         - full_data: Hoja "Data_full".
#'         - media_params: Hoja "Media_parameters".
#'         - model_output: Hoja "Modelliing_output".
#'         - template_response_curves: Hoja "Response Curves" (datos precargados).
#'         - all_params: Un data.frame procesado con todos los parámetros unidos por canal y MMM.
#'
load_mmm_project <- function(excel_path) {
  
  # --- 1. Leer TODAS las hojas del fichero Excel ---
  # Asegúrate de que los nombres de las hojas ("sheet") coinciden con los de tu fichero.
  df_metadata       <- read_excel(excel_path, sheet = "Metadata")
  df_full_data      <- read_excel(excel_path, sheet = "Data_full")
  df_media_params   <- read_excel(excel_path, sheet = "Media_parameters")
  df_model_output   <- read_excel(excel_path, sheet = "Modelliing_output")
  df_response_curves <- read_excel(excel_path, sheet = "Response Curves")
  
  # --- 2. Procesar y unir los parámetros (lógica que ya teníamos) ---
  media_coeffs <- df_model_output %>%
    filter(grepl("^M_", Variable)) %>%
    mutate(media_channel = sub("_Spend$", "", Variable)) %>%
    select(MMM, media_channel, beta = Coefficient)
  
  df_all_params <- df_media_params %>%
    left_join(media_coeffs, by = c("MMM", "media_channel"))
  
  # --- 3. Devolver todos los data.frames en una lista nombrada ---
  return(list(
    "metadata" = df_metadata,
    "full_data" = df_full_data,
    "media_params" = df_media_params,
    "model_output" = df_model_output,
    "template_response_curves" = df_response_curves,
    "all_params" = df_all_params
  ))
}