# ---- helper_functions.R ----

library(shiny)

#' Genera una tabla inicial de metadatos a partir de un dataframe.
#' Incluye el nombre, tipo, rol sugerido y formato por defecto para cada variable.
#'
#' @param df El dataframe cargado por el usuario.
#' @return Un dataframe de metadatos.
generar_metadata_inicial <- function(df) {
  
  nombres <- names(df)
  
  # Usamos purrr::map_chr para garantizar que el resultado sea un vector de caracteres
  tipos <- purrr::map_chr(df, function(col) paste(class(col), collapse = ", "))
  
  roles_sugeridos <- sapply(nombres, function(nombre) {
    nombre_lower <- tolower(nombre)
    if (grepl("date|fecha|dia", nombre_lower)) {
      return("Variable de Fecha")
    } else if (grepl("sales|ventas|revenue|target", nombre_lower)) {
      return("Variable Dependiente")
    } else if (grepl("spend|cost|gasto|inversion|tv|radio|facebook|digital", nombre_lower)) {
      return("Canal de Media")
    } else {
      return("Variable de Contexto") # Rol por defecto
    }
  })
  
  metadata_df <- data.frame(
    variable = nombres,
    tipo_dato = tipos,
    rol = roles_sugeridos,
    formato_visual = "Automático", # Nueva columna para el formato
    stringsAsFactors = FALSE
  )
  
  return(metadata_df)
}


#' Formatea un valor numérico según las especificaciones del usuario.
#'
#' @param valor El vector numérico a formatear.
#' @param formato_visual La regla de formato (ej: "Número Entero").
#' @param formato_regional El estilo regional ("EU" o "EN").
#' @return Un vector de caracteres con los números formateados.
formatear_valor <- function(valor, formato_visual, formato_regional = "EN") {
  
  if (!is.numeric(valor)) return(valor) # No formatear si no es numérico
  
  # Definimos los separadores según el formato regional
  big.mark <- if (formato_regional == "EN") "," else "."
  decimal.mark <- if (formato_regional == "EN") "." else ","
  
  # Aplicamos el formato visual
  switch(formato_visual,
         "Número Entero" = formatC(round(valor, 0), format = "f", digits = 0, big.mark = big.mark),
         "Número con 2 Decimales" = formatC(valor, format = "f", digits = 2, big.mark = big.mark, decimal.mark = decimal.mark),
         "Porcentaje" = paste0(formatC(valor * 100, format = "f", digits = 1, big.mark = big.mark, decimal.mark = decimal.mark), "%"),
         # Por defecto (Automático), devolvemos el número con un formato genérico
         format(valor, big.mark = big.mark, decimal.mark = decimal.mark, scientific = FALSE)
  )
}# ---- helper_functions.R ----

