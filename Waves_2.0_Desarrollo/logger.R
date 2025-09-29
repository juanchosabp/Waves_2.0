### Fichero: logger.R

library(googlesheets4)
library(dplyr)
library(tibble)

# --- Autenticación con Google (solo se hace una vez) ---
#gs4_auth(cache = ".secrets")

# --- ID de tu Hoja de Cálculo ---
LOG_SHEET_ID <- "19YDj9X_K--kHDoidssFRsrGY6mLAoPoQJiMK2p44JHE"

# --- Función que Escribe en el Google Sheet ---
log_activity <- function(user, session_token, event, details = NA, pais = NA, compania = NA) {
  
  if (is.null(user) || is.null(event)) {
    return(invisible(NULL))
  }
  
  log_entry <- tibble(
    Timestamp = Sys.time(),
    User = user,
    Session_Token = session_token,
    Event = event,
    Details = as.character(details),
    Country = as.character(pais),
    Business_unit = as.character(compania)
  )
  
  tryCatch({
    sheet_append(ss = LOG_SHEET_ID, data = log_entry, sheet = 1)
    cat("LOGGED:", paste(log_entry, collapse = " | "), "\n")
  }, error = function(e) {
    warning(paste("Error al escribir en Google Sheets:", e$message))
  })
  
  invisible(log_entry)
}