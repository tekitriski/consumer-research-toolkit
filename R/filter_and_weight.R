utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w"))

#' Aplica un filtro opcional a un data frame.
#'
#' @description
#' Esta es una función auxiliar utilizada internamente por otras funciones
#' (ej., `summarize_categorical_pct`) para aplicar condiciones de filtro
#' a un data frame. Utiliza `dplyr::filter` y evaluación tidy. La expresión
#' del filtro debe ser una cadena de caracteres que pueda convertirse en
#' una expresión lógica válida (ej., `"edad > 30"`).
#'
#' @param data Un data frame a ser procesado.
#' @param data_filter Una cadena de caracteres opcional que especifica una
#'   condición de filtro de `dplyr` (ej., `"edad > 30"` o `"categoria == 'A'"`).
#'   Si es `NULL`, no se aplica ningún filtro.
#' @return El data frame filtrado, o el data frame original si `data_filter` es `NULL`.
#' @keywords internal
#' @importFrom dplyr filter
#' @importFrom rlang parse_expr
apply_filter <- function(data, data_filter = NULL) {
  if (!is.null(data_filter)) {
    data <- dplyr::filter(data, !!rlang::parse_expr(data_filter))
  }
  return(data)
}

#' Preparar pesos para análisis de datos
#'
#' @description
#' Esta función gestiona la especificación de columnas de pesos para conjuntos de datos,
#' proporcionando opciones flexibles de entrada y manejo adecuado de errores para operaciones con pesos.
#'
#' @param data Un data frame que contiene el conjunto de datos a analizar.
#' @param weight_col Especificación de pesos. Puede ser uno de:
#'   \itemize{
#'     \item{\code{NULL} (se trata como \code{TRUE})}
#'     \item{Lógico (\code{TRUE}/\code{FALSE}): \code{TRUE} para usar la columna 'weight' existente, \code{FALSE} para pesos uniformes}
#'     \item{Carácter: puede ser \code{"TRUE"}/\code{"FALSE"} (convertido a lógico) o un nombre de columna}
#'   }
#'
#' @return Una lista con dos elementos:
#'   \item{data}{El data frame modificado (con \code{weight=1} añadido si \code{weight_col=FALSE})}
#'   \item{weight_col}{El nombre de la columna de pesos a usar (siempre como cadena de texto)}
#'
#' @details La función realiza las siguientes operaciones según la entrada:
#' \enumerate{
#'   \item{Para entrada \code{NULL}: lo trata como \code{TRUE}}
#'   \item{Para entrada carácter: convierte \code{"TRUE"}/\code{"FALSE"} a lógico, en otro caso verifica que exista la columna}
#'   \item{Para \code{TRUE}: verifica que exista la columna 'weight'}
#'   \item{Para \code{FALSE}/\code{NA}: añade columna \code{weight=1}}
#' }
#'
#' @examples
#' \dontrun{
#' # Usando columna weight existente
#' df <- data.frame(x = 1:3, weight = c(1, 2, 1))
#' prepare_weights(df, TRUE)
#'
#' # Usando pesos uniformes
#' df <- data.frame(x = 1:3)
#' prepare_weights(df, FALSE)
#'
#' # Especificando columna personalizada
#' df <- data.frame(x = 1:3, pesos_personalizados = c(1, 2, 1))
#' prepare_weights(df, "pesos_personalizados")
#' }
#' @keywords internal
prepare_weights <- function(data, weight_col) {

  if (is.null(weight_col)) weight_col <- TRUE

  # Si el ponderador es character
  if (is.character(weight_col)) {
    if (toupper(weight_col) %in% c("TRUE", "FALSE")) {
      weight_col <- as.logical(toupper(weight_col))
    }
    else {
      if (weight_col %in% names(data)) {
        return(list(data = data, weight_col = weight_col))
      } else {
        stop("Specified weight column '", weight_col, "' not found")
      }
    }
  }

  # si es logico
  if (is.logical(weight_col)) {
    if (isTRUE(weight_col)) {
      if (!"weight" %in% names(data)) {
        stop("weight_col = TRUE but no 'weight' column found")
      }
      return(list(data = data, weight_col = "weight"))
    } else {
      data$weight <- 1
      return(list(data = data, weight_col = "weight"))
    }
  }

  # Fallback si hay error
  stop("weight_col must be either:",
       "\n- TRUE (use 'weight' column)",
       "\n- FALSE (use uniform weights)",
       "\n- A column name string")
}

########################################
# ---- Importar o llamar una fuente ----
########################################

#' @title Verifica disponibilidad de una fuente
#' @description Verifica si una fuente específica está disponible.
#'
#' @param font_name El nombre de la fuente a verificar (por defecto "Neo Sans Intel").
#' @return Un valor lógico: \code{TRUE} si la fuente está disponible, \code{FALSE} en caso contrario.
#' @keywords internal
#' @importFrom extrafont fonts
check_font <- function(font_name = "Neo Sans Intel") {
  if (!requireNamespace("extrafont", quietly = TRUE)) {
    stop("The 'extrafont' package is required. Please install it first.")
  }

  fonts <- extrafont::fonts()

  if (font_name %in% fonts) {
    message("Font is available: ", font_name)
    return(TRUE)
  } else {
    message("Font not found. Run extrafont::font_import() in an interactive session.")
    return(FALSE)
  }
}

#' Asegura que una fuente esté instalada e importada
#'
#' @description Función auxiliar para asegurar que la fuente esté disponible para gráficos.
#'
#' @param font_name La fuente a asegurar (por defecto "Neo Sans Intel").
#' @keywords internal
#' @importFrom extrafont loadfonts fonts font_import
ensure_font_installed <- function(font_name = "Neo Sans Intel") {

  if (!requireNamespace("extrafont", quietly = TRUE)) {
    warning("Cannot ensure font availability because 'extrafont' package is not installed.")
    return(invisible(FALSE))
  }

  suppressMessages(
    suppressWarnings(
      extrafont::loadfonts()
    )
  )

  available_fonts <- extrafont::fonts()

  # Si la fuente no está, importar
  if (!(font_name %in% available_fonts)) {
    message(paste("Font", font_name, "not found. Importing fonts..."))

    # Ocultar todos los messages y warnings generados por extrafont::font_import()
    suppressMessages(
      suppressWarnings(
        extrafont::font_import(prompt = FALSE)
      )
    )

    # Recargar fuentes (también suprimido)
    suppressMessages(
      suppressWarnings(
        extrafont::loadfonts()
      )
    )
    message("Fonts imported. Please restart R if you still don't see the font.")
  } else {
    message(paste("Font", font_name, "is already available."))
  }
  return(invisible(TRUE))
}
