utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "group_n"))

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA: CÁLCULO DE PORCENTAJE POR ITEM (PIVOT)
# -------------------------------------------------------------------------

#' @title Calcular porcentajes para múltiples preguntas
#' @description Función auxiliar que transforma los datos de formato ancho a largo
#' y calcula porcentajes ponderados por pregunta y valor de calificación.
#'
#' @param data Dataframe de entrada (ya filtrado y con pesos listos).
#' @param col_name Prefijo común de las columnas de preguntas a analizar (ej. "pregunta_").
#' @param weight_col Nombre de la columna de ponderación (ya resuelto).
#' @param total_weight Valor del peso total de las observaciones.
#' @return Un \code{tibble} con la distribución de respuestas en formato largo.
#'
#' @importFrom dplyr select starts_with all_of group_by summarise n mutate arrange
#' @importFrom tidyr pivot_longer
#' @keywords internal
feedback_pct <- function(data, col_name, weight_col, total_weight) {

  data <- data %>%
    dplyr::select(dplyr::starts_with(col_name), dplyr::all_of(weight_col))

  data %>%
    tidyr::pivot_longer(
      cols = dplyr::starts_with(col_name),
      names_to = "variable",
      values_to = "rating_value"
    ) %>%
    dplyr::group_by(variable, rating_value) %>%
    dplyr::summarise(
      group_w = sum(.data[[weight_col]], na.rm = TRUE),
      group_n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(pct = (group_w / total_weight) * 100) %>%
    dplyr::arrange(variable, rating_value)
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL
# -------------------------------------------------------------------------

#' @title Análisis de feedback estructurado (Múltiples Items)
#' @description Función principal para procesar respuestas de encuestas estructuradas
#' (múltiples columnas/preguntas) que tienen el mismo prefijo. Realiza filtros,
#' calcula ponderaciones y resume las respuestas en un formato largo de porcentajes.
#'
#' @param data Data frame con los datos de la encuesta.
#' @param col_name Prefijo común de las columnas a analizar (ej. \code{"pregunta_"}).
#' @param weight_col Configuración de ponderación:
#' \itemize{
#'   \item \code{TRUE} (default): La función intentará usar una columna llamada 'weight'.
#'   \item \code{FALSE}: Análisis no ponderado (conteo bruto).
#'   \item Nombre de columna (\code{character}): Usa la columna especificada como ponderador.
#' }
#' @param data_filter Expresión para filtrar datos antes del análisis (opcional).
#' @param verbose Si \code{TRUE} (default), imprime resúmenes detallados y estadísticas.
#'
#' @return
#' Un \code{tibble} invisible con la distribución de respuestas en formato largo.
#' La estructura de las columnas es:
#' \describe{
#'   \item{\code{variable}}{Nombre de la pregunta/columna (ej. "pregunta_1")}
#'   \item{\code{rating_value}}{Categoría de respuesta (ej. 1, 2, 5)}
#'   \item{\code{group_w}}{Suma ponderada de las respuestas en esa categoría}
#'   \item{\code{group_n}}{Conteo bruto de las respuestas en esa categoría}
#'   \item{\code{pct}}{Porcentaje ponderado respecto al total general (\code{total_weight})}
#' }
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo
#' encuesta <- data.frame(
#'  pregunta_1 = c(5, 4, 3, 5),
#'  pregunta_2 = c(4, 4, 2, 3),
#'  weight = c(1.2, 0.8, 1.5, 1.0)
#' )
#'
#' # Uso basico (ponderado por 'weight')
#' summarize_visit_feedback(encuesta, "pregunta_")
#'
#' # Con filtro y sin ponderacion
#' summarize_visit_feedback(
#'  encuesta,
#'  "pregunta_",
#'  weight_col = FALSE,
#'  data_filter = "pregunta_1 > 3"
#' )
#' }
#'
#' @importFrom dplyr select starts_with all_of group_by summarise n mutate arrange
#' @export
summarize_visit_feedback <- function(data, col_name, data_filter = NULL,
                                     weight_col = TRUE, verbose = TRUE) {

  if (!any(startsWith(names(data), col_name))) {
    stop("No se encontraron columnas que comiencen con: ", col_name)
  }

  # Filtro si es necesario
  data <- apply_filter(data, data_filter)

  # Columna de peso
  weight_data <- prepare_weights(data, weight_col)
  data <- weight_data$data
  weight_col <- weight_data$weight_col

  # Ponderado total
  total_weight <- sum(data[[weight_col]])
  total_n <- nrow(data)

  # Validacion de peso total
  if (total_weight <= 0) {
    warning("El ponderado total es <= 0. Verifique los datos y la columna de peso.")
    return(invisible(NULL))
  }

  # Resultados
  result <- feedback_pct(data, col_name, weight_col, total_weight)

  if (verbose) {
    ## Resúmenes detallados
    cat("--- Resultados Detallados (por Pregunta y Valor) ---\n")
    print(result, n = Inf)

    cat("\n--- Totales Consolidados ---\n")
    cat("Ponderado total: ", round(total_weight, 2), "\n")
    cat("Observaciones: ", total_n, "\n")
    cat("Suma de todos los porcentajes: ", round(sum(result$pct, na.rm = TRUE), 1), "%\n", sep = "")

    cat("\n--- Distribución por Pregunta ---\n")
    print(
      result %>%
        dplyr::group_by(variable) %>%
        dplyr::summarise(
          total_pct = sum(pct, na.rm = TRUE),
          total_w = sum(group_w, na.rm = TRUE),
          total_n = sum(group_n, na.rm = TRUE)
        ) %>%
        dplyr::ungroup()
    )
    cat("--------------------------------------------------\n")
  }

  invisible(result)
}
