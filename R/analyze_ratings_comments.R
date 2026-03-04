utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "tipo", "grupo"))

#' @name analyze_ratings_comments
#' @aliases analyze_ratings_comments
#' @title Análisis de motivos asociados a calificaciones (Comentarios Abiertos)
#'
#' @description
#' Analiza comentarios o respuestas abiertas asociadas a calificaciones categóricas.
#' Clasifica las calificaciones en grupos positivos/negativos según palabras clave
#' especificadas y calcula las frecuencias ponderadas de los motivos mencionados.
#'
#' @param data Data frame con los datos de entrada.
#' @param rating_col Nombre de la columna que contiene las calificaciones categóricas (ej. "satisfaccion").
#' @param col_name Nombre de la columna que contiene los comentarios/respuestas abiertas (ej. "motivos").
#' @param weight_col Configuración de ponderación:
#' \itemize{
#'   \item \code{TRUE} (default): La función intentará usar una columna llamada 'weight'.
#'   \item \code{FALSE}: No se aplica ponderación (usa conteo bruto).
#'   \item Nombre de columna (\code{character}): Usa la columna especificada como ponderador.
#' }
#' @param data_filter Expresión para filtrar datos antes del análisis (opcional, ej. "weight > 0.5").
#' @param positive_keywords Vector de strings con las calificaciones que se consideran positivas (ej. c("Excelente", "Buena")).
#' @param negative_keywords Vector de strings con las calificaciones que se consideran negativas (ej. c("Mala", "Pésima")).
#'
#' @details
#' La función utiliza \code{summarize_open_response} internamente para manejar respuestas
#' múltiples (separadas por ";") y calcular el porcentaje ponderado por motivo.
#'
#' \strong{Flujo de Análisis:}
#' \enumerate{
#'   \item Aplica \code{data_filter} a los datos de entrada.
#'   \item Prepara la columna de ponderación (\code{weight_col}).
#'   \item Clasifica las calificaciones de \code{rating_col} en los grupos "positivo" o "negativo" usando las palabras clave.
#'   \item Analiza por separado los comentarios (\code{col_name}) para cada calificación clasificada.
#'   \item Consolida los resultados, añadiendo las columnas de clasificación (\code{tipo} y \code{grupo}).
#' }
#'
#' \strong{Nota sobre Exclusiones:}
#' Las calificaciones que no coincidan con \code{positive_keywords} ni con \code{negative_keywords} se ignoran.
#' Los comentarios vacíos o nulos se excluyen automáticamente por la función interna.
#'
#' @return
#' Un \code{tibble} invisible con los resultados consolidados. Las columnas son:
#' \describe{
#'   \item{\code{[col_name]}}{Motivo/comentario (factor ordenado por frecuencia)}
#'   \item{\code{group_n}}{Conteo bruto de ocurrencias del motivo}
#'   \item{\code{group_w}}{Suma ponderada de ocurrencias del motivo}
#'   \item{\code{pct}}{Porcentaje ponderado (basado en el total del grupo)}
#'   \item{\code{tipo}}{Calificación específica (ej. "Excelente")}
#'   \item{\code{grupo}}{Clasificación general ("positivo" o "negativo")}
#' }
#' Imprime un resumen de la tabla consolidada en la consola.
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo
#' encuesta <- data.frame(
#'  satisfaccion = c("Excelente", "Buena", "Mala", "Excelente", "Regular"),
#'  comentarios = c(
#'    "rapidez;amabilidad",
#'    "amabilidad",
#'    "demora;falta de informacion",
#'    "personal capacitado",
#'    "respuesta lenta"
#'  ),
#'  weight = c(1.2, 0.8, 1.5, 1.0, 0.5)
#' )
#'
#' # Analisis basico usando la columna 'weight'
#' analyze_ratings_comments(
#'  encuesta,
#'  rating_col = "satisfaccion",
#'  col_name = "comentarios",
#'  weight_col = "weight"
#' )
#'
#' # Personalizacion de categorias y sin ponderación
#' analyze_ratings_comments(
#'  encuesta,
#'  rating_col = "satisfaccion",
#'  col_name = "comentarios",
#'  weight_col = FALSE,
#'  positive_keywords = c("Excelente"),
#'  negative_keywords = c("Mala", "Regular")
#' )
#'
#'}
#'
#' @importFrom magrittr %>%
#' @importFrom purrr map_dfr
#' @importFrom dplyr tibble bind_rows
#' @export
analyze_ratings_comments <- function(data, weight_col = TRUE, rating_col, col_name, data_filter = NULL,
                                     positive_keywords = c("Excelente", "Buena", "Positiva"),
                                     negative_keywords = c("Regular", "Mala", "Pésima", "Negativa")) {

  # Aplicar filtro si es necesario
  data <- apply_filter(data, data_filter)
  if (nrow(data) == 0) {
    message("No data after apply_filter in analyze_ratings_comments.")
    return(invisible(dplyr::tibble()))
  }

  # Procesar columna de peso
  weight_data <- prepare_weights(data, weight_col)
  data <- weight_data$data
  weight_col <- weight_data$weight_col


  # Determinar las calificaciones positivas y negativas
  data[[rating_col]] <- factor(data[[rating_col]])

  positive_ratings <- levels(data[[rating_col]])[levels(data[[rating_col]]) %in% positive_keywords]
  negative_ratings <- levels(data[[rating_col]])[levels(data[[rating_col]]) %in% negative_keywords]

  # Procesar calificaciones positivas y negativas
  process_group <- function(ratings, tipo) {
    purrr::map_dfr(ratings, ~ {
      group_data <- data[data[[rating_col]] == .x, ]
      if (nrow(group_data) == 0) return(NULL)

      cat(paste(" ------>", .x, "\n"))

      result <- summarize_open_response(
        group_data,
        col_name,
        weight_col)

      if (nrow(result) > 0) {
        result$tipo <- .x
        result$grupo <- tipo
      }
      result
    })
  }

  all_results <- list(
    positive = if (length(positive_ratings) > 0) process_group(positive_ratings, "positivo"),
    negative = if (length(negative_ratings) > 0) process_group(negative_ratings, "negativo")
  )

  # Combinar y mostrar los resultados
  rating_results <- dplyr::bind_rows(all_results)

  if (nrow(rating_results) > 0) {
    cat("--------------- Resultados Consolidados -----------------\n")
    print(rating_results, n = Inf)
    cat("-------------------------------------------------------\n")
  } else {
    message("No se encontraron comentarios validos en las calificaciones especificadas.")
  }

  invisible(rating_results)
}
