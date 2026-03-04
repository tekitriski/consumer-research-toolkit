utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "items"))

#' @name summarize_open_response
#' @title Resumen de respuestas abiertas con frecuencias ponderadas
#' @description Procesa respuestas de texto abierto (incluyendo multiples respuestas separadas por ";"),
#'   calculando frecuencias y porcentajes ponderados para cada valor unico encontrado.
#'
#' @details Esta funcion es util para analizar respuestas abiertas o preguntas de "seleccion multiple"
#'   donde las respuestas estan concatenadas en un solo campo. Divide las respuestas por el
#'   delimitador **";"**, limpia los espacios en blanco y calcula estadisticas para cada valor unico.
#'   La suma de los porcentajes (\code{pct}) puede superar el 100\% ya que cada fila puede contribuir a
#'   múltiples categorías.
#'
#' @param data Dataframe que contiene los datos.
#' @param col_name Nombre de la columna con las respuestas abiertas/multiples (como cadena).
#' @param weight_col Nombre de la columna de ponderacion (como cadena), \code{FALSE} para conteos simples,
#'   o \code{TRUE} (default) para usar la columna 'weight' (asumiendo que existe).
#' @param data_filter Expresión de filtro para subconjuntos de datos (opcional, como cadena).
#' @param verbose Si \code{TRUE} (default), imprime el resultado y estadísticas resumen.
#'
#' @return Un tibble **invisible** con las columnas:
#' \describe{
#'   \item{col_name (original)}{Valores unicos encontrados.}
#'   \item{group_n}{Conteo de ocurrencias de cada valor (frecuencia bruta).}
#'   \item{group_w}{Suma ponderada de ocurrencias.}
#'   \item{pct}{Porcentaje ponderado (\code{group_w} / peso_total * 100).}
#' }
#'
#' @examples
#' \dontrun{
#' Datos de ejemplo con respuestas multiples
#' respuestas <- data.frame(
#'  id = 1:5,
#'  animo = c(
#'    "feliz;contento",
#'    "triste",
#'    "feliz;emocionado",
#'    "neutral",
#'    "triste;preocupado"
#'  ),
#'  weight = c(1.2, 0.8, 1.5, 1.0, 0.5)
#' )
#'
#' # Analisis basico con ponderacion por 'weight'
#' summarize_open_response(respuestas, "animo", weight_col = "weight")
#'
#' # Sin ponderacion (conteo simple)
#' summarize_open_response(respuestas, "animo", weight_col = FALSE)
#'
#' # Con filtro previo
#' summarize_open_response(respuestas, "animo", data_filter = "weight > 1", weight_col = "weight")
#' }
#'
#' @importFrom dplyr pull arrange desc mutate filter group_by summarise n
#' @importFrom stringr str_split str_trim
#' @importFrom purrr discard
#' @importFrom tibble tibble
#' @importFrom tidyr unnest
#' @importFrom rlang sym
#'
#' @export
summarize_open_response <- function(data, col_name, weight_col = TRUE,
                                    data_filter = NULL, verbose = TRUE) {

  # Filtro si es necesario
  data <- apply_filter(data, data_filter) # Asumiendo que apply_filter está disponible

  # Columna de peso
  weight_data <- prepare_weights(data, weight_col) # Asumiendo que prepare_weights está disponible
  data <- weight_data$data
  weight_col <- weight_data$weight_col

  # Filtro filas con valores válidos en col_name ANTES de contar
  data <- data[!is.na(data[[col_name]]) & data[[col_name]] != "", ]

  # Ponderado total
  weight_t <- sum(data[[weight_col]])
  count_t <- nrow(data)

  # Valores unicos
  values <- data %>%
    dplyr::pull(!!sym(col_name)) %>%
    stringr::str_split(";") %>%
    unlist() %>%
    stringr::str_trim() %>%
    purrr::discard(~ .x == "" | is.na(.x)) %>%
    unique()

  if (length(values) == 0) {
    warning("No se encontraron valores validos en ", col_name)
    return(tibble::tibble())
  }

  # Proceso datos para calcular frecuencias y porcentajes
  expanded <- data %>%
    dplyr::mutate(
      items = stringr::str_split(!!sym(col_name), ";")
    ) %>%
    tidyr::unnest(items) %>%
    dplyr::mutate(items = stringr::str_trim(items)) %>%
    dplyr::filter(items != "", !is.na(items))

  # Agrupo y resumo
  result <- expanded %>%
    dplyr::group_by(items) %>%
    dplyr::summarise(
      group_n = dplyr::n(),
      group_w = sum(!!sym(weight_col), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      pct = (group_w / weight_t) * 100,
      items = factor(items, levels = items[order(-pct)])
    ) %>%
    dplyr::arrange(dplyr::desc(pct))

  # Cambiar el nombre para que el grafico tome la columna deseada
  names(result)[1] <- col_name

  # Imprimir resumen
  if (verbose) {
    print(result, n = Inf)
    cat("\nPonderado total:", round(weight_t, 2))
    cat("\nTotal de observaciones (filas):", count_t)
    cat("\nSuma del porcentaje:", round(sum(result$pct, na.rm = TRUE), 1),
        " (Puede ser > 100% debido a respuestas múltiples)")
    cat("\n\nValores unicos:\n", paste(sort(values), collapse = ", "), "\n")
  }

  invisible(result)
}
