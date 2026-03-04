utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "group_n"))

# -------------------------------------------------------------------------
# CÁLCULO DE PORCENTAJE PONDERADO
# -------------------------------------------------------------------------

#' @title Calcular porcentaje ponderado por grupo
#' @description Calcula el porcentaje ponderado (`pct`) por un grupo categórico
#' (col_name) usando una columna de peso (weight_col) y el peso total.
#'
#' @param data Un dataframe que contiene los datos.
#' @param col_name Nombre de la columna categórica para agrupar.
#' @param weight_col Nombre de la columna de ponderación.
#' @param total_weight Valor del peso total para cálculo de porcentajes.
#' @return Un dataframe con las columnas: grupo categórico, peso del grupo (`group_w`),
#'         conteo de observaciones (`group_n`) y porcentaje (`pct`).
#' @importFrom dplyr group_by across all_of summarise n mutate
#' @importFrom rlang sym
#' @keywords internal
calculate_pct <- function(data, col_name, weight_col, total_weight) {
  data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(col_name))) %>%
    dplyr::summarise(
      group_w = sum(!!rlang::sym(weight_col)),
      group_n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(pct = (group_w / total_weight) * 100)
}

# -------------------------------------------------------------------------
# ORDEN Y FILTRO DE GRÁFICA
# -------------------------------------------------------------------------

#' @title Aplicar orden y filtros de gráfica
#' @description Aplica filtros basados en la expresión \code{graph_filter} y
#' ordena los niveles del factor según \code{x_order} o por porcentaje descendente.
#'
#' @param data Dataframe con los datos resumidos (debe contener la columna `pct`).
#' @param col_name Nombre de la columna categórica.
#' @param x_order Vector con orden personalizado para los niveles del factor (opcional).
#' @param graph_filter Expresión de filtro para aplicar *después* del resumen, ej: "pct > 10".
#' @return Dataframe filtrado y/o con los niveles del factor ordenados.
#' @importFrom dplyr filter mutate arrange desc
#' @importFrom rlang sym parse_expr
#' @keywords internal
apply_graph_order <- function(data, col_name, x_order = NULL, graph_filter = NULL) {
  if (!is.null(graph_filter)) {
    data <- data %>% dplyr::filter(!!rlang::parse_expr(graph_filter))
  }

  if (!is.null(x_order)) {
    data <- data %>%
      dplyr::mutate(!!rlang::sym(col_name) := factor(!!rlang::sym(col_name), levels = x_order))
  } else {
    # Orden descendente por 'pct' si no hay orden personalizado
    data <- data %>%
      dplyr::arrange(dplyr::desc(pct)) %>%
      dplyr::mutate(!!rlang::sym(col_name) := factor(
        as.character(!!rlang::sym(col_name)),
        levels = unique(as.character(!!rlang::sym(col_name)))
      ))
  }

  return(data)
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL
# -------------------------------------------------------------------------

#' @title Resumen de datos categóricos con porcentajes ponderados
#' @description **Función principal** que calcula porcentajes ponderados por categorías.
#' Aplica filtros de datos, calcula los porcentajes, aplica filtros de gráfica, y
#' ordena los resultados para su posterior visualización.
#'
#' @param data Dataframe de entrada con los datos.
#' @param col_name Nombre de la columna categórica a resumir.
#' @param weight_col Nombre de la columna de ponderación. Usa \code{TRUE} para usar conteos simples (ponderación = 1).
#' @param data_filter Expresión de filtro para los datos, ej: "variable == 'valor'" (opcional).
#' @param x_order Orden personalizado para los niveles de la columna categórica (opcional).
#' @param graph_filter Expresión de filtro para la gráfica, ej: "pct > 5" (opcional).
#' @param verbose Si \code{TRUE} (default), imprime el resultado y estadísticas resumen (peso y conteo total).
#' @return Un dataframe invisible con los resultados: \code{col_name}, \code{group_w}, \code{group_n}, \code{pct}.
#' @examples
#' \dontrun{
#' # Datos de ejemplo
#' test_data <- data.frame(
#'  category = c("A", "B", "A", "C", "B", "A"),
#'  weight = c(1.2, 3.4, 2.1, 0.5, 1.7, 2.0)
#' )
#'
#' # Uso básico (usa la columna 'weight' por defecto)
#' summarize_categorical_pct(test_data, "category", weight_col = "weight")
#'
#' # Usando conteos simples (weight_col = TRUE)
#' summarize_categorical_pct(test_data, "category", weight_col = TRUE)
#'
#' # Con filtro y orden personalizado
#' summarize_categorical_pct(
#'  test_data,
#'  "category",
#'  weight_col = "weight",
#'  data_filter = "weight > 1",
#'  x_order = c("C", "B", "A")
#' )
#'
#' # Filtrado de gráfica (solo muestra categorías con > 30%)
#' summarize_categorical_pct(
#'  test_data,
#'  "category",
#'  weight_col = "weight",
#'  graph_filter = "pct > 30"
#' )
#' }
#' @importFrom dplyr filter mutate arrange desc
#' @importFrom rlang sym parse_expr
#' @export
summarize_categorical_pct <- function(data, col_name, weight_col = TRUE,
                                      data_filter = NULL, x_order = NULL,
                                      graph_filter = NULL, verbose = TRUE) {

  # Filtro a los datos de entrada
  data <- apply_filter(data, data_filter)

  # Ponderador
  weight_data <- prepare_weights(data, weight_col)
  data <- weight_data$data
  weight_col <- weight_data$weight_col

  # Ponderado total
  total_weight <- sum(data[[weight_col]])
  total_n <- nrow(data)

  # Porcentajes
  result <- calculate_pct(data, col_name, weight_col, total_weight)

  # Orden y filtro de gráfica
  result <- apply_graph_order(result, col_name, x_order, graph_filter)

  if (verbose) {
    cat("--- Resumen de Categorías ---\n")
    print(result, n = Inf)
    cat("\n--- Estadísticas ---\n")
    cat("Ponderado total:", round(total_weight, 2), "\n")
    cat("Total de observaciones:", total_n, "\n")
    cat("Porcentaje total resumido:", round(sum(result$pct, na.rm = TRUE), 1), "%\n")
    cat("---------------------------\n")
  }

  invisible(result)
}
