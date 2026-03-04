utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "label1", "product1", "label2", "product2"))

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA: CÁLCULO DE FLUJO PONDERADO
# -------------------------------------------------------------------------

#' @title Calcular el flujo ponderado entre dos columnas
#' @description
#' Función auxiliar que cuenta las combinaciones únicas de dos columnas (origen y destino)
#' usando la columna de ponderación y calcula el porcentaje de ese flujo respecto al total general.
#'
#' @param data Data frame de entrada.
#' @param col1 Nombre de la columna de origen (como cadena, ej. "etapa1").
#' @param col2 Nombre de la columna de destino (como cadena, ej. "etapa2").
#' @param weight_col Nombre de la columna de ponderación (como cadena).
#' @param weight_t Ponderado total de los datos.
#' @return Un tibble con el flujo de datos entre \code{col1} y \code{col2}.
#' @importFrom dplyr count filter mutate select
#' @importFrom rlang sym
#' @keywords internal
calculate_flow <- function(data, col1, col2, weight_col, weight_t) {
  data %>%
    dplyr::count(!!sym(col1), !!sym(col2), wt = !!sym(weight_col), name = "weight") %>%
    dplyr::filter(weight > 0) %>%
    dplyr::mutate(pct = round((weight / weight_t) * 100, 2)) %>%
    dplyr::select(
      label1 = !!col1, # Etiqueta de la categoría (valor de col1)
      product1 = !!col1, # Columna de origen (nombre de col1)
      label2 = !!col2, # Etiqueta de la categoría (valor de col2)
      product2 = !!col2, # Columna de destino (nombre de col2)
      pct
    )
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL: PREPARACIÓN SANKEY
# -------------------------------------------------------------------------

#' @title Preparar datos para diagrama Sankey (Múltiples Pares)
#' @description
#' Función principal que calcula los flujos ponderados para múltiples transiciones/pares
#' de columnas definidos en \code{pairs}, aplicando filtros y preparando el formato
#' necesario para la visualización en diagramas Sankey.
#'
#' @param data Data frame con los datos de entrada.
#' @param pairs Lista de pares de columnas para análisis. Cada elemento debe ser:
#'  \itemize{
#'    \item Un vector de 4 elementos: \code{[col_origen, col_destino, etiqueta_origen, etiqueta_destino]}. Las etiquetas se usarán como prefijo en el nodo.
#'    \item O un vector de 2 elementos: \code{[col_origen, col_destino]}. Se usarán los nombres de columna como etiquetas por defecto.
#'  }
#' @param weight_col Configuración de ponderación:
#' \itemize{
#'   \item \code{TRUE} (default): La función intentará usar una columna llamada 'weight'.
#'   \item \code{FALSE}: Análisis no ponderado (conteo bruto).
#'   \item Nombre de columna (\code{character}): Usa la columna especificada como ponderador.
#' }
#' @param data_filter Expresión de filtro (como cadena) para subconjunto de datos (opcional).
#'
#' @details
#' La función itera sobre cada par en \code{pairs}, calcula el flujo y concatena los resultados.
#' La salida contiene tanto los nombres de las categorías (\code{label1}, \code{label2})
#' como los nombres de las columnas que definen el flujo (\code{product1}, \code{product2}).
#'
#' La salida está optimizada para ser la fuente de datos (links o enlaces) de paquetes
#' de visualización como \code{networkD3} o \code{plotly}.
#'
#' @return
#' Un \code{tibble} combinado con todos los flujos calculados. Las columnas son:
#' \describe{
#'   \item{\code{label1}}{Etiqueta de la categoría de origen (valor de la columna).}
#'   \item{\code{product1}}{Nombre de la columna de origen (ej. "etapa1").}
#'   \item{\code{label2}}{Etiqueta de la categoría de destino (valor de la columna).}
#'   \item{\code{product2}}{Nombre de la columna de destino (ej. "etapa2").}
#'   \item{\code{pct}}{Porcentaje ponderado del flujo respecto al peso total (\code{weight_t}).}
#' }
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo
#' transiciones <- data.frame(
#'  etapa1 = c("A", "A", "B", "C"),
#'  etapa2 = c("B", "C", "C", "A"),
#'  etapa3 = c("A", "B", "C", "A"),
#'  peso = c(10, 20, 15, 5)
#' )
#'
#' # Definir flujos con etiquetas personalizadas
#' pares_personalizados <- list(
#'  c("etapa1", "etapa2", "INICIO:", "SEGUIMIENTO:"),
#'  c("etapa2", "etapa3", "SEGUIMIENTO:", "FIN:")
#' )
#'
#' # Usar la función principal para calcular los flujos
#' flujos_sankey <- obtain_sankey(
#'  transiciones,
#'  pairs = pares_personalizados,
#'  weight_col = "peso"
#' )
#'
#' # Ejemplo de flujos sin etiquetas personalizadas
#' flujos_simples <- obtain_sankey(transiciones, pairs = list(c("etapa1", "etapa2")))
#'}
#'
#' @importFrom purrr map_int
#' @export
obtain_sankey <- function(data, data_filter = NULL, weight_col = TRUE, pairs) {

  # Aplicar filtro si es necesario
  data <- apply_filter(data, data_filter)

  # Procesar columna de peso
  weight_data <- prepare_weights(data, weight_col)
  data <- weight_data$data
  weight_col <- weight_data$weight_col

  # Obtener el ponderado total
  weight_t <- sum(data[[weight_col]])

  if (!all(purrr::map_int(pairs, length) %in% c(2,4))) {
    stop("Cada elemento en pairs debe contener 2 o 4 valores")
  }

  # Crear un df vacío para guardar los resultados
  df <- data.frame(label1 = character(),
                   product1 = character(),
                   label2 = character(),
                   product2 = character(),
                   pct = numeric(),
                   stringsAsFactors = FALSE)

  # Funcion para procesar el flujo para cada par de columnas
  results <- function(col1, col2, label1, label2) {
    products1 <- unique(data[[col1]])
    products2 <- unique(data[[col2]])
    for (product1 in products1) {
      for (product2 in products2) {
        sub_data <- data %>%
          filter(!!sym(col1) == product1, !!sym(col2) == product2)
        weight <- sum(sub_data[[weight_col]])
        pct <- round((weight / weight_t) * 100, 2)
        if (pct > 0.0) {
          cat(label1, product1, "[", toString(pct), "]", label2, product2, "\n")
          # Añadir cada resultado al df
          df <<- rbind(df,
                       data.frame(label1 = label1,
                                  product1 = product1,
                                  label2 = label2,
                                  product2 = product2,
                                  pct = pct,
                                  stringsAsFactors = FALSE))
        }
      }
    }
    return(df)
  }

  # Variable para almacenar resultados finales
  final_df <- data.frame()

  # Iterar sobre la lista de pares
  for (par in pairs) {
    # Llamar a results para cada par y acumular resultados
    result_df <- results(par[[1]], par[[2]], par[[3]], par[[4]])
    final_df <- rbind(final_df, result_df)
  }
}
