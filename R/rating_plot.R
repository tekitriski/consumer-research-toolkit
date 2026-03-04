utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "tipo"))

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 1: DIVISIÓN DE DATOS
# -------------------------------------------------------------------------

#' @title Dividir datos por tipo de calificación
#' @description Filtra el data frame de entrada en dos listas de tibbles: uno para
#' calificaciones consideradas positivas y otro para las negativas.
#'
#' @param data Data frame con los datos a procesar (debe contener \code{type_score}).
#' @param type_score Nombre de la columna que contiene las calificaciones (ej. "tipo").
#' @param positive_ratings Vector con las etiquetas de calificaciones consideradas positivas.
#' @param negative_ratings Vector con las etiquetas de calificaciones consideradas negativas.
#' @return Lista con dos componentes: \code{positive} (datos positivos) y \code{negative} (datos negativos).
#' @keywords internal
split_rating_data <- function(data, type_score = "tipo",
                              positive_ratings = c("Excelente", "Buena", "Positiva"),
                              negative_ratings = c("Regular", "Mala", "Pésima", "Negativa")) {

  if (!type_score %in% names(data)) {
    stop("Columna de calificacion no encontrada: ", type_score)
  }

  list(
    positive = data %>% dplyr::filter(.data[[type_score]] %in% positive_ratings),
    negative = data %>% dplyr::filter(.data[[type_score]] %in% negative_ratings)
  )
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 2: FILTRADO DE COLORES
# -------------------------------------------------------------------------

#' @title Obtener colores utilizados
#' @description Filtra un mapeo de colores para incluir solo las calificaciones presentes
#' en el subconjunto de datos.
#'
#' @param data Data frame (ya filtrado) con los datos a graficar.
#' @param color_map Mapeo de colores (vector nombrado) para las calificaciones disponibles.
#' @param type_score Nombre de la columna de calificación.
#' @return Vector de colores filtrado y ordenado según las calificaciones presentes en \code{data}.
#' @keywords internal
get_used_colors <- function(data, color_map, type_score = "tipo") {
  if (!type_score %in% names(data)) {
    stop("Columna de calificacion no encontrada: ", type_score)
  }

  # Obtener valores únicos y filtrar el mapeo de colores
  unique_ratings <- unique(data[[type_score]])
  color_map[names(color_map) %in% unique_ratings]
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 3: CONSTRUCCIÓN DEL GRÁFICO BASE
# -------------------------------------------------------------------------

#' @title Construir gráfico de barras de calificaciones
#' @description Crea el objeto ggplot de barras horizontales, ordenando el eje Y por
#' el porcentaje (pct) y aplicando escalas y etiquetas.
#'
#' @param data Data frame (filtrado) con los datos y porcentajes.
#' @param used_colors Vector de colores a usar en el gráfico.
#' @param col_name Nombre de la columna categórica principal (eje Y).
#' @param limit Límite máximo del eje X (porcentaje, ej. \code{100}).
#' @param y_scale Intervalo entre breaks del eje X (ej. \code{20}).
#' @param type_score Nombre de la columna de calificación (usada para el relleno).
#' @param font_size Tamaño base de la fuente para el eje.
#' @return Objeto ggplot con el gráfico de barras horizontal listo para mostrar.
#' @keywords internal
build_rating_plot <- function(data, used_colors, col_name, limit = 100, y_scale = 20,
                              type_score = "tipo", font_size) {

  limit <- as.numeric(limit)
  y_scale <- as.numeric(y_scale)

  # Crear gráfico de barras agrupadas horizontal
  ggplot(data, aes(x = reorder(.data[[col_name]], pct), y = pct, fill = .data[[type_score]])) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.9), width = 0.7) +
    labs(x = "", y = "Porcentaje (%)", fill = "Calificación") +
    theme_classic() +
    theme(
      axis.title.x = element_text(size = 12, family = "Neo Sans Intel", margin = margin(t = 15)),
      axis.title.y = element_text(size = 12, family = "Neo Sans Intel", margin = margin(r = 15)),
      axis.text = element_text(size = font_size, family = "Neo Sans Intel"),
      plot.margin = margin(10),
      panel.background = element_rect(fill = "transparent"),
      plot.background = element_rect(fill = "transparent")
    ) +
    # Etiquetas de porcentaje
    geom_text(
      aes(label = round(pct, 1)),
      position = position_dodge(width = 0.9),
      hjust = -0.3,
      size = 4
    ) +
    # Escala y límites del eje X
    scale_y_continuous(
      limits = c(0, limit),
      breaks = seq(0, limit, by = y_scale),
      expand = expansion(mult = c(0, 0.05))
    ) +
    scale_fill_manual(values = used_colors) +
    coord_flip()
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 4: GUARDADO Y VISUALIZACIÓN
# -------------------------------------------------------------------------

#' @title Guardar y mostrar objeto ggplot
#' @description Guarda el gráfico en disco como PNG (con fondo transparente) y lo imprime en la consola.
#'
#' @param plot Objeto ggplot a guardar/mostrar.
#' @param path Ruta completa del archivo de salida (incluyendo nombre y extensión).
#' @param width Ancho del gráfico (pulgadas).
#' @param height Alto del gráfico (pulgadas).
#' @return Retorna el objeto \code{ggplot} invisiblemente.
#' @keywords internal
save_and_show_plot <- function(plot, path, width, height) {

  if (is.null(path) || !is.character(path) || nchar(path) == 0) {
    warning("La ruta de guardado es inválida. Usando print(plot) y retornando invisiblemente.")
    print(plot)
    return(invisible(plot))
  }

  ggplot2::ggsave(
    path,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    bg = "transparent"
  )

  print(plot)
  return(invisible(plot))
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL
# -------------------------------------------------------------------------

#' @title Visualización de calificaciones categóricas (Positivo vs. Negativo)
#' @description **Función principal** que divide los datos en conjuntos
#' **positivos** y **negativos** y crea gráficos separados para cada tipo,
#' facilitando la comparación visual de la polaridad de las respuestas.
#'
#' @param data Data frame con los datos de entrada (debe incluir \code{col_name}, \code{type_score} y \code{pct}).
#' @param col_name Nombre de la columna categórica principal (eje Y de los gráficos).
#' @param width_plot_positive Ancho para el gráfico positivo.
#' @param height_plot_positive Alto para el gráfico positivo.
#' @param width_plot_negative Ancho para el gráfico negativo.
#' @param height_plot_negative Alto para el gráfico negativo.
#' @param limit Límite máximo del eje X (porcentaje).
#' @param y_scale Intervalo entre breaks del eje X.
#' @param font_size Tamaño base de la fuente.
#' @param type_score Nombre de la columna de calificación (ej. "tipo").
#' @param output_path Ruta del directorio para guardar los gráficos PNG.
#' @param positive_ratings Vector de etiquetas de calificaciones positivas.
#' @param negative_ratings Vector de etiquetas de calificaciones negativas.
#'
#' @details
#' Esta función es ideal para visualizar resultados de encuestas donde se desea
#' comparar la distribución de respuestas en categorías opuestas (e.g., satisfecho vs. insatisfecho).
#' Se generan dos archivos PNG: \code{<col_name>_positive.png} y \code{<col_name>_negative.png}.
#'
#' @return
#' Invisiblemente una lista (sin devolverla explícitamente en el código R, pero se
#' menciona para documentar la intención) con los plots generados (o \code{NULL}).
#' Lo más importante es que **exporta archivos PNG** a la ruta especificada.
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo
#' datos <- data.frame(
#'  categoria = rep(c("Servicio", "Calidad", "Entrega"), each = 4),
#'  tipo = rep(c("Excelente", "Buena", "Regular", "Mala"), times = 3),
#'  pct = c(40, 30, 20, 10, 35, 35, 15, 15, 25, 25, 25, 25)
#' )
#'
#' # Uso basico, genera 2 archivos PNG (positive y negative)
#' # Asumiendo que 'output_path' ya está configurado.
#' rating_plot(datos, "categoria", output_path = tempdir())
#'
#' # Personalizacion de escalas y tipos de calificación
#' rating_plot(datos, "categoria",
#'  positive_ratings = c("Excelente", "Buena"),
#'  negative_ratings = c("Regular", "Mala"),
#'  limit = 70,
#'  y_scale = 10,
#'  output_path = tempdir()
#' )
#'}
#' @export
rating_plot <- function(data, col_name,
                        width_plot_positive = 8, height_plot_positive = 12,
                        width_plot_negative = 6, height_plot_negative = 5,
                        limit = 100, y_scale = 20, font_size = 12,
                        type_score = "tipo", output_path = NULL,
                        positive_ratings = c("Excelente", "Buena", "Positiva"),
                        negative_ratings = c("Regular", "Mala", "Pésima", "Negativa")) {

  ensure_font_installed("Neo Sans Intel")

  if (is.null(output_path) || output_path == "") {
    message("La ruta de salida 'output_path' no está definida. Los gráficos no se guardarán en disco.")
  }

  # Sanitización de col_name
  if (is.null(col_name) || !is.character(col_name) || nchar(col_name) == 0) {
    stop("col_name es inválido o no está definido. No se puede nombrar el archivo de salida.")
  }
  safe_col_name <- gsub("[^a-zA-Z0-9_\\.-]", "_", col_name)

  # Filtrar datos para incluir solo las calificaciones especificadas
  data <- data %>%
    dplyr::filter(.data[[type_score]] %in% c(positive_ratings, negative_ratings))

  # Paleta de colores base
  base_colors <- c(
    "Excelente" = "#013DA6",
    "Buena" = "darkgreen",
    "Regular" = "#CC7000",
    "Mala" = "darkgrey",
    "Pésima" = "#800000",
    "Negativa" = "#CC7000",
    "Positiva" = "#013DA6"
  )

  # Dividir datos
  rating_data <- split_rating_data(data, type_score,
                                   positive_ratings, negative_ratings)

  # Definir la base del path de salida
  if (!is.null(output_path) && nchar(output_path) > 0) {
    full_path_base <- file.path(output_path, safe_col_name)
  } else {
    full_path_base <- ""
  }

  # Funcion para procesar cada tipo de grafico
  process_rating_plot <- function(rating_type, width, height) {
    if (nrow(rating_data[[rating_type]]) > 0) {
      colors <- get_used_colors(
        rating_data[[rating_type]],
        base_colors,
        type_score
      )

      plot <- build_rating_plot(
        rating_data[[rating_type]],
        colors,
        col_name,
        limit,
        y_scale,
        type_score,
        font_size
      )

      output_file_path <- if (nchar(full_path_base) > 0) {
        paste0(full_path_base, "_", rating_type, ".png")
      } else {
        ""
      }

      save_and_show_plot(
        plot,
        output_file_path,
        width,
        height
      )
      return(plot)
    } else {
      message("No hay datos para grafico de calificaciones ", rating_type)
      return(NULL)
    }
  }

  # Procesar ambos tipos solo si hay datos
  plot_positive <- NULL
  if (length(positive_ratings) > 0 && nrow(rating_data$positive) > 0) {
    plot_positive <- process_rating_plot("positive", width_plot_positive, height_plot_positive)
  }

  plot_negative <- NULL
  if (length(negative_ratings) > 0 && nrow(rating_data$negative) > 0) {
    plot_negative <- process_rating_plot("negative", width_plot_negative, height_plot_negative)
  }

  # Retorna invisiblemente el último plot generado o NULL
  invisible(if (!is.null(plot_negative)) plot_negative else plot_positive)
}
