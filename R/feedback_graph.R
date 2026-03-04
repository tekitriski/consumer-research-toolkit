utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w", "group_n"))

#' Gráfico de Barras Apiladas para Distribución de Feedback
#'
#' @description
#' Crea un gráfico de barras apiladas de ggplot2 que visualiza la distribución de
#' calificaciones o ratings para diferentes variables o preguntas.
#' Está específicamente diseñado para trabajar con datos preprocesados,
#' como la salida de funciones de resumen de feedback (e.g., \code{summarize_visit_feedback}).
#'
#' @param data Data frame que debe contener las siguientes columnas:
#'   \itemize{
#'     \item \code{variable}: Nombre de la pregunta o variable categórica
#'     \item \code{rating_value}: Valor de la calificación
#'     \item \code{pct}: Porcentaje (debe sumar 100 por variable)
#'   }
#' @param col_name Un nombre de columna o identificador de gráfico que se usará para nombrar el archivo PNG al guardar la salida.
#' @param output_path Ruta del directorio donde se guardará el PNG. Si es NULL, el gráfico solo se imprime.
#' @param fill_manual Vector de colores con nombre para mapear cada \code{rating_value}.
#'   Si es \code{NULL} (por defecto), usa una paleta de azules predefinida.
#' @param rotate Lógico. Si es \code{TRUE}, crea barras horizontales.
#' @param custom_levels Vector de caracteres para renombrar las etiquetas del eje X.
#' @param incline_text Lógico. Si es \code{TRUE}, inclina las etiquetas del eje X en un ángulo de -20 grados.
#' @param width_plot Numérico. Ancho del gráfico al guardarlo (en pulgadas). Por defecto: 8.
#' @param height_plot Numérico. Alto del gráfico al guardarlo (en pulgadas). Por defecto: 8.
#' @param right_margin Numérico. Margen derecho del gráfico (en puntos). Por defecto: 10.
#' @param show_labels Lógico. Si es \code{TRUE}, muestra el porcentaje dentro de cada segmento de barra.
#' @param legend_position Carácter. Posición de la leyenda: \code{"right"}, \code{"left"}, \code{"bottom"}, \code{"top"}, o \code{"none"}.
#'
#' @return Un objeto de la clase \code{ggplot} que se imprime y se guarda
#'   automáticamente como archivo PNG en la ruta especificada.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # El data frame 'resultado' debe tener las columnas requeridas
#'
#' # 1. Grafico basico vertical
#' stacked_feedback_chart(resultado, col_name = "feedback_basico")
#'
#' # 2. Con colores personalizados y barras horizontales
#' colores <- c("Totalmente en desacuerdo" = "#d73027",
#'              "Algo en desacuerdo" = "#fc8d59",
#'              "Ni de acuerdo ni en desacuerdo" = "#fee08b",
#'              "Algo de acuerdo" = "#91cf60",
#'              "Totalmente de acuerdo" = "#1a9850")
#'
#' stacked_feedback_chart(
#'   resultado,
#'   col_name = "feedback_horizontal",
#'   fill_manual = colores,
#'   rotate = TRUE,
#'   legend_position = "bottom"
#' )
#'
#' # 3. Inclinando texto y personalizando niveles del eje X
#' stacked_feedback_chart(
#'   resultado,
#'   col_name = "feedback_inclinado",
#'   incline_text = TRUE,
#'   custom_levels = c("Pregunta_1" = "P1: Atención", "Pregunta_2" = "P2: Servicio")
#' )
#' }
stacked_feedback_chart <- function(data,
                                   col_name,
                                   fill_manual = NULL,
                                   rotate = FALSE,
                                   custom_levels = NULL,
                                   incline_text = FALSE,
                                   width_plot = 8,
                                   height_plot = 8,
                                   right_margin = 10,
                                   show_labels = TRUE,
                                   legend_position = "right",
                                   output_path = NULL) {

  # Validar que existan las columnas necesarias
  required_cols <- c("variable", "rating_value", "pct")
  if (!all(required_cols %in% names(data))) {
    stop("El data frame debe contener las columnas: ", paste(required_cols, collapse = ", "))
  }

  ensure_font_installed("Neo Sans Intel")

  # Definir el orden deseado de las categorías
  desired_order <- c(
    "Totalmente de acuerdo",
    "Algo de acuerdo",
    "Ni de acuerdo ni en desacuerdo",
    "Algo en desacuerdo",
    "Totalmente en desacuerdo"
  )

  data <- data %>%
    dplyr::mutate(rating_value = factor(rating_value, levels = desired_order))

  # Crear grafico base
  plot <- ggplot(data, aes(x = variable, y = pct, fill = rating_value)) +
    geom_col(position = "stack")

  # Aplicar colores personalizados si se proporcionan
  if (!is.null(fill_manual)) {
    plot <- plot + scale_fill_manual(values = fill_manual, limits = desired_order)
  } else {
    # Paleta por defecto con colores fijos
    default_colors <- c(
      "Totalmente de acuerdo" = "#013DA6",
      "Algo de acuerdo" = "#2171B5",
      "Ni de acuerdo ni en desacuerdo" = "#6BAED6",
      "Algo en desacuerdo" = "#BDD7E7",
      "Totalmente en desacuerdo" = "#DEEBF7"
    )
    plot <- plot + scale_fill_manual(values = default_colors, limits = desired_order)
  }

  # Añadir etiquetas si se solicita
  if (show_labels) {
    # Solo mostrar porcentajes > 3% para evitar saturacion en la grafica
    label_data <- data %>%
      dplyr::mutate(label = ifelse(pct > 3, round(pct, 1), ""))

    plot <- plot + geom_text(
      data = label_data,
      aes(label = label),
      position = position_stack(vjust = 0.5),
      size = 4,
      family = "Neo Sans Intel",
      color = "white",
      fontface = "bold"
    )
  }

  # Rotar si se solicita
  if (rotate) {
    plot <- plot + coord_flip()
  }

  # Aplicar tema
  plot <- plot +
    labs(
      x = NULL,
      y = "Porcentaje (%)",
      fill = "Calificación"
    ) +
    theme_classic() +
    theme(
      text = element_text(family = "Neo Sans Intel"),
      axis.title = element_text(size = 15),
      axis.title.x = element_text(margin = margin(t = 15)),
      axis.title.y = element_text(margin = margin(r = 15)),
      axis.text = element_text(size = 13),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      legend.position = legend_position,
      plot.margin = margin(t = 10, b = 10, r = right_margin, l = 10),
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background = element_rect(fill = "transparent", color = NA)
    ) +
    scale_y_continuous(
      limits = c(0, 110),
      breaks = seq(0, 110, by = 20),
      expand = expansion(mult = c(0, 0.02))
    )

  # Girar las etiqeutas del eje X
  if (incline_text) {
    plot <- plot + theme(
      axis.text.x = element_text(angle = -20,
                                 hjust = 0.05,
                                 vjust = 1))
  }

  # Etiquetas personalizadas en eje X
  if (!is.null(custom_levels)) {
    plot <- plot + scale_x_discrete(labels = custom_levels)
  }

  # Ruta de salida
  if (is.null(output_path) || output_path == "") {
    warning("No se establecio una ruta de salida valida para el grafico. ",
            "Usando print(plot) y retornando invisiblemente.")
    print(plot)
    return(invisible(plot))
  }

  # Reemplazar espacios y caracteres no seguros por guiones bajos
  safe_col_name <- gsub("[^a-zA-Z0-9_\\.-]", "_", col_name)
  full_path <- file.path(output_path, paste0(safe_col_name, ".png"))

  # Guardar el grafico
  ggsave(
    full_path,
    plot = plot,
    width = width_plot,
    height = height_plot,
    units = "in",
    bg = "transparent"
  )

  print(plot)
  return(invisible(plot))
}
