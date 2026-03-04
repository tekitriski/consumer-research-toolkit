utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w"))


# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 1: PREPARACIÓN DE DATOS
# -------------------------------------------------------------------------

#' @title Preparación y validación de datos para gráfico de pastel
#' @description Asegura que la columna de la variable sea un factor y aplica un orden
#' especial para datos binarios (Si/No) si se detectan.
#'
#' @param data Data frame con los datos resumidos (debe contener la columna \code{pct}).
#' @param col_name Nombre de la columna categórica para el gráfico.
#' @return Data frame con la columna \code{col_name} como factor, con ordenamiento binario si aplica.
#' @keywords internal
prepare_pie_data <- function(data, col_name) {
  if (!is.factor(data[[col_name]])) {
    data[[col_name]] <- factor(data[[col_name]])
  }

  # Manejar casos especiales para respuestas binarias ("Si" y "No")
  levels_data <- levels(data[[col_name]])

  if (length(levels_data) == 2 && any(c("Si", "Sí") %in% levels_data) && "No" %in% levels_data) {
    si_value <- if ("Sí" %in% levels_data) "Sí" else "Si"
    data[[col_name]] <- factor(data[[col_name]], levels = c(si_value, "No"))
  }

  if (!"pct" %in% names(data)) {
    warning("No se encontró la columna 'pct' (porcentaje) en el dataframe de entrada.")
  }

  return(data)
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 2: OBTENCIÓN DE COLORES
# -------------------------------------------------------------------------

#' @title Definición de la paleta de colores predeterminada
#' @description Retorna el vector de colores predeterminados, con opción de invertirlos.
#'
#' @param switch_colors Si \code{TRUE} invierte el orden de los colores predeterminados.
#' @return Vector de strings con códigos hexadecimales de colores.
#' @keywords internal
get_pie_colors <- function(switch_colors = FALSE) {
  colors <- c("#013DA6", "#809ED2")
  if (switch_colors) colors <- rev(colors)
  return(colors)
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 3: ADICIÓN DE ETIQUETAS
# -------------------------------------------------------------------------

#' @title Adición de etiquetas de porcentaje al gráfico de pastel
#' @description Aplica las etiquetas de porcentaje dentro o fuera del pastel,
#' con lógica especial para etiquetado externo en casos binarios.
#'
#' @param plot Objeto ggplot2 a modificar.
#' @param data Data frame preparado.
#' @param col_name Nombre de la columna categórica.
#' @param out_label Si \code{TRUE} coloca etiquetas fuera del pastel (solo recomendado para binarias).
#' @param label_position Posición vertical de las etiquetas internas (ej. \code{0.5} es el centro).
#' @param font_size Tamaño de fuente para etiquetas.
#' @param text_color Color del texto de las etiquetas.
#' @param colors Vector de colores usado para las categorías (necesario para etiquetas externas).
#' @param x_coord Coordenada X para etiquetas externas (solo si \code{out_label = TRUE}).
#' @param y_coord Coordenada Y para etiquetas externas (solo si \code{out_label = TRUE}).
#' @return Objeto ggplot2 con la capa \code{geom_text} o \code{annotate} aplicada.
#' @keywords internal
add_pie_labels <- function(plot, data, col_name, out_label = FALSE,
                           label_position = 0.5, font_size = 6, text_color = "white",
                           colors = c("#013DA6", "#809ED2"),
                           x_coord, y_coord) {
  labels <- levels(data[[col_name]])

  if (out_label) {

    if (length(labels) < 2) {
      stop("La columna debe tener al menos 2 niveles para etiquetas externas de este tipo.")
    }

    # Etiqueta para el primer segmento (normalmente "Si") dentro del pastel
    plot <- plot +
      geom_text(aes(label = ifelse(.data[[col_name]] == labels[1], paste0(round(pct, 1), "%"), "")),
                position = position_stack(vjust = 0.5),
                color = text_color, family = "Neo Sans Intel", size = font_size, fontface = "bold") +
      # Etiqueta para el segundo segmento (normalmente "No") fuera del pastel
      annotate("text", x = x_coord, y = y_coord,
               label = paste0(round(data$pct[data[[col_name]] == labels[2]], 1), "%"),
               color = colors[1],
               family = "Neo Sans Intel", size = font_size, fontface = "bold")

    # Manejo de NA
    if (any(is.na(data[[col_name]]))) {
      plot <- plot +
        annotate("text", x = x_coord, y = y_coord - 0.2,
                 label = paste0(round(data$pct[is.na(data[[col_name]])], 1), "% (NA)"),
                 color = "grey", family = "Neo Sans Intel", size = font_size, fontface = "bold")
    }
  } else {
    # Etiquetado
    plot <- plot +
      geom_text(aes(label = paste0(round(pct, 1), "%")),
                position = position_stack(vjust = label_position),
                color = text_color, family = "Neo Sans Intel", size = font_size, fontface = "bold")
  }

  return(plot)
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL: WRAPPER COMPLETO
# -------------------------------------------------------------------------

#' @title Funciones para creación de gráficos de pastel personalizados
#' @description **Función principal** que coordina la creación, estilización y
#' exportación de un gráfico de pastel. Gestiona el orden de colores, las etiquetas
#' (internas o externas) y la exportación a PNG.
#'
#' @param data Data frame resumido con la columna \code{col_name} y \code{pct}.
#' @param col_name Nombre de la columna categórica principal.
#' @param plot_title Título principal del gráfico.
#' @param legend_title Título para la leyenda.
#' @param text_color Color del texto de las etiquetas de porcentaje.
#' @param font_size Tamaño de fuente para las etiquetas de porcentaje.
#' @param out_label Si \code{TRUE} aplica el modo de etiquetado externo (especial para binarias).
#' @param switch_colors Si \code{TRUE} invierte los colores predeterminados.
#' @param width_plot Ancho del gráfico exportado (en pulgadas).
#' @param height_plot Alto del gráfico exportado (en pulgadas).
#' @param custom_colors Vector de colores personalizados para las categorías.
#' @param x_coord Coordenada X para etiquetas externas.
#' @param y_coord Coordenada Y para etiquetas externas.
#' @param label_position Posición vertical de las etiquetas internas.
#' @param output_path Ruta del directorio donde se guardará el PNG.
#'
#' @details
#' La función utiliza \code{coord_polar("y")} para transformar un gráfico de barras
#' apiladas en un gráfico de pastel. El etiquetado externo está diseñado para
#' hacer visibles los porcentajes de categorías pequeñas en gráficos binarios.
#'
#' @return
#' Retorna invisiblemente el objeto \code{ggplot}.
#' \itemize{
#'   \item Si \code{output_path} es válido, **exporta** el gráfico a PNG.
#'   \item Siempre imprime el gráfico en el dispositivo activo.
#' }
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo (deben sumar 100)
#' datos <- data.frame(
#'  satisfaccion = factor(c("Sí", "No")),
#'  pct = c(70, 30)
#' )
#'
#' # Configuración de ejemplo (reemplazar por su lógica de ruta)
#' temp_output_path <- tempdir()
#'
#' # Gráfico básico (etiquetas internas, color por defecto)
#' pie_chart(datos, "satisfaccion", output_path = temp_output_path)
#'
#' # Personalizado con etiquetas externas (para binarias)
#' pie_chart(datos, "satisfaccion",
#'  out_label = TRUE,
#'  plot_title = "Nivel de Satisfacción",
#'  switch_colors = TRUE, # Invierte colores
#'  x_coord = 2.2, # Coordenada de etiqueta externa X
#'  y_coord = 13, # Coordenada de etiqueta externa Y
#'  output_path = temp_output_path
#' )
#'
#' # Con colores personalizados y exportación
#' pie_chart(datos, "satisfaccion",
#'  custom_colors = c("#FF5733", "#33FF57"),
#'  output_path = temp_output_path
#' )
#'}
#' @export
pie_chart <- function(data, col_name, plot_title = "", legend_title = NULL,
                      text_color = "white", font_size = 6, out_label = FALSE,
                      switch_colors = FALSE, width_plot = 5, height_plot = 5,
                      custom_colors = NULL, x_coord = 2, y_coord = 1.5,
                      label_position = 0.5, output_path = NULL) {

  ensure_font_installed("Neo Sans Intel")

  font_size <- as.numeric(font_size)

  # Prepararo datos
  data <- prepare_pie_data(data, col_name)

  # Obtengo colores
  if (!is.null(custom_colors)) {
    colors <- custom_colors
  } else {
    colors <- get_pie_colors(switch_colors)
  }

  # Creo grafico base
  plot <- ggplot(data, aes(x = 1.3, y = pct, fill = .data[[col_name]])) +
    geom_bar(width = 1, stat = "identity") +
    coord_polar("y", start = 0) +
    theme_void() +
    labs(fill = legend_title, title = plot_title) +
    theme(
      legend.text = element_text(family = "Neo Sans Intel", size = 10),
      legend.title = element_text(family = "Neo Sans Intel", face = "bold"),
      plot.title = element_text(
        hjust = 0.5,
        family = "Neo Sans Intel",
        size = 14,
        margin = margin(b = 10)
      ),
      plot.margin = margin(20, 20, 20, 20)
    )

  # Aplico colores
  plot <- plot + scale_fill_manual(
    values = colors,
    na.value = "grey",
    drop = FALSE
  )

  # Añado etiquetas
  plot <- add_pie_labels(
    plot,
    data,
    col_name,
    out_label,
    label_position,
    font_size,
    text_color,
    colors,
    x_coord,
    y_coord)

  # Revisar salida
  if (is.null(output_path) || output_path == "") {
    warning("No se establecio una ruta de salida valida para el grafico. ",
            "Usando print(plot) y retornando invisiblemente.")
    print(plot)
    return(invisible(plot))
  }

  # Reemplazar caracteres no seguros por guiones bajos
  safe_col_name <- gsub("[^a-zA-Z0-9_\\.-]", "_", col_name)
  full_path <- file.path(output_path, paste0(safe_col_name, ".png"))

  # guardo grafico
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
