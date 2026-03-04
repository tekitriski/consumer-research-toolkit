utils::globalVariables(c("pct", "value", "weight", "variable", "rating_value", "output_path", "group_w"))

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 1: PREPARACIÓN Y ORDENAMIENTO DE DATOS
# -------------------------------------------------------------------------

#' @title Preparación y ordenamiento de datos para gráfico de barras
#' @description Prepara los datos aplicando ordenamiento, filtrado por segmento y
#' transformaciones de etiquetas según las opciones de visualización.
#'
#' @param data Data frame con los datos resumidos (debe contener la columna \code{pct}).
#' @param col_name Nombre de la columna categórica para el eje X.
#' @param x_order Vector con orden personalizado de categorías. Si es \code{NULL}, se ordena por \code{pct}.
#' @param segment Vector con índices de categorías a incluir (subset) después del ordenamiento (ej. \code{1:5} para top 5).
#' @param division Si \code{TRUE} divide las etiquetas largas por "," en varias líneas (usando \code{"\n"}).
#' @param rotate Si \code{TRUE} el gráfico será de barras horizontales, afectando el ordenamiento por defecto (ascendente por \code{pct}).
#' @return Data frame con la columna \code{col_name} convertida a factor y filtrada.
#' @keywords internal
prepare_bar_data <- function(data, col_name, x_order = NULL, segment = NULL,
                             division = FALSE, rotate = FALSE) {

  # Orden personalizado de los datos
  if (!is.null(x_order)) {
    data[[col_name]] <- factor(data[[col_name]], levels = x_order)
  } else if (rotate) {
    # Orden ascendente por porcentaje para barras horizontales
    data <- data %>%
      dplyr::arrange(pct) %>%
      dplyr::mutate(!!sym(col_name) := factor(
        as.character(.data[[col_name]]),
        levels = unique(.data[[col_name]])
      ))
  } else {
    # Orden descendente por defecto para barras verticales
    data <- data %>%
      dplyr::arrange(dplyr::desc(pct)) %>%
      dplyr::mutate(!!sym(col_name) := factor(
        as.character(.data[[col_name]]),
        levels = unique(.data[[col_name]])
      ))
  }

  # Dividir la frase en varias lineas (si aplica)
  if (division) {
    data[[col_name]] <- gsub(",", "\n", as.character(data[[col_name]]))
  }

  # Seleccionar solo un segmento de los datos
  if (!is.null(segment)) {
    if (!is.null(x_order)) {
      desired_levels <- x_order[segment]
    } else {
      # Usar los niveles ya ordenados
      desired_levels <- levels(data[[col_name]])[segment]
    }
    data <- data %>%
      dplyr::filter(.data[[col_name]] %in% desired_levels) %>%
      dplyr::mutate(!!sym(col_name) := factor(.data[[col_name]], levels = desired_levels))
  }

  return(data)
}

# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 2: CONSTRUCCIÓN DEL GRÁFICO BASE
# -------------------------------------------------------------------------

#' @title Construir objeto \code{ggplot} base para barras
#' @description Crea la capa inicial del gráfico de barras (\code{geom_col}).
#'
#' @param data Data frame preparado por \code{prepare_bar_data}.
#' @param col_name Nombre de la columna categórica para el eje X.
#' @param fill_manual Color(es) para rellenar las barras. Si es \code{NULL}, usa el color por defecto (\code{#013DA6}).
#' @return Objeto \code{ggplot} con la capa \code{geom_col} básica.
#' @keywords internal
build_bar_plot <- function(data, col_name, fill_manual = NULL) {
  fill_color <- if (!is.null(fill_manual)) fill_manual[1] else "#013DA6"
  p <- ggplot(data, aes(x = .data[[col_name]], y = pct)) +
    geom_col(fill = fill_color)

  return(p)
}


# -------------------------------------------------------------------------
# FUNCIÓN INTERNA 3: APLICACIÓN DE ESTILOS Y ESCALAS
# -------------------------------------------------------------------------

#' @title Aplicar etiquetas, tema y escalas a un gráfico de barras
#' @description Añade etiquetas de porcentaje, define el tema visual, inclina el texto
#' si es necesario, y ajusta las escalas del eje Y.
#'
#' @param plot Objeto ggplot2.
#' @param rotate Si \code{TRUE} aplica \code{coord_flip()} y ajusta las etiquetas horizontales.
#' @param incline_text Si \code{TRUE} inclina el texto del eje X para mejor lectura (solo si \code{rotate} es \code{FALSE}).
#' @param right_margin Margen derecho del gráfico (en unidades de tema, ej. \code{10}).
#' @param limit Límite máximo del eje Y (porcentaje, ej. \code{100}).
#' @param y_scale Intervalo entre breaks del eje Y (ej. \code{20}).
#' @return Objeto \code{ggplot} con el tema y las anotaciones aplicadas.
#' @keywords internal
add_bar_labels_and_theme <- function(plot, rotate = FALSE, incline_text = FALSE,
                                     right_margin = 10, limit = 100,
                                     y_scale = 20) {

  text_params <- if (incline_text && !rotate) {
    list(angle = -20, hjust = 0.05, vjust = 1)
  } else {
    list(angle = 0, hjust = 0.5, vjust = 0.5)
  }

  # Añadir etiquetas de texto segun orientacion
  if (rotate) {
    plot <- plot +
      geom_text(
        aes(label = round(pct, 1)),
        hjust = -0.3,
        size = 5,
        family = "Neo Sans Intel"
      ) +
      coord_flip()
  } else {
    plot <- plot +
      geom_text(
        aes(label = round(pct, 1)),
        vjust = -0.5,
        size = 5,
        family = "Neo Sans Intel"
      )
  }

  # Aplicar tema y escalas
  plot +
    labs(x = NULL, y = "Porcentaje (%)") +
    theme_classic() +
    theme(
      text = element_text(family = "Neo Sans Intel"),
      axis.title = element_text(size = 15),
      axis.title.x = element_text(margin = margin(t = 15)),
      axis.title.y = element_text(margin = margin(r = 15)),
      axis.text = element_text(size = 15),
      axis.text.x = element_text(
        angle = text_params$angle,
        hjust = text_params$hjust,
        vjust = text_params$vjust
      ),
      plot.margin = margin(t = 10, b = 10, r = right_margin, l = 10),
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background = element_rect(fill = "transparent", color = NA)
    ) +
    scale_y_continuous(
      limits = c(0, limit),
      breaks = seq(0, limit, by = y_scale),
      expand = expansion(mult = c(0, 0.05)))
}

# -------------------------------------------------------------------------
# FUNCIÓN PRINCIPAL: WRAPPER COMPLETO
# -------------------------------------------------------------------------

#' @title Funciones para creación de gráficos de barras personalizados
#' @description **Función principal** que coordina la preparación, construcción y
#' estilización de un gráfico de barras de una sola variable. También maneja
#' la exportación automática a archivo PNG.
#'
#' @param data Data frame resumido con la columna \code{col_name} y \code{pct}.
#' @param col_name Nombre de la columna categórica principal.
#' @param x_order Vector con etiquetas personalizadas para el eje X (opcional).
#' @param segment Vector con índices de categorías a incluir (ej. \code{1:5}).
#' @param rotate Si \code{TRUE} rota el gráfico a barras horizontales.
#' @param incline_text Si \code{TRUE} inclina automáticamente las etiquetas del eje X.
#' @param division Si \code{TRUE} divide etiquetas largas por "," en varias líneas.
#' @param right_margin Margen derecho del gráfico para acomodar etiquetas largas.
#' @param limit Límite máximo del eje Y.
#' @param y_scale Intervalo entre breaks del eje Y.
#' @param output_path Ruta del directorio donde se guardará el PNG.
#' @param fill_manual Color(es) para las barras (usa el primer color si es un vector).
#' @param width_plot Ancho del gráfico exportado (en pulgadas).
#' @param height_plot Alto del gráfico exportado (en pulgadas).
#' @param custom_levels Vector de etiquetas de texto personalizadas para el eje X (útil después del ordenamiento).
#'
#' @details
#' La función sigue un flujo de tres etapas:
#' \enumerate{
#'   \item \code{prepare_bar_data}: Ordena, filtra y transforma los datos.
#'   \item \code{build_bar_plot}: Crea la base del gráfico.
#'   \item \code{add_bar_labels_and_theme}: Aplica etiquetas, escalas y el tema visual.
#' }
#' Además, utiliza \code{save_and_show_plot} (o lógica similar) para guardar el resultado.
#'
#' @return
#' Retorna invisiblemente el objeto \code{ggplot}.
#' \itemize{
#'   \item Si \code{output_path} es válido, exporta el gráfico a PNG.
#'   \item Siempre imprime el gráfico en el dispositivo activo.
#' }
#'
#' @examples
#' \dontrun{
#' # Datos de ejemplo (asumiendo que vienen de summarize_categorical_pct)
#' datos <- data.frame(
#'  categoria = c("Servicio al Cliente", "Calidad Producto", "Precio"),
#'  pct = c(25, 40, 15)
#' )
#'
#' # Configuración de ejemplo (reemplazar por su lógica de ruta)
#' temp_output_path <- tempdir()
#'
#' # Gráfico básico
#' bar_chart(datos, "categoria", output_path = temp_output_path)
#'
#' # Barras horizontales, top 2
#' bar_chart(datos, "categoria", segment = 1:2, rotate = TRUE, output_path = temp_output_path)
#'
#' # Gráfico con etiquetas inclinadas
#' bar_chart(datos, "categoria", incline_text = TRUE, output_path = temp_output_path)
#' }
#'
#' @export
bar_chart <- function(data, col_name, x_order = NULL, custom_levels = NULL, segment = NULL,
                      rotate = FALSE, incline_text = FALSE, division = FALSE,
                      right_margin = 10, limit = 100, y_scale = 20, output_path = NULL,
                      fill_manual = NULL, width_plot = 8, height_plot = 8) {

  # Aseguro que tenga la fuente
  ensure_font_installed("Neo Sans Intel")

  # Preparo los datos
  plot_data <- prepare_bar_data(
    data = data,
    col_name = col_name,
    x_order = x_order,
    segment = segment,
    division = division,
    rotate = rotate
  )

  # Construyo el grafico base
  plot <- build_bar_plot(
    data = plot_data,
    col_name = col_name,
    fill_manual = fill_manual
  )

  # Aplico etiquetas y tema
  plot <- add_bar_labels_and_theme(
    plot = plot,
    rotate = rotate,
    incline_text = incline_text,
    right_margin = right_margin,
    limit = limit,
    y_scale = y_scale
  )

  # Etiquetas del eje x personalizadas
  if (!is.null(custom_levels)) {
    plot <- plot + scale_x_discrete(labels = custom_levels)
  }

  # Guardar la ruta
  if (is.null(output_path) || output_path == "") {
    warning("No se establecio una ruta de salida valida para el grafico. ",
            "Usando print(plot) y retornando invisiblemente.")
    print(plot)
    return(invisible(plot))
  }

  # Reemplazar espacios y caracteres no seguros por guiones bajos
  safe_col_name <- gsub("[^a-zA-Z0-9_\\.-]", "_", col_name)
  full_path <- file.path(output_path, paste0(safe_col_name, ".png"))

  # Guardar el gráfico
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
