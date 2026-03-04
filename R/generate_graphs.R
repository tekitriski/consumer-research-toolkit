#' @title Configurar archivo de reporte de gráficos
#' @description
#' Crea la configuración de la ruta y extensión para el archivo de reporte de gráficos,
#' permitiendo al usuario especificar el nombre y formato de manera interactiva o
#' usando valores predeterminados.
#'
#' @param interactive Lógico. Si es \code{TRUE}, solicita al usuario el nombre y formato
#' del archivo de manera interactiva. Si es \code{FALSE}, usa valores predeterminados.
#'
#' @return Una lista con dos elementos:
#' \describe{
#'  \item{path}{Ruta completa del archivo incluyendo nombre y extensión}
#'  \item{ext}{Extensión del archivo ("html" o "txt")}
#' }
#'
#' @details
#' En modo interactivo, el usuario puede:
#' \itemize{
#'  \item Especificar un nombre personalizado para el archivo.
#'  \item Seleccionar entre formato \strong{HTML} (recomendado) o \strong{TXT}.
#' }
#'
#' Si no se proporciona un nombre, se genera automáticamente usando el formato:
#' \code{"reporte_graficos_YYYYMMDD_HHMMSS"}
#'
#' @examples
#' \dontrun{
#' # Modo interactivo (requiere interacción en consola)
#' # report_config <- setup_report_file(interactive = TRUE)
#'
#' # Modo automático
#' report_config <- setup_report_file(interactive = FALSE)
#' print(report_config$ext) # "html"
#' }
#'
#' @keywords internal
setup_report_file <- function(interactive) {
  if (interactive) {
    cat("\n=== EXPORTACIÓN DE REPORTE ===\n")
    cat("Ingrese el nombre para el archivo de reporte (sin extensión):\n")
    file_name <- readline(prompt = "Nombre: ")

    if (file_name == "" || is.na(file_name)) {
      file_name <- paste0("reporte_graficos_", format(Sys.time(), "%Y%m%d_%H%M%S"))
      cat("Usando nombre por defecto:", file_name, "\n")
    }

    cat("\nSeleccione el formato del archivo:\n")
    cat("1. HTML (recomendado)\n")
    cat("2. TXT (texto plano)\n")
    format_choice <- readline(prompt = "Opción (1 o 2): ")

    file_ext <- if (format_choice == "2") "txt" else "html"
  } else {
    file_name <- paste0("reporte_graficos_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    file_ext <- "html"
  }

  return(list(path = paste0(file_name, ".", file_ext), ext = file_ext))
}

# -------------------------------------------------------------------------

#' @title Lista maestra de argumentos específicos por tipo de gráfico
#' @description
#' Define todos los argumentos válidos y aceptados para cada función de
#' graficación (\code{bar_chart}, \code{pie_chart}, \code{stacked_feedback_chart},
#' \code{rating_plot}). Esta lista se utiliza internamente en \code{generate_graphs}
#' para validar y pasar los argumentos correctos a cada función mediante \code{do.call}.
#'
#' @format Una lista nombrada con cuatro elementos:
#' \describe{
#' \item{bar}{Argumentos para gráficos de barras.}
#' \item{pie}{Argumentos para gráficos de pastel.}
#' \item{stacked}{Argumentos para gráficos apilados.}
#' \item{rating}{Argumentos para gráficos de calificaciones positivo/negativo.}
#' }
#'
#' @keywords internal
all_plot_args <- list(
  bar = c("col_name", "segment", "rotate", "incline_text", "division", "right_margin", "limit", "y_scale", "x_order", "custom_levels", "fill_manual", "width_plot", "height_plot"),
  pie = c("col_name", "plot_title", "legend_title", "text_color", "font_size", "out_label", "switch", "width_plot", "height_plot", "custom_colors", "x_coord", "y_coord", "label_position"),
  stacked = c("col_name", "width_plot", "height_plot", "right_margin", "rotate", "incline_text", "custom_levels", "fill_manual", "show_labels", "legend_position"),
  rating = c("col_name", "width_plot_positive", "height_plot_positive", "width_plot_negative", "height_plot_negative", "limit", "y_scale", "type_score", "positive_ratings", "negative_ratings")
)

# -------------------------------------------------------------------------

#' @title Escribir reporte de gráficos
#' @description
#' Genera un archivo de reporte (HTML o TXT) con la salida capturada durante
#' la ejecución de la función \code{generate_graphs} (mensajes, advertencias y output de consola).
#'
#' @param all_output Vector de caracteres con toda la salida capturada.
#' @param output_report Ruta completa donde se guardará el archivo de reporte.
#' @param file_ext Extensión del archivo ("html" o "txt").
#'
#' @return Invisible \code{NULL}. La función se ejecuta por sus efectos secundarios
#' (crear el archivo de reporte en el disco).
#'
#' @details
#' \strong{Para reportes HTML (Recomendado):}
#' \itemize{
#' \item Genera un documento HTML con estilo básico para lectura cómoda.
#' \item Usa fuente de ancho fijo (\code{Courier New}) para la salida de consola.
#' \item Incluye \code{timestamp} de generación.
#' }
#'
#' \strong{Para reportes TXT:}
#' \itemize{
#' \item Genera un archivo de texto plano simple.
#' \item Incluye encabezados delimitados.
#' }
#'
#' @examples
#' \dontrun{
#' # Simulación de salida de consola y warnings
#' # output <- c("--- Gráfico 1 generado. ---", "Warning: Datos insuficientes")
#' # write_report(output, "reporte_simulado.html", "html")
#' }
#'
#' @keywords internal
write_report <- function(all_output, output_report, file_ext) {
  timestamp <- Sys.time()

  if (file_ext == "html") {
    html_content <- paste(
      "<!DOCTYPE html>", "<html>", "<head>",
      "<meta charset='UTF-8'>",
      "<title>Reporte de Gráficos</title>",
      "<style>",
      "body { font-family: 'Courier New', monospace; margin: 20px; background-color: #f5f5f5; }",
      "h1 { color: #333; border-bottom: 2px solid #007bff; padding-bottom: 10px; }",
      ".timestamp { color: #666; font-size: 0.9em; margin-bottom: 20px; }",
      "pre { background-color: #fff; padding: 15px; border: 1px solid #ddd; ",
      "border-radius: 5px; overflow-x: auto; white-space: pre-wrap; ",
      "word-wrap: break-word; }",
      "</style>",
      "</head>",
      "<body>",
      "<h1>Reporte de Generación de Gráficos</h1>",
      paste0("<div class='timestamp'>Generado: ", timestamp, "</div>"),
      "<h2>Output de Consola</h2>",
      "<pre>",
      paste(all_output, collapse = "\n"),
      "</pre>",
      "</body>", "</html>",
      sep = "\n"
    )
    writeLines(html_content, output_report)
    cat("\n>>> Reporte HTML generado en:", output_report, "\n")

  } else {
    txt_content <- c(
      "==========================================================",
      "REPORTE DE GENERACIÓN DE GRÁFICOS",
      "==========================================================",
      paste("Generado:", timestamp),
      "==========================================================",
      "",
      all_output
    )
    writeLines(txt_content, output_report)
    cat("\n>>> Reporte TXT generado en:", output_report, "\n")
  }
}

# -------------------------------------------------------------------------

#' @title Generar múltiples gráficos desde una lista de configuración
#' @description
#' **Función principal** para automatizar la generación de múltiples gráficos.
#' Itera sobre una lista de configuraciones, aplica la transformación de datos
#' necesaria (\code{data_type}) y genera el gráfico especificado (\code{plot_type})
#' con los argumentos personalizados. Permite opcionalmente generar un reporte
#' de la ejecución.
#'
#' @param config_list Lista de configuraciones. Cada elemento debe ser una lista
#' con los campos especificados en la sección de \code{details}.
#' @param save_report Lógico. Si es \code{TRUE}, captura la salida de consola y
#' genera un reporte (HTML o TXT). Default: \code{TRUE}.
#' @param interactive Lógico. Si es \code{TRUE} y \code{save_report} es \code{TRUE},
#' solicita interactivamente el nombre y formato del reporte. Default: \code{TRUE}.
#'
#' @return Invisible \code{NULL}. La función se ejecuta por sus efectos secundarios:
#' generar archivos PNG de gráficos y un archivo de reporte.
#'
#' @details
#' \strong{Estructura de la configuración (\code{config_list}):}
#' Cada elemento requiere al menos:
#' \itemize{
#' \item \code{data}: Data frame con los datos fuente.
#' \item \code{data_type}: String que define el pre-procesamiento ("pct", "open", "feedback", "sankey", "calif") o un \code{data.frame} ya resumido.
#' \item \code{plot_type}: String que define el tipo de visualización ("bar", "pie", "stacked", "rating"). \strong{Omitir para \code{data_type = "sankey"}}.
#' \item \code{col_name}: Columna principal para la transformación/graficación.
#' \item \code{...}: Argumentos específicos para el tipo de gráfico (ver \code{\link{all_plot_args}}).
#' }
#'
#' \strong{Nota importante sobre Sankey:}
#' Cuando \code{data_type = "sankey"}, la función ejecuta la preparación de datos
#' (\code{prepare_sankey}) e \strong{imprime el data frame resultante en consola},
#' en lugar de generar un gráfico. No requiere \code{plot_type}.
#'
#' @examples
#' \dontrun{
#' # Ejemplo de uso:
#' # 1. Gráfico de Barras simple
#' config_bar <- list(
#' list(
#' data = iris,
#' data_type = "pct",
#' plot_type = "bar",
#' col_name = "Species",
#' output_path = tempdir() # Ruta de guardado
#' )
#' )
#'
#' generate_graphs(config_bar, interactive = FALSE, save_report = FALSE)
#'
#' # 2. Múltiples gráficos con reporte automático (no interactivo)
#' config_multiple <- list(
#' list(data = df1, data_type = "pct", plot_type = "bar", col_name = "var1", output_path = tempdir()),
#' list(data = df2, data_type = "feedback", plot_type = "stacked", col_name = "var2", output_path = tempdir())
#' )
#'
#' generate_graphs(config_multiple, interactive = FALSE)
#' }
#'
#' @importFrom purrr walk
#'
#' @export
generate_graphs <- function(config_list, save_report = TRUE, interactive = TRUE) {

  output_report <- NULL
  file_ext <- NULL

  # 1. CONFIGURACIÓN DEL REPORTE
  if (save_report) {

    report_config <- setup_report_file(interactive)
    output_report <- report_config$path
    file_ext <- report_config$ext
  }

  # 2. FUNCIÓN DE PROCESAMIENTO PRINCIPAL
  process_graphs <- function() {
    purrr::walk(config_list, function(config) {

      # Manejo de data_type (transformación)
      if (is.data.frame(config$data_type)) {
        result <- config$data_type
      } else if (is.character(config$data_type) && length(config$data_type) == 1) {
        result <- switch(config$data_type,
                         "pct" = summarize_categorical_pct(
                           data = config$data,
                           col_name = config$col_name,
                           weight_col = if (!is.null(config$weight_col)) config$weight_col else "weight",
                           data_filter = config$data_filter,
                           graph_filter = config$graph_filter,
                           x_order = config$x_order,
                           verbose = if (!is.null(config$verbose)) config$verbose else TRUE
                         ),
                         "open" = summarize_open_response(
                           data = config$data,
                           col_name = config$col_name,
                           weight_col = if (!is.null(config$weight_col)) config$weight_col else "weight",
                           data_filter = config$data_filter,
                           verbose = if (!is.null(config$verbose)) config$verbose else TRUE
                         ),
                         "feedback" = summarize_visit_feedback(
                           data = config$data,
                           col_name = config$col_name,
                           weight_col = if (!is.null(config$weight_col)) config$weight_col else "weight",
                           data_filter = config$data_filter,
                           verbose = if (!is.null(config$verbose)) config$verbose else TRUE
                         ),
                         "sankey" = {
                           obtain_sankey(
                             data = config$data,
                             weight_col = if (!is.null(config$weight_col)) config$weight_col else "weight",
                             data_filter = config$data_filter,
                             pairs = config$pairs
                           )
                         },
                         "calif" = analyze_ratings_comments(
                           data = config$data,
                           rating_col = config$rating_col,
                           weight_col = if (!is.null(config$weight_col)) config$weight_col else "weight",
                           col_name = config$col_name,
                           data_filter = config$data_filter,
                           positive_keywords = if (!is.null(config$positive_keywords)) config$positive_keywords else c("Excelente", "Buena", "Positiva"),
                           negative_keywords = if (!is.null(config$negative_keywords)) config$negative_keywords else c("Regular", "Mala", "Pésima", "Negativa")
                         ),
                         stop("Tipo de transformacion de datos invalido. Usar 'pct', 'open', 'sankey', 'feedback' o 'calif'.")
        )
      } else {
        stop("El campo 'data_type' debe ser un data.frame o un string de longitud 1.")
      }

      # Generación del gráfico
      if (is.character(config$data_type) && config$data_type == "sankey") {
        cat("\n--- Datos para Sankey preparados. Resultado:\n")
        return(result)
      } else {
        # Lógica de 'do.call' para cada tipo de gráfico (bar, pie, stacked, rating)
        switch(config$plot_type,
               "bar" = {
                 bar_args <- list(
                   data = result,
                   col_name = config$col_name,
                   segment = config$segment,
                   rotate = config$rotate,
                   incline_text = config$incline_text,
                   division = config$division,
                   right_margin = config$right_margin,
                   limit = config$limit,
                   y_scale = config$y_scale,
                   x_order = config$x_order,
                   custom_levels = config$custom_levels,
                   fill_manual = config$fill_manual,
                   width_plot = config$width_plot,
                   height_plot = config$height_plot,
                   output_path = config$output_path
                 )
                 bar_args <- bar_args[!sapply(bar_args, is.null)]
                 do.call(bar_chart, bar_args)
               },
               "pie" = {
                 pie_args <- list(
                   data = result,
                   col_name = config$col_name,
                   plot_title = config$plot_title,
                   legend_title = config$legend_title,
                   text_color = config$text_color,
                   font_size = config$font_size,
                   out_label = config$out_label,
                   switch = config$switch,
                   width_plot = config$width_plot,
                   height_plot = config$height_plot,
                   custom_colors = config$custom_colors,
                   x_coord = config$x_coord,
                   y_coord = config$y_coord,
                   label_position = config$label_position,
                   output_path = config$output_path
                 )
                 pie_args <- pie_args[!sapply(pie_args, is.null)]
                 do.call(pie_chart, pie_args)
               },
               "stacked" = {
                 feedback_args <- list(
                   data = result,
                   col_name = config$col_name,
                   width_plot = config$width_plot,
                   height_plot = config$height_plot,
                   right_margin = config$right_margin,
                   rotate = config$rotate,
                   incline_text = config$incline_text,
                   custom_levels = config$custom_levels,
                   fill_manual = config$fill_manual,
                   show_labels = config$show_labels,
                   legend_position = config$legend_position,
                   output_path = config$output_path
                 )
                 feedback_args <- feedback_args[!sapply(feedback_args, is.null)]
                 do.call(stacked_feedback_chart, feedback_args)
               },
               "rating" = {
                 comp_args <- list(
                   data = result,
                   col_name = config$col_name,
                   width_plot_positive = config$width_plot_positive,
                   height_plot_positive = config$height_plot_positive,
                   width_plot_negative = config$width_plot_negative,
                   height_plot_negative = config$height_plot_negative,
                   limit = config$limit,
                   y_scale = config$y_scale,
                   type_score = config$type_score,
                   positive_ratings = config$positive_ratings,
                   negative_ratings = config$negative_ratings,
                   output_path = config$output_path
                 )
                 comp_args <- comp_args[!sapply(comp_args, is.null)]
                 do.call(rating_plot, comp_args)
               },
               stop("Tipo de grafico invalido. Usar 'bar', 'pie', 'stacked' o 'rating'.")
        )
      }
    })
  }

  # 3. EJECUCIÓN CON/SIN CAPTURA
  if (!save_report) {
    # Ejecutar directamente sin capturar
    process_graphs()
    cat("\n✓ Gráficos generados exitosamente (sin reporte)\n")
    return(invisible(NULL))
  }

  # Si save_report = TRUE, capturar todo el output
  output_messages <- capture.output({
    output_warnings <- capture.output({
      process_graphs()
    }, type = "message")
  }, type = "output")

  # 4. GENERAR REPORTE
  all_output <- c(output_messages, output_warnings)

  # Invocar la función auxiliar para escribir el reporte
  write_report(all_output, output_report, file_ext)

  invisible(NULL)
}
