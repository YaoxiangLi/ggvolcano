#' Volcano plot module server
#'
#' @param id Module id.
#'
#' @noRd
mod_volcano_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    `%||%` <- function(x, y) {
      if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
    }

    split_values <- function(value) {
      value <- trimws(value %||% "")
      if (!nzchar(value)) {
        return(character())
      }
      trimws(unlist(strsplit(value, "[,\n\r]+")))
    }

    numeric_values <- function(value) {
      values <- split_values(value)
      if (!length(values)) {
        return(NULL)
      }
      parsed <- suppressWarnings(as.numeric(values))
      if (any(is.na(parsed))) {
        stop("Numeric fields must contain comma- or newline-separated numbers.")
      }
      parsed
    }

    default_column <- function(cols, preferred, fallback = NULL) {
      matched <- preferred[preferred %in% cols]
      if (length(matched)) {
        return(matched[1])
      }
      if (!is.null(fallback) && length(fallback) && !is.na(fallback[1])) {
        return(fallback[1])
      }
      if (length(cols)) cols[1] else character(0)
    }

    normalize_names <- function(data) {
      names(data) <- make.names(names(data), unique = TRUE)
      data
    }

    app_data <- reactive({
      if (identical(input$data_source, "example")) {
        path <- system.file("extdata", "example.csv", package = "ggvolcano")
        validate(need(nzchar(path), "Bundled example data was not found."))
        normalize_names(utils::read.csv(path, check.names = TRUE))
      } else {
        validate(need(!is.null(input$data_file), "Upload a CSV, TSV, or TXT file, or choose bundled example data."))
        normalize_names(utils::read.table(
          input$data_file$datapath,
          header = isTRUE(input$header),
          sep = input$separator,
          quote = "\"",
          comment.char = "",
          check.names = TRUE
        ))
      }
    })

    output$mapping_controls <- renderUI({
      data <- app_data()
      cols <- names(data)
      numeric_cols <- cols[vapply(data, is.numeric, logical(1))]
      label_choices <- c(None = "", "Row names" = "rownames", cols)
      logfc_default <- default_column(cols, c("log2FoldChange", "logFC", "log2FC"), numeric_cols)
      pval_default <- default_column(cols, c("pvalue", "p.value", "padj", "adj.P.Val"), setdiff(numeric_cols, logfc_default))
      label_default <- default_column(cols, c("X", "gene", "Gene", "gene_id", "symbol"), "")
      ns <- session$ns

      tagList(
        selectInput(ns("logfc_col"), "Log2 fold-change column", choices = cols, selected = logfc_default),
        selectInput(ns("pval_col"), "P-value column", choices = cols, selected = pval_default),
        selectInput(ns("label_col"), "Label source", choices = label_choices, selected = label_default)
      )
    })

    plot_args <- reactive({
      data <- app_data()
      req(input$logfc_col, input$pval_col)
      validate(
        need(length(names(data)) > 0, "The selected data has no columns."),
        need(input$logfc_col %in% names(data), "Choose a log2 fold-change column."),
        need(input$pval_col %in% names(data), "Choose a p-value column."),
        need(is.numeric(data[[input$logfc_col]]), "The log2 fold-change column must be numeric."),
        need(is.numeric(data[[input$pval_col]]), "The p-value column must be numeric."),
        need(input$pval_cutoff > 0, "The p-value cutoff must be greater than zero."),
        need(input$logfc_cutoff >= 0, "The log2 fold-change cutoff must be non-negative."),
        need(isTRUE(input$auto_x_limits) || input$x_min < input$x_max, "X min must be less than X max."),
        need(isTRUE(input$auto_y_limits) || input$y_min < input$y_max, "Y min must be less than Y max.")
      )

      point_aes <- list(
        size = input$point_size,
        shape = c(input$shape_ns, input$shape_fc, input$shape_p, input$shape_both),
        color = c(input$color_ns, input$color_fc, input$color_p, input$color_both),
        alpha = input$point_alpha
      )

      if (isTRUE(input$use_gradient)) {
        point_aes$color_gradient <- c(input$gradient_low, input$gradient_high)
        point_aes$color_gradient_limits <- numeric_values(input$gradient_limits)
        point_aes$color_gradient_breaks <- numeric_values(input$gradient_breaks)
        gradient_labels <- split_values(input$gradient_labels)
        point_aes$color_gradient_labels <- if (length(gradient_labels)) gradient_labels else NULL
      }

      shade_options <- NULL
      shade_variables <- split_values(input$shade_variables)
      if (isTRUE(input$use_shade) && length(shade_variables)) {
        shade_options <- list(
          variables = shade_variables,
          fill = input$shade_fill,
          alpha = input$shade_alpha,
          size = input$shade_size,
          bins = input$shade_bins
        )
      }

      list(
        data = data,
        labels = input$label_col %||% "",
        logFC_col = input$logfc_col,
        pval_col = input$pval_col,
        x_limits = if (isTRUE(input$auto_x_limits)) {
          c(min(data[[input$logfc_col]], na.rm = TRUE) - 1.5, max(data[[input$logfc_col]], na.rm = TRUE) + 1.5)
        } else {
          c(input$x_min, input$x_max)
        },
        y_limits = if (isTRUE(input$auto_y_limits)) NULL else c(input$y_min, input$y_max),
        xlab = input$xlab,
        ylab = input$ylab,
        title = input$plot_title,
        subtitle = input$plot_subtitle,
        caption = if (nzchar(input$plot_caption %||% "")) input$plot_caption else paste0("total = ", nrow(data), " variables"),
        pval_cutoff = input$pval_cutoff,
        logFC_cutoff = input$logfc_cutoff,
        cutoff_line = list(
          type = input$cutoff_line_type,
          color = input$cutoff_line_color,
          width = input$cutoff_line_width
        ),
        point_aes = point_aes,
        label_aes = list(
          size = input$label_size,
          color = input$label_color,
          face = input$label_face,
          parse = input$label_parse
        ),
        legend_aes = list(
          labels = c(input$legend_ns, input$legend_fc, input$legend_p, input$legend_both),
          position = input$legend_position,
          label_size = input$legend_label_size,
          icon_size = input$legend_icon_size
        ),
        shade_options = shade_options,
        connector_aes = list(
          line_width = input$connector_width,
          arrow_type = input$arrow_type,
          arrow_ends = input$arrow_ends,
          arrow_length = grid::unit(input$arrow_length, "npc"),
          line_color = input$connector_color,
          direction = input$connector_direction,
          draw_arrowheads = input$draw_arrowheads
        ),
        gridlines = list(major = input$grid_major, minor = input$grid_minor),
        plot_border = input$plot_border,
        border_width = input$border_width,
        border_color = input$border_color,
        horizontal_line = if (isTRUE(input$add_horizontal_line)) numeric_values(input$horizontal_line) else NULL,
        horizontal_line_aes = list(
          type = input$horizontal_line_type,
          color = input$horizontal_line_color,
          width = input$horizontal_line_width
        )
      )
    })

    volcano_plot <- reactive({
      args <- plot_args()
      do.call(ggvolcano, args)
    })

    output$volcano_plot <- renderPlot({
      volcano_plot()
    })

      output$plot_message <- renderPrint({
        data <- app_data()
        cat(
          "Data source:",
          if (identical(input$data_source, "upload")) "uploaded file" else "bundled example data (inst/extdata/example.csv)",
          "\n"
        )
    cat(nrow(data), "rows x", ncol(data), "columns\n")
    cat("Numeric columns:", paste(names(data)[vapply(data, is.numeric, logical(1))], collapse = ", "), "\n")
  })

    output$data_preview <- renderTable({
      utils::head(app_data(), 8)
    }, striped = TRUE, bordered = TRUE, width = "100%")

    output$download_plot <- downloadHandler(
      filename = function() {
        paste0("ggvolcano-", Sys.Date(), ".", input$download_format %||% "png")
      },
      content = function(file) {
        plot <- volcano_plot()
        width <- input$download_width
        height <- input$download_height
        format <- input$download_format %||% "png"

        if (identical(format, "pdf")) {
          grDevices::pdf(file, width = width, height = height)
          on.exit(grDevices::dev.off(), add = TRUE)
          print(plot)
        } else if (identical(format, "svg")) {
          grDevices::svg(file, width = width, height = height)
          on.exit(grDevices::dev.off(), add = TRUE)
          print(plot)
        } else {
          ggplot2::ggsave(
            filename = file,
            plot = plot,
            width = width,
            height = height,
            units = "in",
            dpi = 300
          )
        }
      }
    )
  })
}
