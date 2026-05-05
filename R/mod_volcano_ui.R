#' Volcano plot module UI
#'
#' @param id Module id.
#' @import shiny
#' @noRd
mod_volcano_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("ggvolcano"),
    sidebarLayout(
      sidebarPanel(
        width = 4,
        radioButtons(
          ns("data_source"),
          "Data source",
          choices = c("Bundled example data" = "example", "Upload file" = "upload"),
          selected = "example"
        ),
        helpText("The bundled example data is loaded from inst/extdata/example.csv."),
        fileInput(ns("data_file"), "Data file", accept = c(".csv", ".tsv", ".txt")),
        checkboxInput(ns("header"), "Header row", TRUE),
        selectInput(
          ns("separator"),
          "Separator",
          choices = c(Comma = ",", Tab = "\t", Semicolon = ";"),
          selected = ","
        ),
        tags$hr(),
        uiOutput(ns("mapping_controls")),
        tags$hr(),
        tabsetPanel(
          type = "tabs",
          tabPanel(
            "Text",
            textInput(ns("plot_title"), "Title", "Volcano plot"),
            textInput(ns("plot_subtitle"), "Subtitle", ""),
            textInput(ns("plot_caption"), "Caption", ""),
            textInput(ns("xlab"), "X label", "Log2 fold change"),
            textInput(ns("ylab"), "Y label", "-Log10(P)"),
            selectInput(
              ns("legend_position"),
              "Legend position",
              choices = c("right", "left", "top", "bottom", "none"),
              selected = "right"
            ),
            textInput(ns("legend_ns"), "Legend label: NS", "NS"),
            textInput(ns("legend_fc"), "Legend label: FC", "Log2 FC"),
            textInput(ns("legend_p"), "Legend label: p-value", "p-value"),
            textInput(ns("legend_both"), "Legend label: both", "p-value and log2 FC"),
            numericInput(ns("legend_label_size"), "Legend label size", 14, min = 1),
            numericInput(ns("legend_icon_size"), "Legend icon size", 5, min = 1)
          ),
          tabPanel(
            "Thresholds",
            numericInput(ns("pval_cutoff"), "P-value cutoff", 1e-6, min = 0),
            numericInput(ns("logfc_cutoff"), "Log2 fold-change cutoff", 1, min = 0),
            checkboxInput(ns("auto_x_limits"), "Auto x limits", TRUE),
            fluidRow(
              column(6, numericInput(ns("x_min"), "X min", -5)),
              column(6, numericInput(ns("x_max"), "X max", 5))
            ),
            checkboxInput(ns("auto_y_limits"), "Auto y limits", TRUE),
            fluidRow(
              column(6, numericInput(ns("y_min"), "Y min", 0)),
              column(6, numericInput(ns("y_max"), "Y max", 20))
            ),
            checkboxInput(ns("add_horizontal_line"), "Add extra horizontal line", FALSE),
            textInput(ns("horizontal_line"), "Horizontal p-value(s)", "1e-8"),
            selectInput(
              ns("horizontal_line_type"),
              "Horizontal line type",
              choices = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
              selected = "longdash"
            ),
            textInput(ns("horizontal_line_color"), "Horizontal line color", "black"),
            numericInput(ns("horizontal_line_width"), "Horizontal line width", 0.4, min = 0)
          ),
          tabPanel(
            "Points",
            numericInput(ns("point_size"), "Point size", 1.5, min = 0),
            sliderInput(ns("point_alpha"), "Point alpha", min = 0, max = 1, value = 0.9, step = 0.05),
            fluidRow(
              column(6, numericInput(ns("shape_ns"), "Shape NS", 19)),
              column(6, textInput(ns("color_ns"), "Color NS", "grey30"))
            ),
            fluidRow(
              column(6, numericInput(ns("shape_fc"), "Shape FC", 19)),
              column(6, textInput(ns("color_fc"), "Color FC", "#00CD6C"))
            ),
            fluidRow(
              column(6, numericInput(ns("shape_p"), "Shape P", 19)),
              column(6, textInput(ns("color_p"), "Color P", "#009ADE"))
            ),
            fluidRow(
              column(6, numericInput(ns("shape_both"), "Shape both", 19)),
              column(6, textInput(ns("color_both"), "Color both", "#FF1F5B"))
            ),
            checkboxInput(ns("use_gradient"), "Use p-value color gradient", FALSE),
            textInput(ns("gradient_low"), "Gradient low color", "yellow"),
            textInput(ns("gradient_high"), "Gradient high color", "red"),
            textInput(ns("gradient_limits"), "Gradient limits", ""),
            textInput(ns("gradient_breaks"), "Gradient breaks", ""),
            textInput(ns("gradient_labels"), "Gradient labels", "")
          ),
          tabPanel(
            "Labels",
            numericInput(ns("label_size"), "Label size", 2.5, min = 0),
            textInput(ns("label_color"), "Label color", "black"),
            selectInput(ns("label_face"), "Label face", choices = c("plain", "bold", "italic", "bold.italic")),
            checkboxInput(ns("label_parse"), "Parse labels", FALSE),
            numericInput(ns("connector_width"), "Connector width", 0.5, min = 0),
            textInput(ns("connector_color"), "Connector color", "grey10"),
            selectInput(ns("arrow_type"), "Arrow type", choices = c("closed", "open")),
            selectInput(ns("arrow_ends"), "Arrow ends", choices = c("first", "last", "both")),
            numericInput(ns("arrow_length"), "Arrow length", 0.01, min = 0),
            selectInput(ns("connector_direction"), "Connector direction", choices = c("both", "x", "y")),
            checkboxInput(ns("draw_arrowheads"), "Draw arrowheads", TRUE)
          ),
          tabPanel(
            "Lines",
            selectInput(
              ns("cutoff_line_type"),
              "Cutoff line type",
              choices = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
              selected = "longdash"
            ),
            textInput(ns("cutoff_line_color"), "Cutoff line color", "black"),
            numericInput(ns("cutoff_line_width"), "Cutoff line width", 0.4, min = 0),
            checkboxInput(ns("grid_major"), "Major gridlines", TRUE),
            checkboxInput(ns("grid_minor"), "Minor gridlines", TRUE),
            selectInput(ns("plot_border"), "Plot border", choices = c("partial", "full", "none")),
            numericInput(ns("border_width"), "Border width", 0.8, min = 0),
            textInput(ns("border_color"), "Border color", "black")
          ),
          tabPanel(
            "Shade",
            checkboxInput(ns("use_shade"), "Shade selected variables", FALSE),
            textAreaInput(ns("shade_variables"), "Variables to shade", "", rows = 4),
            textInput(ns("shade_fill"), "Shade fill", "grey70"),
            sliderInput(ns("shade_alpha"), "Shade alpha", min = 0, max = 1, value = 0.3, step = 0.05),
            numericInput(ns("shade_size"), "Shade contour size", 0.3, min = 0),
            numericInput(ns("shade_bins"), "Shade bins", 5, min = 1)
          )
        )
      ),
      mainPanel(
        width = 8,
        plotOutput(ns("volcano_plot"), height = "720px"),
        fluidRow(
          column(6, downloadButton(ns("download_plot"), "Download plot")),
          column(
            2,
            selectInput(
              ns("download_format"),
              "Format",
              choices = c("PNG" = "png", "PDF" = "pdf", "SVG" = "svg"),
              selected = "png"
            )
          ),
          column(2, numericInput(ns("download_width"), "Width", 8, min = 1)),
          column(2, numericInput(ns("download_height"), "Height", 6, min = 1))
        ),
        tags$hr(),
        verbatimTextOutput(ns("plot_message")),
        tableOutput(ns("data_preview"))
      )
    )
  )
}
