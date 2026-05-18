#This tab corresponds to the "Scatter" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

SCATTER_CONTENT <- tagList(

  # Hidden inputs kept for server backward-compatibility
  shinyjs::hidden(
    div(id = "sc_hidden_compat",
      selectInput("scatter_theme_choice", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw"),
      # Always-on custom position for equation display
      checkboxInput("scatter_regression_customPosition", NULL, value = TRUE)
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("sc_tb_variables",  "Variables",  class = "dp-tb-btn"),
      actionButton("sc_tb_axis",       "Axis",       class = "dp-tb-btn"),
      actionButton("sc_tb_style",      "Style",      class = "dp-tb-btn"),
      actionButton("sc_tb_groups",     "Groups",     class = "dp-tb-btn"),
      actionButton("sc_tb_regression", "Regression", class = "dp-tb-btn"),
      actionButton("sc_tb_cluster",    "Cluster",    class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      actionButton("scatter_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("scatter_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "scatter_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadScatter", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      )
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 6,
          selectInput("scatter_xcol", "X Variable", choices = character())
        ),
        column(width = 6,
          selectInput("scatter_ycol", "Y Variable", choices = character())
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("scatter_title",  "Title",   value = "")),
        column(width = 4, textInput("scatter_xlabel", "X Label", value = "")),
        column(width = 4, textInput("scatter_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — ranges, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 2, numericInput("scatter_xaxis_min", "X min",  value = 1)),
            column(width = 2, numericInput("scatter_xaxis_max", "X max",  value = 10)),
            column(width = 2, numericInput("scatter_xstep",     "X step", value = 2)),
            column(width = 2, numericInput("scatter_yaxis_min", "Y min",  value = 1)),
            column(width = 2, numericInput("scatter_yaxis_max", "Y max",  value = 10)),
            column(width = 2, numericInput("scatter_ystep",     "Y step", value = 2))
          ),
          fluidRow(
            column(width = 3,
              switchInput("scatter_axis_confirm", "Apply Ranges", labelWidth = "100px")
            ),
            column(width = 3,
              prettyCheckbox("scatter_log_x", "Log Scale (X)", value = FALSE)
            ),
            column(width = 3,
              prettyCheckbox("scatter_log_y", "Log Scale (Y)", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("scatter_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("scatter_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("scatter_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("scatter_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("scatter_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("scatter_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("scatter_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("scatter_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "scatter_pub_style",
            label    = "Publication Style",
            choices  = c(
              "Default (ggplot2)"    = "default",
              "Minimal"              = "minimal",
              "Classic"              = "classic",
              "Publication (ggpubr)" = "pubr",
              "Nature / NPG"         = "nature",
              "NEJM"                 = "nejm",
              "JAMA"                 = "jama",
              "Lancet"               = "lancet",
              "JCO"                  = "jco",
              "APA / Greyscale"      = "apa"
            ),
            selected = "default"
          )
        ),
        column(width = 2,
          sliderInput("scatter_dot_size", "Point size", min = 0, max = 10, value = 1.5, step = 0.5)
        ),
        column(width = 2,
          pickerInput(
            inputId  = "scatter_dot_shape",
            label    = "Point shape",
            choices  = as.character(0:18),
            selected = "16",
            options  = list(size = 5)
          )
        ),
        column(width = 2,
          colourInput("scatter_dot_color", "Point color", value = "black")
        )
      ),
      fluidRow(
        column(width = 4,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("scatter_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("scatter_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 4,
          selectInput(
            inputId  = "scatter_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 4,
          textInput("scatter_legend_title", "Legend title", value = "")
        )
      )
    )
  ),

  # ── Panel: Groups ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_groups", class = "dp-panel",
      div(class = "dp-panel-title", "Groups"),
      fluidRow(
        column(width = 3,
          materialSwitch("scatter_strata_on", "Enable Grouping",
                         value = FALSE, status = "primary")
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.scatter_strata_on",
            pickerInput("scatter_strata_choices", "Group by", choices = character())
          )
        )
      ),
      conditionalPanel(
        condition = "input.scatter_strata_on",
        div(class = "dp-panel-note",
            "Per-group color, shape, and size can be customized below."),
        div(class = "gp-strata-scroll",
          fluidRow(
            column(width = 4, uiOutput("scatter_strata_color_options_popdown")),
            column(width = 4, uiOutput("scatter_strata_dot_options_popdown")),
            column(width = 4, uiOutput("scatter_strata_dotsize_options_popdown"))
          )
        )
      )
    )
  ),

  # ── Panel: Regression ────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_regression", class = "dp-panel",
      div(class = "dp-panel-title", "Regression"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("scatter_regression_checkbox", "Show regression line", value = FALSE)
        ),
        column(width = 3,
          prettyCheckbox("scatter_regression_LoessMethod", "Use Loess method", value = FALSE)
        ),
        column(width = 3,
          prettyCheckbox("scatter_regression_CI_interval_checkbox", "Show 95% CI", value = FALSE)
        ),
        column(width = 3,
          prettyCheckbox("scatter_regression_CI_interval_checkbox_strata",
                         "Per-group lines", value = FALSE)
        )
      ),
      conditionalPanel(
        condition = "input.scatter_regression_checkbox",
        fluidRow(
          column(width = 3,
            pickerInput("scatter_regression_lineType", "Line type",
                        choices  = c("solid","dashed","dotted","dotdash","twodash","longdash"),
                        selected = "solid")
          ),
          column(width = 3,
            colourInput("scatter_regression_lineColor", "Line color", value = "black")
          ),
          column(width = 3,
            sliderInput("scatter_regression_linesize", "Line size", 0, 5, 1, 0.5)
          ),
          column(width = 3,
            prettyCheckbox("scatter_regression_strata_fullrange",
                           "Full range lines", value = FALSE)
          )
        ),
        hr(),
        fluidRow(
          column(width = 3,
            prettyCheckbox("scatter_regression_equationDisplay",
                           "Show R²/equation", value = FALSE)
          )
        ),
        conditionalPanel(
          condition = "input.scatter_regression_equationDisplay",
          fluidRow(
            column(width = 3,
              pickerInput("scatter_regression_equation_size", "Equation size",
                          choices  = c("Small","Medium","Large"),
                          selected = "Medium")
            ),
            column(width = 3,
              radioButtons("scatter_regression_customPosition_choice", "Position type",
                           choices  = c("Relative","Numerical"),
                           inline   = TRUE)
            ),
            column(width = 6,
              conditionalPanel(
                condition = "input.scatter_regression_customPosition_choice == 'Relative'",
                fluidRow(
                  column(6, pickerInput("scatter_regression_relative_x", "X",
                                        choices = c("left","right"), selected = "left")),
                  column(6, pickerInput("scatter_regression_relative_y", "Y",
                                        choices = c("top","center","bottom"), selected = "top"))
                )
              ),
              conditionalPanel(
                condition = "input.scatter_regression_customPosition_choice == 'Numerical'",
                fluidRow(
                  column(6, textInput("scatter_regression_numerical_x", "X (0–1)", value = "0.1")),
                  column(6, textInput("scatter_regression_numerical_y", "Y (0–1)", value = "0.9"))
                )
              )
            )
          )
        )
      )
    )
  ),

  # ── Panel: Cluster ───────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "sc_panel_cluster", class = "dp-panel",
      div(class = "dp-panel-title", "K-means Clustering"),
      fluidRow(
        column(width = 3,
          materialSwitch("scatter_cluster_switch", "Enable clustering",
                         value = FALSE, status = "primary")
        ),
        column(width = 3,
          conditionalPanel(
            condition = "input.scatter_cluster_switch",
            sliderInput("scatter_cluster_slider", "Clusters (k)", value = 3, min = 1, max = 9)
          )
        ),
        column(width = 3,
          conditionalPanel(
            condition = "input.scatter_cluster_switch",
            checkboxInput("scatter_cluster_show_cluster_symbol",
                          "Show cluster centres", value = TRUE)
          )
        )
      ),
      conditionalPanel(
        condition = "input.scatter_cluster_switch && input.scatter_cluster_show_cluster_symbol",
        fluidRow(
          column(width = 3,
            sliderInput("scatter_cluster_symbol_size", "Centre size", 1, 20, 6)
          ),
          column(width = 3,
            pickerInput("scatter_cluster_symbol_type", "Centre shape",
                        choices  = as.character(0:18),
                        selected = "4",
                        options  = list(size = 5))
          )
        )
      )
    )
  ),

  # ── Plot output ──────────────────────────────────────────────────────────
  br(),
  shinycssloaders::withSpinner(
    jqui_resizable(plotOutput(outputId = "ScatterPlot"))
  )

) # end SCATTER_CONTENT
SUBTAB_SCATTER <- tabItem(tabName = "TAB_SCATTER", SCATTER_CONTENT)
