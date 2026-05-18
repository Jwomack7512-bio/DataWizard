#This tab corresponds to the "Line Plot" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

LINEPLOT_CONTENT <- tagList(

  # Hidden backward-compat inputs
  shinyjs::hidden(
    div(id = "lp_hidden_compat",
      selectInput("theme_output_line", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw")
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("lp_tb_variables", "Variables", class = "dp-tb-btn"),
      actionButton("lp_tb_axis",      "Axis",      class = "dp-tb-btn"),
      actionButton("lp_tb_style",     "Style",     class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("line_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "line_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadLine", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      ),
      actionButton("lineplot_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn")
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "lp_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 4,
          selectInput("lineplot_xvar", "X Variable", choices = character())
        ),
        column(width = 4,
          pickerInput("lineplot_yvar", "Y Variable(s)",
                      choices = character(), multiple = TRUE,
                      options = list(`actions-box` = TRUE, size = 10))
        ),
        column(width = 2,
          sliderInput("line_size_options", "Line size", min = 0, max = 3, value = 1, step = 0.5)
        ),
        column(width = 2,
          br(),
          prettyCheckbox("line_show_dots", "Show points", value = FALSE)
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "lp_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("line_title",  "Title",   value = "")),
        column(width = 4, textInput("line_xlabel", "X Label", value = "")),
        column(width = 4, textInput("line_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — ranges, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 2, numericInput("line_xaxis_min", "X min",  value = 1)),
            column(width = 2, numericInput("line_xaxis_max", "X max",  value = 10)),
            column(width = 2, numericInput("line_xstep",     "X step", value = 1)),
            column(width = 2, numericInput("line_yaxis_min", "Y min",  value = 1)),
            column(width = 2, numericInput("line_yaxis_max", "Y max",  value = 10)),
            column(width = 2, numericInput("line_ystep",     "Y step", value = 1))
          ),
          fluidRow(
            column(width = 3,
              switchInput("line_axis_confirm", "Apply Ranges", labelWidth = "100px")
            ),
            column(width = 3,
              prettyCheckbox("line_log_x", "Log Scale (X)", value = FALSE)
            ),
            column(width = 3,
              prettyCheckbox("line_log_y", "Log Scale (Y)", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("line_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("line_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("line_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("line_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("line_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("line_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("line_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("line_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "lp_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "line_pub_style",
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
        column(width = 4,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("line_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("line_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 2,
          selectInput(
            inputId  = "line_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 2,
          textInput("line_legend_title", "Legend title", value = "")
        )
      ),
      fluidRow(
        column(width = 6, uiOutput("line_color_options_popdown")),
        column(width = 6, uiOutput("line_type_options_popdown"))
      )
    )
  ),

  # ── Plot output ──────────────────────────────────────────────────────────
  br(),
  shinycssloaders::withSpinner(
    jqui_resizable(plotOutput(outputId = "LinePlot"))
  )

) # end LINEPLOT_CONTENT
SUBTAB_LINEPLOT <- tabItem(tabName = "TAB_LINEPLOT", LINEPLOT_CONTENT)
