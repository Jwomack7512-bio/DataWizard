#This tab corresponds to the "Histogram" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

HISTOGRAM_CONTENT <- tagList(

  # Hidden backward-compat inputs
  shinyjs::hidden(
    div(id = "hist_hidden_compat",
      selectInput("histogram_theme_choice", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw")
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("hist_tb_variables", "Variables",  class = "dp-tb-btn"),
      actionButton("hist_tb_axis",      "Axis",       class = "dp-tb-btn"),
      actionButton("hist_tb_style",     "Style",      class = "dp-tb-btn"),
      actionButton("hist_tb_groups",    "Groups",     class = "dp-tb-btn"),
      actionButton("hist_tb_addons",    "Addons",     class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      actionButton("histogram_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("histogram_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "histogram_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadHistogram", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      )
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "hist_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 4,
          selectInput("histogram_var", "Variable", choices = character())
        ),
        column(width = 4,
          radioGroupButtons(
            inputId = "histogram_bin_choice", label = "Bin sizing",
            choices = c("Number of Bins" = "Number of Bins",
                        "Width of Bins"  = "Numerical Width of Bins"),
            status = "primary"
          )
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.histogram_bin_choice == 'Number of Bins'",
            sliderInput("histogram_bins", "Number of bins", min = 1, max = 100, value = 10)
          ),
          conditionalPanel(
            condition = "input.histogram_bin_choice == 'Numerical Width of Bins'",
            textInput("histogram_binwidth", "Bin width", value = "", width = "150px")
          )
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "hist_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("histogram_title",  "Title",   value = "")),
        column(width = 4, textInput("histogram_xlabel", "X Label", value = "")),
        column(width = 4, textInput("histogram_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — ranges, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 3, numericInput("histogram_yaxis_min", "Y min", value = 0)),
            column(width = 3, numericInput("histogram_yaxis_max", "Y max", value = 100)),
            column(width = 3,
              switchInput("histogram_axis_confirm", "Apply Range", labelWidth = "90px")
            ),
            column(width = 1,
              prettyCheckbox("histogram_log_x", "Log X", value = FALSE)
            ),
            column(width = 1,
              prettyCheckbox("histogram_log_y", "Log Y", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("histogram_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("histogram_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("histogram_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("histogram_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("histogram_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("histogram_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("histogram_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("histogram_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "hist_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "histogram_pub_style",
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
          colourInput("histogram_fill",  "Fill color",    value = "white")
        ),
        column(width = 2,
          colourInput("histogram_color", "Outline color", value = "black")
        ),
        column(width = 2,
          pickerInput("histogram_linetype", "Line type",
                      choices = c("blank","solid","dashed","dotted","dotdash","twodash","longdash"),
                      selected = "solid")
        )
      ),
      fluidRow(
        column(width = 4,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("histogram_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("histogram_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 4,
          selectInput(
            inputId  = "histogram_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 4,
          textInput("histogram_legend_title", "Legend title", value = "")
        )
      )
    )
  ),

  # ── Panel: Groups ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "hist_panel_groups", class = "dp-panel",
      div(class = "dp-panel-title", "Groups"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("histogram_strata_on", "Enable Grouping", value = FALSE)
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.histogram_strata_on",
            pickerInput("histogram_strata_choices", "Group by", choices = character())
          )
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.histogram_strata_on",
            pickerInput("histogram_strata_overlap_position", "Overlap mode",
                        choices = c("stack","identity","dodge"), selected = "stack"),
            sliderInput("histogram_strate_alpha", "Transparency",
                        min = 0, max = 1, step = 0.1, value = 0.5)
          )
        )
      ),
      conditionalPanel(
        condition = "input.histogram_strata_on",
        div(class = "gp-strata-scroll",
          fluidRow(
            column(width = 6, uiOutput("histogram_strata_color_options_popdown")),
            column(width = 6, uiOutput("histogram_strata_fill_options_popdown"))
          )
        )
      )
    )
  ),

  # ── Panel: Addons ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "hist_panel_addons", class = "dp-panel",
      div(class = "dp-panel-title", "Addons"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("histogram_add_density_plot", "Density curve", value = FALSE)
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.histogram_add_density_plot && !input.histogram_strata_on",
            sliderInput("histogram_density_plot_alpha", "Density alpha",
                        min = 0, max = 1, step = 0.1, value = 0.2),
            colourInput("histogram_density_plot_color", "Density color", value = "red")
          )
        )
      ),
      fluidRow(
        column(width = 3,
          conditionalPanel(
            condition = "!input.histogram_strata_on",
            prettyCheckbox("histogram_mean_line", "Mean line", value = FALSE)
          )
        )
      )
    )
  ),

  # ── Plot output ──────────────────────────────────────────────────────────
  br(),
  shinycssloaders::withSpinner(
    jqui_resizable(plotOutput(outputId = "HistogramPlot"))
  )

) # end HISTOGRAM_CONTENT
SUBTAB_HISTOGRAM <- tabItem(tabName = "TAB_HISTOGRAM", HISTOGRAM_CONTENT)
