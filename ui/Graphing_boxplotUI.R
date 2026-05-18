#This tab corresponds to the "BoxPlot" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

BOXPLOT_CONTENT <- tagList(

  # Hidden backward-compat inputs
  shinyjs::hidden(
    div(id = "bp_hidden_compat",
      selectInput("boxplot_theme_choice", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw")
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("bp_tb_variables", "Variables", class = "dp-tb-btn"),
      actionButton("bp_tb_axis",      "Axis",      class = "dp-tb-btn"),
      actionButton("bp_tb_style",     "Style",     class = "dp-tb-btn"),
      actionButton("bp_tb_addons",    "Addons",    class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("boxplot_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "boxplot_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadBoxplot", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      ),
      actionButton("boxplot_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn")
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bp_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 4,
          radioGroupButtons(
            inputId = "boxplot_single_or_group", label = "Mode",
            choices = c("Single" = "single", "Grouped" = "group"),
            status = "primary"
          )
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.boxplot_single_or_group == 'single'",
            selectInput("boxplot_single_var", "Variable", choices = character()),
            prettyCheckbox("boxplot_convert_to_numeric", "Convert to numeric", value = FALSE)
          ),
          conditionalPanel(
            condition = "input.boxplot_single_or_group == 'group'",
            selectInput("boxplot_var",        "Y Variable",     choices = character()),
            selectInput("boxplot_factor_var", "Group Variable", choices = character())
          )
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bp_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("boxplot_title",  "Title",   value = "")),
        column(width = 4, textInput("boxplot_xlabel", "X Label", value = "")),
        column(width = 4, textInput("boxplot_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — range, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 3, numericInput("boxplot_yaxis_min", "Y min", value = 0)),
            column(width = 3, numericInput("boxplot_yaxis_max", "Y max", value = 100)),
            column(width = 3,
              switchInput("boxplot_axis_confirm", "Apply Range", labelWidth = "90px")
            ),
            column(width = 1,
              prettyCheckbox("boxplot_log_x", "Log X", value = FALSE)
            ),
            column(width = 1,
              prettyCheckbox("boxplot_log_y", "Log Y", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("boxplot_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("boxplot_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("boxplot_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("boxplot_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("boxplot_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("boxplot_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("boxplot_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("boxplot_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bp_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "boxplot_pub_style",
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
          sliderInput("boxplot_width", "Box width", min = 0, max = 1, step = 0.1, value = 0.5)
        ),
        column(width = 2,
          sliderInput("boxplot_strata_alpha", "Transparency", min = 0, max = 1, step = 0.1, value = 1)
        )
      ),
      fluidRow(
        column(width = 4,
          conditionalPanel(
            condition = "input.boxplot_single_or_group == 'single'",
            fluidRow(
              column(6, colourInput("box_single_color_fill",    "Fill color",    value = "white")),
              column(6, colourInput("box_single_color_outline", "Outline color", value = "black"))
            )
          ),
          conditionalPanel(
            condition = "input.boxplot_single_or_group == 'group'",
            div(class = "gp-strata-scroll",
              fluidRow(
                column(6, uiOutput("boxplot_strata_color_options_popdown")),
                column(6, uiOutput("boxplot_strata_fill_options_popdown"))
              )
            )
          )
        ),
        column(width = 4,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("boxplot_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("boxplot_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 2,
          selectInput(
            inputId  = "boxplot_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 2,
          textInput("boxplot_legend_title", "Legend title", value = "")
        )
      )
    )
  ),

  # ── Panel: Addons ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bp_panel_addons", class = "dp-panel",
      div(class = "dp-panel-title", "Addons"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("boxplot_plot_flip",       "Flip axis",               value = FALSE),
          prettyCheckbox("boxplot_notched",          "Notched",                 value = FALSE),
          prettyCheckbox("boxplot_plot_mean_points", "Mean points",             value = FALSE),
          prettyCheckbox("boxplot_plot_dotplot",     "Dot plot inside",         value = FALSE),
          conditionalPanel(
            condition = "input.boxplot_plot_dotplot",
            sliderInput("boxplot_plot_dotplot_size", "Dot size", min = 0.1, max = 2, value = 1, step = 0.1)
          ),
          prettyCheckbox("boxplot_plot_jitterplot",  "Jitter plot inside",      value = FALSE),
          conditionalPanel(
            condition = "input.boxplot_single_or_group == 'group'",
            prettyCheckbox("boxplot_multi_varwidth", "Width ∝ sample size",    value = FALSE)
          )
        ),
        column(width = 4,
          hr(),
          prettyCheckbox("boxplot_show_significance", "Show significance", value = FALSE),
          conditionalPanel(
            condition = "input.boxplot_show_significance",
            selectInput("boxplot_sig_test", "Comparison test",
                        choices = c("Wilcoxon"="wilcox.test","t-test"="t.test",
                                    "ANOVA"="anova","Kruskal-Wallis"="kruskal.test")),
            radioGroupButtons("boxplot_sig_label", "Label style",
                              choices  = c("Asterisks"="p.signif","p-value"="p.format"),
                              selected = "p.signif", status = "primary")
          )
        )
      )
    )
  ),

  # ── Plot output ──────────────────────────────────────────────────────────
  br(),
  shinycssloaders::withSpinner(
    jqui_resizable(plotOutput(outputId = "BoxPlot"))
  )

) # end BOXPLOT_CONTENT
SUBTAB_BOXPLOT <- tabItem(tabName = "TAB_BOXPLOT", BOXPLOT_CONTENT)
