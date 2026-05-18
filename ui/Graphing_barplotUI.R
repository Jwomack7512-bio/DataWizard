#This tab corresponds to the "BarChart" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  September 9, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

BARPLOT_CONTENT <- tagList(

  # Hidden backward-compat inputs
  shinyjs::hidden(
    div(id = "bar_hidden_compat",
      selectInput("barplot_theme_choice", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw")
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("bar_tb_variables", "Variables", class = "dp-tb-btn"),
      actionButton("bar_tb_axis",      "Axis",      class = "dp-tb-btn"),
      actionButton("bar_tb_style",     "Style",     class = "dp-tb-btn"),
      actionButton("bar_tb_addons",    "Addons",    class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("barplot_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "barplot_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadBarplot", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      ),
      actionButton("barplot_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn")
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bar_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 4,
          radioGroupButtons(
            inputId = "barplot_single_or_group", label = "Mode",
            choices = c("Count" = "Count", "Single Group" = "Single Group", "Multi Group" = "Multi Group"),
            status = "primary"
          )
        ),
        column(width = 8,
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Count'",
            selectInput("barplot_count_var", "Variable to Count", choices = character())
          ),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Single Group'",
            fluidRow(
              column(6, selectInput("barplot_var",        "Y Variable (continuous)", choices = character())),
              column(6, selectInput("barplot_factor_var", "X Variable (group)",      choices = character()))
            )
          ),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Multi Group'",
            fluidRow(
              column(4, selectInput("barplot_var",         "Y Variable",       choices = character())),
              column(4, selectInput("barplot_factor_var",  "X Variable",       choices = character())),
              column(4, selectInput("barplot_factor_fill", "Split / Fill Var", choices = character()))
            )
          )
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bar_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("barplot_title",  "Title",   value = "")),
        column(width = 4, textInput("barplot_xlabel", "X Label", value = "")),
        column(width = 4, textInput("barplot_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — range, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 3, numericInput("barplot_yaxis_min", "Y min", value = 0)),
            column(width = 3, numericInput("barplot_yaxis_max", "Y max", value = 100)),
            column(width = 3,
              switchInput("barplot_axis_confirm", "Apply Range", labelWidth = "90px")
            ),
            column(width = 1,
              prettyCheckbox("barplot_log_x", "Log X", value = FALSE)
            ),
            column(width = 1,
              prettyCheckbox("barplot_log_y", "Log Y", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("barplot_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("barplot_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("barplot_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("barplot_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("barplot_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("barplot_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("barplot_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("barplot_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bar_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "barplot_pub_style",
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
          sliderInput("barplot_bar_width", "Bar width", min = 0, max = 1, step = 0.1, value = 0.5)
        )
      ),
      fluidRow(
        column(width = 6,
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Count'",
            fluidRow(
              column(6, colourInput("bar_count_color_fill",    "Fill color",    value = "white")),
              column(6, colourInput("bar_count_color_outline", "Outline color", value = "black"))
            )
          ),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Single Group'",
            fluidRow(
              column(6, colourInput("bar_single_color_fill",    "Fill color",    value = "blue")),
              column(6, colourInput("bar_single_color_outline", "Outline color", value = "white"))
            )
          ),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Multi Group'",
            div(class = "gp-strata-scroll",
              fluidRow(
                column(6, uiOutput("barplot_strata_color_options_popdown")),
                column(6, uiOutput("barplot_strata_fill_options_popdown"))
              )
            )
          )
        ),
        column(width = 3,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("barplot_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("barplot_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 2,
          selectInput(
            inputId  = "barplot_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 1,
          textInput("barplot_legend_title", "Legend title", value = "")
        )
      )
    )
  ),

  # ── Panel: Addons ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "bar_panel_addons", class = "dp-panel",
      div(class = "dp-panel-title", "Addons"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("barplot_plot_flip", "Flip axis", value = FALSE),
          hr(),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Single Group'",
            prettyCheckbox("barplot_show_labels",        "Show values outside bars", value = FALSE),
            prettyCheckbox("barplot_show_labels_inside", "Show values inside bars",  value = FALSE)
          ),
          conditionalPanel(
            condition = "input.barplot_single_or_group == 'Multi Group'",
            radioGroupButtons(
              inputId  = "barplot_stacked_or_dodge", label = "Layout",
              choices  = c("Side-by-Side", "Stacked", "% Stacked"),
              selected = "Side-by-Side", status = "primary"
            ),
            prettyCheckbox("barplot_multi_show_values_inside", "Show values inside", value = FALSE),
            prettyCheckbox("barplot_multi_facet", "Facet", value = FALSE),
            conditionalPanel(
              condition = "input.barplot_multi_facet",
              selectInput("barplot_multi_facet_options", "Facet variable", choices = character())
            )
          )
        ),
        column(width = 4,
          hr(),
          conditionalPanel(
            condition = "input.barplot_single_or_group != 'Count'",
            prettyCheckbox("barplot_error_bars", "Add error bars", value = FALSE),
            conditionalPanel(
              condition = "input.barplot_error_bars",
              radioGroupButtons(
                inputId  = "barplot_error_type", label = "Error bar type",
                choices  = c("SD", "SEM", "95% CI"),
                selected = "SD", status = "primary"
              ),
              sliderInput("barplot_errorbar_width", "Cap width", min = 0, max = 1, value = 0.2, step = 0.05)
            )
          ),
          hr(),
          prettyCheckbox("barplot_show_significance", "Show significance", value = FALSE),
          conditionalPanel(
            condition = "input.barplot_show_significance",
            selectInput("barplot_sig_test", "Comparison test",
                        choices = c("Wilcoxon"="wilcox.test","t-test"="t.test",
                                    "ANOVA"="anova","Kruskal-Wallis"="kruskal.test")),
            radioGroupButtons("barplot_sig_label", "Label style",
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
    jqui_resizable(plotOutput(outputId = "BarPlot"))
  )

) # end BARPLOT_CONTENT
SUBTAB_BARPLOT <- tabItem(tabName = "TAB_BARPLOT", BARPLOT_CONTENT)
