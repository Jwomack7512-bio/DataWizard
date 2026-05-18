#This tab corresponds to the "Violin Plot" SubTab (under Graphing Tab) of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  August 18, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

VIOLIN_CONTENT <- tagList(

  # Hidden backward-compat inputs
  shinyjs::hidden(
    div(id = "vp_hidden_compat",
      selectInput("violin_theme_choice", NULL,
                  choices = c("gray","bw","linedraw","light","minimal","classic","void","dark"),
                  selected = "bw")
    )
  ),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("vp_tb_variables", "Variables", class = "dp-tb-btn"),
      actionButton("vp_tb_axis",      "Axis",      class = "dp-tb-btn"),
      actionButton("vp_tb_style",     "Style",     class = "dp-tb-btn"),
      actionButton("vp_tb_addons",    "Addons",    class = "dp-tb-btn")
    ),
    div(class = "dp-toolbar-sep"),
    div(class = "dp-toolbar-right",
      dropdownButton(
        size = "xs", circle = FALSE, status = "default",
        icon = icon("download"), label = "Export", right = TRUE,
        textInput("violin_download_title", NULL, placeholder = "Filename"),
        radioGroupButtons(
          inputId = "violin_download_radiobuttons", label = NULL,
          choices = c(".png", ".pdf", ".jpg"), individual = TRUE,
          checkIcon = list(
            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue")
          )
        ),
        downloadBttn("downloadViolin", label = "Download",
                     style = "unite", color = "primary", size = "sm")
      ),
      actionButton("violin_save_to_gallery", "Save to Gallery",
                   icon = icon("plus"), class = "dp-tb-btn")
    )
  ),

  # ── Panel: Variables ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "vp_panel_variables", class = "dp-panel",
      div(class = "dp-panel-title", "Variables"),
      fluidRow(
        column(width = 4,
          radioGroupButtons(
            inputId = "violinplot_single_or_group", label = "Mode",
            choices = c("Single" = "single", "Grouped" = "group"),
            status = "primary"
          )
        ),
        column(width = 4,
          conditionalPanel(
            condition = "input.violinplot_single_or_group == 'single'",
            selectInput("violin_single_var", "Variable", choices = character())
          ),
          conditionalPanel(
            condition = "input.violinplot_single_or_group == 'group'",
            selectInput("violin_var",        "Y Variable",     choices = character()),
            selectInput("violin_factor_var", "Group Variable", choices = character())
          )
        )
      )
    )
  ),

  # ── Panel: Axis ──────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "vp_panel_axis", class = "dp-panel",
      div(class = "dp-panel-title", "Axis"),
      fluidRow(
        column(width = 4, textInput("violin_title",  "Title",   value = "")),
        column(width = 4, textInput("violin_xlabel", "X Label", value = "")),
        column(width = 4, textInput("violin_ylabel", "Y Label", value = ""))
      ),
      tags$details(
        tags$summary(class = "dp-advanced-toggle", "Advanced — range, log scale, text sizes"),
        div(class = "dp-advanced-body",
          fluidRow(
            column(width = 3, numericInput("violin_yaxis_min", "Y min", value = 0)),
            column(width = 3, numericInput("violin_yaxis_max", "Y max", value = 100)),
            column(width = 3,
              switchInput("violin_axis_confirm", "Apply Range", labelWidth = "90px")
            ),
            column(width = 1,
              prettyCheckbox("violin_log_x", "Log X", value = FALSE)
            ),
            column(width = 1,
              prettyCheckbox("violin_log_y", "Log Y", value = FALSE)
            )
          ),
          hr(),
          fluidRow(
            column(width = 2, numericInput("violin_title_text_size",   "Title sz",   value = 22, min = 1)),
            column(width = 2, numericInput("violin_x_axis_title_size", "X-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("violin_y_axis_title_size", "Y-title sz", value = 12, min = 1)),
            column(width = 2, numericInput("violin_x_axis_text_size",  "X-text sz",  value = 10, min = 1)),
            column(width = 2, numericInput("violin_y_axis_text_size",  "Y-text sz",  value = 10, min = 1))
          ),
          fluidRow(
            column(width = 4,
              sliderInput("violin_title_location",  "Title position",   0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("violin_xtitle_location", "X-title position", 0, 1, 0.5, 0.1)
            ),
            column(width = 4,
              sliderInput("violin_ytitle_location", "Y-title position", 0, 1, 0.5, 0.1)
            )
          )
        )
      )
    )
  ),

  # ── Panel: Style ─────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "vp_panel_style", class = "dp-panel",
      div(class = "dp-panel-title", "Style"),
      fluidRow(
        column(width = 4,
          pickerInput(
            inputId  = "violin_pub_style",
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
          sliderInput("violin_width", "Violin width", min = 0, max = 1, step = 0.1, value = 0.5)
        ),
        column(width = 2,
          sliderInput("violin_strata_alpha", "Transparency", min = 0, max = 1, step = 0.1, value = 1)
        )
      ),
      fluidRow(
        column(width = 4,
          conditionalPanel(
            condition = "input.violinplot_single_or_group == 'single'",
            fluidRow(
              column(6, colourInput("violin_single_color_fill",    "Fill color",    value = "white")),
              column(6, colourInput("violin_single_color_outline", "Outline color", value = "black"))
            )
          ),
          conditionalPanel(
            condition = "input.violinplot_single_or_group == 'group'",
            div(class = "gp-strata-scroll",
              fluidRow(
                column(6, uiOutput("violin_strata_color_options_popdown")),
                column(6, uiOutput("violin_strata_fill_options_popdown"))
              )
            )
          )
        ),
        column(width = 4,
          div(
            div(style = "display:inline-block;",
              prettyCheckbox("violin_panel_colorPicker_checkbox", "Custom background", value = FALSE)
            ),
            div(style = "display:inline-block; margin-left:8px;",
              colourInput("violin_panel_colorPicker", NULL, value = "white")
            )
          )
        ),
        column(width = 2,
          selectInput(
            inputId  = "violin_legend_position",
            label    = "Legend position",
            choices  = c("Right"="right","Left"="left","Top"="top","Bottom"="bottom","None"="none"),
            selected = "right"
          )
        ),
        column(width = 2,
          textInput("violinplot_legend_title", "Legend title", value = "")
        )
      )
    )
  ),

  # ── Panel: Addons ────────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "vp_panel_addons", class = "dp-panel",
      div(class = "dp-panel-title", "Addons"),
      fluidRow(
        column(width = 3,
          prettyCheckbox("violin_plot_flip",           "Flip axis",           value = FALSE),
          prettyCheckbox("violin_plot_trim",           "Trim violins",        value = FALSE),
          prettyCheckbox("violin_plot_mean_points",    "Mean points",         value = FALSE),
          prettyCheckbox("violin_plot_median_points",  "Median points",       value = FALSE),
          prettyCheckbox("violin_plot_boxplot",        "Boxplot inside",      value = FALSE),
          prettyCheckbox("violin_plot_mean_bar",       "Mean ± SD bar",       value = FALSE),
          prettyCheckbox("violin_plot_dotplot",        "Dot plot inside",     value = FALSE),
          conditionalPanel(
            condition = "input.violin_plot_dotplot",
            sliderInput("violin_plot_dotplot_size", "Dot size",
                        min = 0.1, max = 2, value = 1, step = 0.1)
          ),
          prettyCheckbox("violin_plot_jitterplot",     "Jitter plot inside",  value = FALSE)
        ),
        column(width = 4,
          hr(),
          prettyCheckbox("violin_show_significance", "Show significance", value = FALSE),
          conditionalPanel(
            condition = "input.violin_show_significance",
            selectInput("violin_sig_test", "Comparison test",
                        choices = c("Wilcoxon"="wilcox.test","t-test"="t.test",
                                    "ANOVA"="anova","Kruskal-Wallis"="kruskal.test")),
            radioGroupButtons("violin_sig_label", "Label style",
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
    jqui_resizable(plotOutput(outputId = "ViolinPlot"))
  )

) # end VIOLIN_CONTENT
SUBTAB_VIOLIN <- tabItem(tabName = "TAB_VIOLIN", VIOLIN_CONTENT)
