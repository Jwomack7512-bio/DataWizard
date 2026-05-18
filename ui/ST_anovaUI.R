#This tab corresponds to the "ANOVA" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  November 13, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

ANOVA_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("layer-group"), " One-Way ANOVA"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Multi-factor analysis of variance with Tukey HSD")
    ),
    div(class = "dp-toolbar-right",
      actionButton("anova_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "700px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("One-Way ANOVA"),
        p("Use this tab to perform a one-way or multi-factor ANOVA. Select your outcome variable and one or more grouping factors. Outputs include the ANOVA table, Tukey HSD post-hoc comparisons, residual diagnostics, and effect sizes (eta-squared).")
      )
    )
  ),

  fluidRow(
    column(width = 6,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = 12,
        tabBox(title = NULL, id = "anova_inputs", width = 12,
          tabPanel("Variables",
            pickerInput(inputId = "anova_Select_D",
                        label   = "Select Dependent Variable",
                        choices = character()),
            pickerInput(inputId = "anova_Select_multVars",
                        label   = "Select Independent Variables",
                        choices = character(),
                        multiple = TRUE)
          ),
          tabPanel("Categorical Variables",
            pickerInput(inputId = "anova_Select_CategoricalVar",
                        label   = "Select Categorical Variables",
                        choices = character(),
                        multiple = TRUE)
          ),
          tabPanel("Interaction",
            pickerInput(inputId = "anova_joinVar1",
                        label   = "Var 1",
                        choices = character()),
            pickerInput(inputId = "anova_joinVar2",
                        label   = "Var 2",
                        choices = character()),
            actionBttn(inputId = "anova_join_together_button",
                       label   = "Multiply Values",
                       style   = "pill",
                       color   = "primary"),
            hr(),
            tags$b("Current interaction terms:"),
            uiOutput("anova_interaction_terms_display")
          )
        )
      )
    ),
    column(width = 6,
      box(
        title = "Model Selection", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        multiInput(inputId = "anova_multiInput_finalVars",
                   label   = "Select Final Variables for Model",
                   selected = "",
                   choices  = character(0),
                   options  = list(
                     enable_search = FALSE,
                     non_selected_header = "Select To Add To Model:",
                     selected_header     = "In Model:")),
        actionBttn(inputId = "anova_run_button",
                   label   = "Perform ANOVA",
                   style   = "pill",
                   color   = "primary")
      )
    )
  ),
  box(
    title = "Outputs", status = "primary",
    solidHeader = FALSE, collapsible = TRUE, width = NULL,
    tabBox(
      title = NULL, width = 12, id = "anova_tabbox",
      tabPanel("Show Data",          verbatimTextOutput("anova_dataview")),
      tabPanel("ANOVA Table",        verbatimTextOutput("anova_table")),
      tabPanel("Box Plot",           plotOutput("anova_boxPlot")),
      tabPanel("Tukey Comparisons",
        plotOutput("anova_TurkeyPlot"),
        verbatimTextOutput("anova_turkey")),
      tabPanel("Residual",           plotOutput("anova_residualPlot")),
      tabPanel("Effect Size",        verbatimTextOutput("anova_effect_size")),
      tabPanel("Assumption Tests",
        tags$b("Shapiro-Wilk Normality (Residuals)"),
        verbatimTextOutput("anova_shapiro"),
        hr(),
        tags$b("Levene's Test for Equal Variances"),
        verbatimTextOutput("anova_levene"))
    )
  )
)

SUBTAB_ANOVA <- tabItem(tabName = "TAB_ANOVA", ANOVA_CONTENT)
