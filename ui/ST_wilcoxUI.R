#This tab corresponds to the "Wilcoxon" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  September 13, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

WILCOX_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("music"), " Wilcoxon / Mann-Whitney"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Non-parametric two-sample test")
    ),
    div(class = "dp-toolbar-right",
      actionButton("wilcox_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Wilcoxon / Mann-Whitney"),
        p("Use this tab to perform a Wilcoxon rank-sum test (independent samples) or Wilcoxon signed-rank test (paired samples). Data can be entered as two numeric columns or as a numeric column grouped by a categorical column.")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        fluidRow(
          column(width = 6,
            radioGroupButtons(inputId = "wilcox_test_options",
                              label   = "Type of Test",
                              choices = c("Independent" = "independent",
                                          "Paired"      = "paired"))),
          column(width = 6,
            radioGroupButtons(inputId = "wilcox_data_import_options",
                              label   = "Type of Data Import",
                              choices = c("Numerical" = "num_col",
                                          "Grouped"   = "group_col")))
        ),
        conditionalPanel(condition = "input.wilcox_data_import_options == 'num_col'",
          selectInput(inputId = "wilcox_input1",
                      label   = "Select 1st Column Input",
                      choices = ""),
          selectInput(inputId = "wilcox_input2",
                      label   = "Select 2nd Column Input",
                      choices = "")),
        conditionalPanel(condition = "input.wilcox_data_import_options == 'group_col'",
          selectInput(inputId = "wilcox_group_numerical",
                      label   = "Select Column of Numerical Data",
                      choices = ""),
          selectInput(inputId = "wilcox_group_categorical",
                      label   = "Select Column Containing Groups",
                      choices = "")),
        hr(),
        radioGroupButtons(inputId = "wilcox_alternative",
                          label   = "Alternative Hypothesis",
                          choices = c("\\( \\neq \\)" = "two.sided",
                                      "\\( > \\)"    = "greater",
                                      "\\( < \\)"    = "less"),
                          individual = TRUE,
                          checkIcon = list(
                            yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
                            no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue"))),
        sliderInput(inputId = "wilcox_alpha",
                    label   = "Significance level \\(\\alpha = \\)",
                    min = 0.001, max = 0.20, value = 0.05, step = 0.005)
      )
    ),
    column(width = 8,
      box(
        title = "Results", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        verbatimTextOutput("wilcox_results")
      ),
      box(
        title = "Effect Size (Rank-Biserial r)", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("wilcox_effect_size")
      ),
      box(
        title = "Plots & Walkthrough", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        tabBox(
          title = NULL, width = 12,
          tabPanel("Box Plot",
            plotOutput("wilcox_boxplot")),
          tabPanel("Null Distribution",
            plotOutput("wilcox_distribution_plot")),
          tabPanel("Walkthrough",
            uiOutput("wilcox_walkthrough"))
        )
      )
    )
  )
)

SUBTAB_WILCOX <- tabItem(tabName = "TAB_WILCOX", WILCOX_CONTENT)
