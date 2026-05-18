#This tab corresponds to the "t-test" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  September 10, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TTEST_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("calculator"), " t-test"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "One-sample, two-sample, paired — with hypothesis testing")
    ),
    div(class = "dp-toolbar-right",
      actionButton("ttest_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "700px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("t-test"),
        p("Perform a one-sample, two-sample, or paired t-test with hypothesis testing. Data for one-sample is a single numeric column. Two-sample and paired support both two numeric columns or a numeric column + grouping column."),
        p("Set the null hypothesis, alternative hypothesis, and significance level. Results include test statistic, p-value, confidence interval, decision; outputs include t-distribution plot, walkthrough, boxplot, Cohen's d effect size, and assumption checks (Shapiro-Wilk, Levene's).")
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
            radioButtons("sample", "Choose type of t-test:",
                         choices = c("One sample" = "oneSamp",
                                     "Two sample" = "twoSamp",
                                     "Paired"     = "pairedSamp"))),
          column(width = 6,
            conditionalPanel(condition = "input.sample == 'twoSamp' || input.sample == 'pairedSamp'",
              radioButtons("ttest_data_input_options",
                           label = "Select Input Data Type",
                           choices = c("Numerical" = "num_col",
                                       "Grouped"   = "group_col"))))
        ),
        hr(style = "border-color: black"),

        # One-Sample
        conditionalPanel(condition = "input.sample == 'oneSamp'",
          h4("Variable Selection", align = "center"),
          hr(style = "border-color: black"),
          selectInput("var1", "Select Sample Variable", choices = ""),
          hr(style = "border-color: black"),
          h4("Hypothesis Testing", align = "center"),
          hr(style = "border-color: black"),
          numericInput("ttest_one_nullHypothesis",
                       label = sprintf("\\( H_0 : \\mu = \\)"), value = 0),
          radioGroupButtons("ttest_alternative_hypothesis", "Alternative",
            choices = c("\\( \\neq \\)" = "two.sided",
                        "\\( > \\)"    = "greater",
                        "\\( < \\)"    = "less"),
            individual = TRUE,
            checkIcon = list(
              yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
              no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue"))),
          sliderInput("ttest_alpha_value",
                      label = "Significance level \\(\\alpha = \\)",
                      min = 0.01, max = 0.20, value = 0.05)
        ),

        # Two-Sample
        conditionalPanel(condition = "input.sample == 'twoSamp'",
          h4("Variable Selection", align = "center"),
          hr(style = "border-color: black"),
          conditionalPanel(condition = "input.ttest_data_input_options == 'num_col'",
            selectInput("two_samp_ttest_var1", "Select First Sample",  choices = ""),
            selectInput("two_samp_ttest_var2", "Select Second Sample", choices = "")),
          conditionalPanel(condition = "input.ttest_data_input_options == 'group_col'",
            selectInput("two_samp_ttest_numerical_group",   "Select Outcome Variable", choices = ""),
            selectInput("two_samp_ttest_categorical_group", "Select Group Variable",   choices = "")),
          prettyRadioButtons("two_samp_ttest_varequal",
            label  = "Do the Two Samples have Equal Variances?",
            choices = c("Yes" = "y", "No" = "n"),
            inline = TRUE, fill = TRUE, status = "primary"),
          hr(style = "border-color: black"),
          h4("Hypothesis Testing", align = "center"),
          hr(style = "border-color: black"),
          numericInput("two_samp_ttest_nullHypothesis",
                       label = sprintf("\\( H_0 : \\mu_1 - \\mu_2 = \\)"), value = 0),
          radioGroupButtons("two_samp_ttest_alternative_hypothesis", "Alternative",
            choices = c("\\( \\neq \\)" = "two.sided",
                        "\\( > \\)"    = "greater",
                        "\\( < \\)"    = "less"),
            individual = TRUE,
            checkIcon = list(
              yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
              no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue"))),
          sliderInput("two_samp_ttest_alpha_value",
                      label = "Significance level \\(\\alpha = \\)",
                      min = 0.01, max = 0.20, value = 0.05)
        ),

        # Paired
        conditionalPanel(condition = "input.sample == 'pairedSamp'",
          h4("Variable Selection", align = "center"),
          hr(style = "border-color: black"),
          conditionalPanel(condition = "input.ttest_data_input_options == 'num_col'",
            selectInput("paired_ttest_var2", "Select First Measurement",  choices = ""),
            selectInput("paired_ttest_var1", "Select Second Measurement", choices = "")),
          conditionalPanel(condition = "input.ttest_data_input_options == 'group_col'",
            selectInput("paired_ttest_group_numerical",   "Select Measurement Column", choices = ""),
            selectInput("paired_ttest_group_categorical", "Select Grouping Column",    choices = "")),
          hr(style = "border-color: black"),
          h4("Hypothesis Testing", align = "center"),
          hr(style = "border-color: black"),
          numericInput("paired_ttest_nullHypothesis",
                       label = sprintf("\\( H_0 : \\mu_D\\)"), value = 0),
          radioGroupButtons("paired_ttest_alternative_hypothesis", "Alternative",
            choices = c("\\( \\neq \\)" = "two.sided",
                        "\\( > \\)"    = "greater",
                        "\\( < \\)"    = "less"),
            individual = TRUE,
            checkIcon = list(
              yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
              no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue"))),
          sliderInput("paired_ttest_alpha_value",
                      label = "Significance level \\(\\alpha = \\)",
                      min = 0.01, max = 0.20, value = 0.05)
        )
      )
    ),
    column(width = 8,
      box(title = "Results", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          conditionalPanel(condition = "input.sample == 'oneSamp'",
                           tableOutput("ttest_table_out")),
          conditionalPanel(condition = "input.sample == 'twoSamp'",
                           tableOutput("twoSamp_ttest_table_out")),
          conditionalPanel(condition = "input.sample == 'pairedSamp'",
                           tableOutput("paired_ttest_table_out"))
      ),
      box(title = NULL, status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          conditionalPanel(condition = "input.ttest_graph_or_work == 'Graph'",
            conditionalPanel(condition = "input.sample == 'oneSamp'",
                             plotOutput("ttestSinglePlot")),
            conditionalPanel(condition = "input.sample == 'twoSamp'",
                             plotOutput("twoSamp_ttest_plot")),
            conditionalPanel(condition = "input.sample == 'pairedSamp'",
                             plotOutput("paired_ttest_plot"))
          ),
          conditionalPanel(condition = "input.ttest_graph_or_work == 'Statistical Walkthrough'",
            conditionalPanel(condition = "input.sample == 'oneSamp'",
                             uiOutput("t_test_results")),
            conditionalPanel(condition = "input.sample == 'twoSamp'",
                             uiOutput("two_samp_ttest_results")),
            conditionalPanel(condition = "input.sample == 'pairedSamp'",
                             uiOutput("paired_samp_test_results"))
          ),
          conditionalPanel(condition = "input.ttest_graph_or_work == 'Data Visualization'",
                           plotOutput("ttest_boxpolot")),
          conditionalPanel(condition = "input.ttest_graph_or_work == 'Statistical Walkthrough'",
            hr(),
            tags$b("Effect Size (Cohen's d)"),
            verbatimTextOutput("ttest_effect_size"),
            hr(),
            tags$b("Assumption Tests"),
            tags$i("Shapiro-Wilk Normality Test"),
            verbatimTextOutput("ttest_shapiro"),
            conditionalPanel(condition = "input.sample != 'oneSamp'",
              tags$i("Levene's Test for Equal Variances"),
              verbatimTextOutput("ttest_levene"))
          ),
          hr(style = "border-color: black"),
          radioGroupButtons("ttest_graph_or_work", "View",
                            choices = c("Graph", "Statistical Walkthrough", "Data Visualization"),
                            checkIcon = list(
                              yes = tags$i(class = "fa fa-check-square", style = "color: steelblue"),
                              no  = tags$i(class = "fa fa-square-o",     style = "color: steelblue")))
      )
    )
  )
)

SUBTAB_TTEST <- tabItem(tabName = "TAB_TTEST", TTEST_CONTENT)
