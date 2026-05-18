#This tab corresponds to the "χ²" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  September 12, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

CHISQ_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("table-cells"), " Chi-Squared"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Test of independence between two categorical variables")
    ),
    div(class = "dp-toolbar-right",
      actionButton("chisq_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Chi-Squared Test of Independence"),
        p("Select two categorical variables. Outputs include contingency and proportion tables, χ² statistic, p-value, Cramér's V effect size, the χ² distribution with the test statistic marked, expected cell frequencies for the assumption check, mosaic plot, and a stacked bar plot."),
        p("If expected cell frequencies are less than 5, enable Fisher's Exact Test for a more accurate result.")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        selectInput(inputId = "chisquared_input1",
                    label   = "Select 1st Variable",
                    choices = ""),
        selectInput(inputId = "chisquared_input2",
                    label   = "Select 2nd Variable",
                    choices = ""),
        hr(),
        prettyCheckbox(inputId = "cs_yates_correction_box",
                       label   = "Apply Yates Correction",
                       value   = FALSE),
        prettyCheckbox(inputId = "cs_use_fisher",
                       label   = "Use Fisher's Exact Test (small n)",
                       value   = FALSE)
      )
    ),
    column(width = 8,
      fluidRow(
        column(width = 6,
          box(title = "Contingency Table", status = "primary",
              solidHeader = FALSE, collapsible = TRUE, width = NULL,
              verbatimTextOutput("cs_contingency_table"))),
        column(width = 6,
          box(title = "Proportion Table", status = "primary",
              solidHeader = FALSE, collapsible = TRUE, width = NULL,
              br(),
              verbatimTextOutput("cs_prop_table")))
      ),
      box(title = "Results", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("cs_results")),
      box(title = "Effect Size (Cramér's V)", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("cs_effect_size")),
      box(title = "Assumption Check — Expected Cell Frequencies", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("cs_expected_cells")),
      box(title = "Plots", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          tabBox(
            title = NULL, width = 12,
            tabPanel("χ² Distribution",
                     plotOutput("cs_chi_stat")),
            tabPanel("Mosaic Plot",
                     plotOutput("cs_mosiac_plot")),
            tabPanel("Bar Plot",
                     plotOutput("cs_barplot"))
          ))
    )
  )
)

SUBTAB_CHISQUARED <- tabItem(tabName = "TAB_CHISQUARED", CHISQ_CONTENT)
