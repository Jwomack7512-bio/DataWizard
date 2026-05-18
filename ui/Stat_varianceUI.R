#This tab corresponds to the "Variance" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

VARIANCE_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("scale-balanced"), " Variance Tests"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "F-test · Levene · Bartlett")
    ),
    div(class = "dp-toolbar-right",
      actionButton("variance_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Variance Equality Tests"),
        p(tags$b("F-test:"), " parametric test for equal variances between exactly 2 groups (assumes normality)."),
        p(tags$b("Levene's:"), " robust test for ≥2 groups; centre on the mean or median."),
        p(tags$b("Bartlett's:"), " classical test for ≥2 groups; sensitive to non-normality.")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        selectInput("variance_outcome", "Outcome (numeric)", choices = ""),
        selectInput("variance_group",   "Group (categorical)", choices = ""),
        hr(),
        radioGroupButtons("variance_test", "Test",
                          choices = c("F-test"    = "ftest",
                                      "Levene's"  = "levene",
                                      "Bartlett's" = "bartlett"),
                          status = "primary"),
        conditionalPanel(condition = "input.variance_test == 'levene'",
          radioGroupButtons("variance_center", "Levene center",
                            choices = c("Median" = "median",
                                        "Mean"   = "mean"),
                            status = "primary"))
      )
    ),
    column(width = 8,
      box(
        title = "Results", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("variance_results")
      ),
      box(
        title = "Group Variances", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("variance_summary")
      ),
      box(
        title = "Box Plot", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        plotOutput("variance_boxplot")
      )
    )
  )
)

SUBTAB_VARIANCE <- tabItem(tabName = "TAB_VARIANCE", VARIANCE_CONTENT)
