#This tab corresponds to the "Kruskal-Wallis" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

KRUSKAL_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("layer-group"), " Kruskal-Wallis"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Non-parametric one-way ANOVA (≥3 groups)")
    ),
    div(class = "dp-toolbar-right",
      actionButton("kruskal_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Kruskal-Wallis H Test"),
        p("Non-parametric alternative to one-way ANOVA. Tests whether the distributions of three or more independent groups differ. Optional post-hoc Dunn's test with multiple-comparison adjustment.")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        selectInput("kruskal_outcome", "Outcome (numeric)",  choices = ""),
        selectInput("kruskal_group",   "Group (categorical)", choices = ""),
        hr(),
        radioGroupButtons("kruskal_posthoc", "Post-hoc test",
                          choices = c("None"   = "none",
                                      "Dunn"   = "dunn"),
                          status = "primary"),
        conditionalPanel(condition = "input.kruskal_posthoc == 'dunn'",
          radioGroupButtons("kruskal_adjust", "p-value adjustment",
                            choices = c("Bonferroni" = "bonferroni",
                                        "Holm"       = "holm",
                                        "BH"         = "BH"),
                            status = "primary"))
      )
    ),
    column(width = 8,
      box(
        title = "Results", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("kruskal_results")
      ),
      box(
        title = "Effect Size (ε²)", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("kruskal_effect_size")
      ),
      box(
        title = "Pairwise Comparisons", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("kruskal_posthoc_out")
      ),
      box(
        title = "Box Plot", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        plotOutput("kruskal_boxplot")
      )
    )
  )
)

SUBTAB_KRUSKAL <- tabItem(tabName = "TAB_KRUSKAL", KRUSKAL_CONTENT)
