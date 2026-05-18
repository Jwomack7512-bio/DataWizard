#This tab corresponds to the "Two-way ANOVA" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

ANOVA2_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("th"), " Two-way ANOVA"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Two factors plus optional interaction")
    ),
    div(class = "dp-toolbar-right",
      actionButton("anova2_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Two-way ANOVA"),
        p("Test the effect of two categorical factors (and optionally their interaction) on a continuous outcome."),
        p(tags$b("Type I:"), " sequential — factor order matters."),
        p(tags$b("Type II:"), " balanced — recommended for no/weak interaction."),
        p(tags$b("Type III:"), " marginal — when interaction is present.")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        selectInput("anova2_outcome",  "Outcome (numeric)",  choices = ""),
        selectInput("anova2_factor_a", "Factor A",           choices = ""),
        selectInput("anova2_factor_b", "Factor B",           choices = ""),
        prettyCheckbox("anova2_include_interaction",
                       "Include interaction (A × B)", value = TRUE),
        hr(),
        radioGroupButtons("anova2_ss_type", "Sum of Squares",
                          choices = c("Type I"   = "I",
                                      "Type II"  = "II",
                                      "Type III" = "III"),
                          selected = "II",
                          status = "primary")
      )
    ),
    column(width = 8,
      box(
        title = "ANOVA Table", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("anova2_table")
      ),
      box(
        title = "Effect Sizes", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("anova2_effect_size")
      ),
      box(
        title = "Interaction Plot", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        plotOutput("anova2_interaction_plot")
      ),
      box(
        title = "Tukey HSD (per factor)", status = "primary",
        solidHeader = FALSE, collapsible = TRUE, width = NULL,
        verbatimTextOutput("anova2_tukey")
      )
    )
  )
)

SUBTAB_ANOVA2 <- tabItem(tabName = "TAB_ANOVA2", ANOVA2_CONTENT)
