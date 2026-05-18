#This file defines the unified Statistical Testing tab that houses all univariate
#tests plus Descriptive Statistics and the Analysis Pipeline as internal pill tabs.
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_STATISTICS_HUB <- tabItem(tabName = "TAB_STATISTICS",

  # ── Inner pill tab navigation ─────────────────────────────────────────────
  tabsetPanel(
    id   = "stat_inner_tabs",
    type = "pills",

    tabPanel(tagList(icon("table"), " Descriptive"),
             value = "inner_descriptive", DESCRIPTIVE_CONTENT),
    tabPanel(tagList(icon("calculator"), " t-test"),
             value = "inner_ttest",       TTEST_CONTENT),
    tabPanel(tagList(icon("table-cells"), " χ²"),
             value = "inner_chisq",       CHISQ_CONTENT),
    tabPanel(tagList(icon("music"), " Wilcoxon"),
             value = "inner_wilcox",      WILCOX_CONTENT),
    tabPanel(tagList(icon("layer-group"), " Kruskal–Wallis"),
             value = "inner_kruskal",     KRUSKAL_CONTENT),
    tabPanel(tagList(icon("layer-group"), " ANOVA"),
             value = "inner_anova",       ANOVA_CONTENT),
    tabPanel(tagList(icon("th"), " 2-way ANOVA"),
             value = "inner_anova2",      ANOVA2_CONTENT),
    tabPanel(tagList(icon("chart-line"), " Correlation"),
             value = "inner_corr",        CORR_CONTENT),
    tabPanel(tagList(icon("scale-balanced"), " Variance"),
             value = "inner_variance",    VARIANCE_CONTENT),
    tabPanel(tagList(icon("list-check"), " Pipeline"),
             value = "inner_pipeline",
             br(),
             uiOutput("pipeline_tab_ui"))
  )

) # end TAB_STATISTICS_HUB
