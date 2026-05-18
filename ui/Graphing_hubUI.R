#This file defines the unified Graphing hub tab that houses all 6 plot types
#plus the Plot Gallery as internal pill tabs.
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_GRAPHING_HUB <- tabItem(tabName = "TAB_GRAPHING",

  # ── Session Save/Load toolbar ─────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$span(style = "color:rgba(255,255,255,0.65); font-size:12px; margin-right:6px; line-height:28px;",
                icon("floppy-disk"), " Session"),
      downloadButton("session_download", "Save Session", class = "dp-tb-btn session-btn"),
      div(style = "display:inline-block; vertical-align:middle;",
        fileInput("session_load_file", NULL,
                  accept      = ".rds",
                  buttonLabel = tagList(icon("upload"), " Load Session"),
                  placeholder = "No file selected",
                  width       = "240px")
      )
    )
  ),

  # ── Inner pill tab navigation ─────────────────────────────────────────────
  tabsetPanel(
    id   = "graphing_inner_tabs",
    type = "pills",

    tabPanel("Scatter",   value = "inner_scatter",   SCATTER_CONTENT),
    tabPanel("Histogram", value = "inner_histogram", HISTOGRAM_CONTENT),
    tabPanel("BoxPlot",   value = "inner_boxplot",   BOXPLOT_CONTENT),
    tabPanel("Violin",    value = "inner_violin",    VIOLIN_CONTENT),
    tabPanel("Line Plot", value = "inner_lineplot",  LINEPLOT_CONTENT),
    tabPanel("Bar Chart", value = "inner_barplot",   BARPLOT_CONTENT),
    tabPanel(tagList(icon("images"), " Gallery"), value = "inner_gallery",
      br(),
      uiOutput("gallery_tab_ui")
    )
  )

) # end TAB_GRAPHING_HUB
