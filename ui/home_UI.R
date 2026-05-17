#This tab corresponds to the "Home" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  May 23, 2020
#  Last Update: May 16, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_Home <- tabItem(tabName = "TAB_Home",

  # Section 1: Welcome Header
  div(class = "dw-welcome-header",
    h1("DataWizard", class = "dw-app-title"),
    p("Your all-in-one platform for data analysis — no coding required.",
      class = "dw-tagline"),
    p(paste0(
      "Import a spreadsheet, build a multi-table SQLite database, or load an ",
      "existing database to explore, clean, visualize, and model your data ",
      "through a guided point-and-click interface."
    ), class = "dw-description")
  ),

  # Section 2: Getting Started heading
  div(class = "dw-section-heading",
    icon("rocket"), tags$strong(" Getting Started")
  ),

  fluidRow(

    # Card 1 — Create Database (blue)
    column(width = 4,
      div(class = "panel panel-default dw-card dw-card-blue",
        div(class = "panel-body dw-card-body",
          div(class = "dw-card-icon-wrap",
            img(src = "CreateDatabase.png", height = "80px", width = "80px",
                alt = "Create Database icon", class = "dw-card-img")
          ),
          h4("Create Database", class = "dw-card-title"),
          p("Combine multiple CSV files into a single SQLite database for ",
            "organized, multi-table analysis.",
            class = "dw-card-desc"),
          div(class = "dw-card-btn-wrap",
            actionButton("HOME_to_create_database", "Get Started",
                         class = "btn btn-primary dw-card-btn")
          )
        )
      )
    ),

    # Card 2 — Load Database (green)
    column(width = 4,
      div(class = "panel panel-default dw-card dw-card-green",
        div(class = "panel-body dw-card-body",
          div(class = "dw-card-icon-wrap",
            img(src = "UploadDatabase.png", height = "80px", width = "80px",
                alt = "Load Database icon", class = "dw-card-img")
          ),
          h4("Load Database", class = "dw-card-title"),
          p("Connect to an existing SQLite database file from your computer ",
            "or a shared server.",
            class = "dw-card-desc"),
          div(class = "dw-card-btn-wrap",
            actionButton("HOME_to_load_database", "Get Started",
                         class = "btn btn-success dw-card-btn")
          )
        )
      )
    ),

    # Card 3 — Import Data File (orange)
    column(width = 4,
      div(class = "panel panel-default dw-card dw-card-orange",
        div(class = "panel-body dw-card-body",
          div(class = "dw-card-icon-wrap",
            img(src = "ImportDatafile.png", height = "80px", width = "80px",
                alt = "Import Data File icon", class = "dw-card-img")
          ),
          h4("Import Data File", class = "dw-card-title"),
          p("Upload a single spreadsheet or CSV file to start exploring, ",
            "cleaning, and analyzing your data.",
            class = "dw-card-desc"),
          div(class = "dw-card-btn-wrap",
            actionButton("Home_to_load_datatable", "Get Started",
                         class = "btn btn-warning dw-card-btn",
                         style = "color: #fff;")
          )
        )
      )
    )

  ),

  # Section 3: Sample Data
  fluidRow(
    column(width = 12,
      box(
        title = "Try with Sample Data", status = "info",
        solidHeader = TRUE, collapsible = TRUE, width = NULL,
        p(paste0(
          "New to DataWizard? Load one of the built-in R datasets below to ",
          "explore the app's features without uploading your own file."
        )),
        fluidRow(
          column(width = 5,
            selectInput(
              inputId  = "home_sample_dataset",
              label    = "Select Dataset",
              choices  = c(
                "iris — 150 rows, 5 cols, classic classification"      = "iris",
                "mtcars — 32 rows, 11 cols, all numeric"               = "mtcars",
                "diamonds — 53K rows, 10 cols, large mixed dataset"    = "diamonds",
                "airquality — 153 rows, 6 cols, contains missing data" = "airquality",
                "ChickWeight — 578 rows, 4 cols, repeated measures"    = "ChickWeight"
              ),
              selected = "iris"
            )
          ),
          column(width = 3,
            div(style = "padding-top: 25px;",
              actionButton(
                inputId = "home_load_sample",
                label   = "Load Dataset",
                class   = "btn-info",
                style   = "color: #fff;"
              )
            )
          )
        )
      )
    )
  )

)
