#This tab corresponds to the "Create Database" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------


TAB_CreateDatabase <- tabItem(tabName = "TAB_CreateDatabase", 
#____________________________________
#ToolTip Help
#____________________________________
                              fluidRow(
                                column(width = 2,
                                       offset = 10,
                                       dropdownButton(
                                         status = "info",
                                         icon = icon("info"),
                                         width = "1000px",
                                         size = "xs",
                                         right = TRUE,
                                         tooltip = tooltipOptions(title = "Click for help",
                                                                placement = "left"),
                                         tags$iframe(style = "height:700px; width:100%; scrolling=yes", 
                                                     src = "./documentation/create_database.pdf")
                                         
                                       ), #end dropdownButton
                                       align = "right")
                              ), #end fluidRow
                              br(),
                              #shinyDirButton(id = "indir", label = "Choose directory", title = "Choose a directory")
                              box(
                                #this is a box that holds the import data options.
                                title = "Create Database", 
                                status = "primary", 
                                solidHeader = TRUE, 
                                collapsible = TRUE, 
                                width = 12
                                ,h4("This tab is used to create a database (sqlite) by binding multiple .csv files together")
                                ,h5("Step 1: Choose the folder on your device that contains your csv files (make sure to put them in the same folder.")
                                ,h5("Step 2: On the left side panel all .csv files in selected folder will appear.  Click the names of the ones you wish to be added to database")
                                ,h5("Step 3: Give your database and name and press the \"Create Database\" button")
                                ,h5("Optional Step: Download your database for future uses.")
                                ,hr()
                                ,div(style = "display: inline-block;vertical-align:top;",
                                    h4("Step 1:")),
                                #add space between step 1: and button
                                div(style = "display: inline-block;vertical-align:top; width: 35px;",HTML("<br>")), 
                                div(style = "display: inline-block;vertical-align:top;",
                                  tags$div(class = "form-group shiny-input-container", 
                                           tags$div(tags$label("Choose folder", class = "btn btn-primary",
                                                               tags$input(id = "fileIn", 
                                                                          webkitdirectory = TRUE, 
                                                                          type = "file", 
                                                                          style = "display: none;", 
                                                                          nchange = "pressed()"))),
                                           tags$div(id = "fileIn_progress", class = "progress progress-striped active shiny-file-input-progress",
                                                    tags$div(class = "progress-bar")
                                           )     
                                  )
                                ),
                                #horizontal line to create a separated view
                                hr(),
                                div(style = "display: inline-block;vertical-align:top;",
                                    h4("Step 2:")),
                                #add space between step 2 and multi.js
                                div(style = "display: inline-block;vertical-align:top; width: 35px;",HTML("<br>")),
                                #uiOutput for multi.js that allows user to select csv files for input
                                div(style = "display: inline-block;vertical-align:top;"
                                    #,uiOutput("csv_files_out")),
                                    #uiOutput("MLR_multiInput_finalVars"),
                                    ,multiInput(inputId = "database_tables",
                                               label = "Select .csv files to add to sql database",
                                               selected = "",
                                               choices = character(0),
                                               width = "475px",
                                               options = list(
                                                 enable_search = FALSE,
                                                 non_selected_header = "Select To Add To Database:",
                                                 selected_header = "In Database:"))),

                                #horizontal line to create a separated view
                                hr(),
                                div(style = "display: inline-block;vertical-align:top;",
                                    h4("Step 3:")),
                                #add space between step 1: and button
                                div(style = "display: inline-block;vertical-align:top; width: 35px;",HTML("<br>")),
                                div(style = "display: inline-block;vertical-align:top;",
                                    fluidRow(
                                        column(width = 6,
                                               textInput(inputId = "create_database_name",
                                                         label = "Type database name",
                                                         value = "",
                                                         placeholder = "Do not include extentsion")),
                                        column(width = 6,
                                               div(style = "display: inline-block;vertical-align:top; padding-top:20px;",
                                                   actionBttn(
                                                       inputId = "create_database_button",
                                                       label = "Create Database",
                                                       style = "fill",
                                                       color = "primary")
                                                   )
                                               
                                        ) #end Column
                                      ) #end fluidRow
                                 )#end div
                                ,hr()
                                ,div(style = "display: inline-block;vertical-align:top;",
                                    h4("Optional:")),
                                div(style = "display: inline-block;vertical-align:top; width: 35px;",HTML("<br>")),
                                div(style = "display: inline-block;vertical-align:top;",
                                  downloadButton("download_database", "Download")
                                )
                              ), #end box
HTML("<script type='text/javascript' src='getFolders.js'></script>")   
                          ) # end tabItem
