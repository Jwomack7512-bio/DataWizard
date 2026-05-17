#This tab corresponds to the "Load Database" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------


TAB_LoadDatabase <- tabItem(tabName = "TAB_LoadDatabase", 
                            p("Below, you have the option to load data from either your local computer or the server. Please choose appropriately.")
                            ,p("For both options, you first select the database, then press the bottom to connect to the database")
                            ,p("Lastly, below the load options is the option to view the first ten rows of selected tables from your database")
                            ,hr(style="border-color: black")
                            ,fluidRow(
                              div(style="padding-left: 20px;",
                              awesomeRadio(inputId="from_server_or_not"
                                                   ,label="Where to load data from"
                                                   ,choices = c("Local", "Server")
                                                   ,inline = TRUE
                                                   ,status="danger"))
                              ,column(width=12
                                     ,box(
                                       title = "Connect to Database"
                                       ,closable = FALSE
                                       ,status = "warning"
                                       ,solidHeader = FALSE
                                       ,collapsible = TRUE
                                       ,width = NULL
                                       ,conditionalPanel(condition = "input.from_server_or_not == 'Local'"
                                                         ,p("Link database from local computer")
                                                         ,fileInput(inputId="find_database_location", 
                                                                    label=NULL))

                                                        
                                       ,conditionalPanel(condition = "input.from_server_or_not == 'Server'"
                                                         ,p("Link database from server")
                                                         ,fluidRow(
                                                           div(style="display: inline-block;vertical-align:top;padding-left:10px",
                                                               #shiny import button that allows user to select db to use
                                                               shinyFilesButton("find_database_location_server", 
                                                                                label = "Browse...", 
                                                                                title = 'test', 
                                                                                multiple = FALSE)),
                                                           div(style="display: inline-block;vertical-align:top;",
                                                               #text output that shows the user with db they have selected
                                                               verbatimTextOutput(outputId="database_name_location_output"
                                                                                  ,placeholder = TRUE)))
                                                         # ,div(style="display: inline-block;vertical-align:top; padding-top:-20px;",
                                                         #     h5("Connect to Database:")),
                                                         # div(style="display: inline-block;vertical-align:top;",
                                                         #     actionButton(inputId = "Button_load_database_server",
                                                         #                  label = "Load Database"))
                                                         )
                                       
                                       ,div(style="display: inline-block;vertical-align:top; padding-top:-20px;",
                                           h5("Connect to Database:")),
                                       div(style="display: inline-block;vertical-align:top;",
                                           actionButton(inputId = "Button_load_database",
                                                        label = "Load Database"))
                                       
                                       )#end box
                                      ) #end column
                                    ), #end fluidRow
                            hr(style="border-color: black")
                            #input dropdown that allows user to select which table to view in the database
                            ,selectInput(inputId="database_select_tables",
                                         label="Select Database Table to View",
                                         choices=character()),
                            fluidRow(
                              column(width=12,
                                     shinycssloaders::withSpinner( rHandsontableOutput("load_db_rhandsometable"))
                                ) #end column
                            ), # end fluidRow

                            hr(style="border-color: black"),
                            fluidRow(
                              column(width = 12,
                                div(class = "db-send-bar",
                                  div(class = "db-send-info",
                                    icon("info-circle"),
                                    " Select a table above, then send it to the Data Processing tab to filter, transform, and analyze it."
                                  ),
                                  div(class = "db-send-btn-wrap",
                                    actionButton(
                                      inputId = "load_db_send_to_processing",
                                      label   = tagList(icon("arrow-right"), " Send to Data Processing"),
                                      class   = "btn btn-success",
                                      style   = "color: #fff;"
                                    )
                                  )
                                )
                              )
                            ) # end send bar row

) # end tabItem
