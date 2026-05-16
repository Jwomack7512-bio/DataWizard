TAB_JoinMultiDB <- tabItem(tabName = "TAB_JoinMultiDB", 
                            #shinyDirButton(id = "indir", label = "Choose directory", title = "Choose a directory")
                            fluidRow(
                              box(title="MultiJoin",
                                      status="primary", 
                                      solidHeader=TRUE,
                                      closable = FALSE,
                                      collapsible = TRUE,
                                      width=12,
                                      tabBox(
                                        title = "",
                                        id = "multiJoin_tabbox",
                                        width=12,
                                        tabPanel("Load New Db",
                                                 "Please make sure to load first table from the 'Load Database' Tab before adding the second table here",
                                                 div(style="padding-bottom:10px"),
                                                 fluidRow(
                                                   column(width=6,
                                                          div(style="display: inline-block;vertical-align:top;padding-top:3px",
                                                              #shiny import button that allows user to select db to use
                                                              shinyFilesButton("find_database_location_joinMulti", 
                                                                               label = "Select Database Path", 
                                                                               title = 'test', 
                                                                               multiple = FALSE)),
                                                           div(style="display: inline-block;vertical-align:top; width: 5px;",HTML("<br>")),
                                                           div(style="display: inline-block;vertical-align:top;",
                                                               #text output that shows the user with db they have selected
                                                               verbatimTextOutput(outputId="database_name_location_output_joinMulti")))
                                                  ),#end FluidRow
                                                 fluidRow(column(width=6,
                                                                 actionButton(inputId = "Button_load_database_joinMulti",
                                                                              label = "Load Database"))
                                                  ),#end FluidRow
                                                 fluidRow(column(width=6,
                                                                 div(style="display: inline-block;vertical-align:top;padding-top:15px",
                                                                     prettyCheckbox(inputId="joinMulti_view_tables",
                                                                                    label = "View Tables of New Database",
                                                                                    value = FALSE)))
                                                   
                                                  ),#end FluidRow
                                                 conditionalPanel(condition="input.joinMulti_view_tables",
                                                                  selectInput(inputId = "joinMulti_select_4_table_view",
                                                                              label = "Select Table to View",
                                                                              choices = character()))
                                                 ),#end tabPanel
                                        
                                        tabPanel("Join Tables",
                                                 fluidRow(
                                                   #end Tabbox
                                                   column(width=12,
                                                          "Select first table to join and all tables to join with it.",  
                                                          h5("Currently, join happens with all matching variables. To change this, please visit the join options tab."),
                                                          h5("To see view specific columns, please visit the select values tab"))
                                                 ), #end fluidRow
                                                 hr(),
                                                 fluidRow(
                                                   column(width=9,
                                                          fluidRow(column(width=6,
                                                                          pickerInput(inputId = "joinMulti_select_db",
                                                                                      label = "Select Db for Starting Table",
                                                                                      choices = character())),
                                                                   column(width=6,
                                                                          selectInput(inputId="joinMulti_first_table",
                                                                                      label="Select Starting Table",
                                                                                      choices = character()),
                                                                          pickerInput(inputId="joinMulti_table1_joinChoices",
                                                                                      label="Select Tables from database1 to join:",
                                                                                      choices=character(),
                                                                                      multiple=TRUE),
                                                                          pickerInput(inputId="joinMulti_table2_joinChoices",
                                                                                      label="Select Tables from database2 to join:",
                                                                                      choices=character(),
                                                                                      multiple=TRUE)
                                                                          )
                                                                   ),#end fluidRow
                                                         
                                                   ),#end column width 9
                                                   column(width=3,
                                                          prettyRadioButtons(inputId ="joinMulti_type_of_join",
                                                                             label="Choose Join Type",
                                                                             outline=TRUE,
                                                                             choices=c("Left Join" = "LEFT JOIN",
                                                                                       "Inner Join" = "INNER JOIN",
                                                                                       "Full Join" = "FULL JOIN")))
                                                 ),#end fluidRow
                                                          
                                                 
                                                          # pickerInput(inputId="joinMulti_select_vars_to_join",
                                                          #             label="Select Tables to Join", 
                                                          #             choices=character(), 
                                                          #             multiple=TRUE)),
                                                   
                                        ),#end tabPanel
                                        tabPanel("Select Values",
                                                 fluidRow(
                                                   pickerInput(inputId="joinMulti_select_choices",
                                                               label="Select Columns", 
                                                               choices=character(), 
                                                               options=list('actions-box'=TRUE), 
                                                               multiple=TRUE)
                                                 ),#end FluidRow
                                                 # fluidRow(
                                                 #   uiOutput("join_remaining_tables_ui")
                                                 # )#end fluidRow
                                        ),#end tabPanel
                                        tabPanel("Join Options",
                                                 h4("*Non-Functional*"),
                                                 prettyCheckbox(inputId="joinMulti_custom_joinby",
                                                                label="I am an expert, know what I am doing, and will custom join",
                                                                value=NULL)),
                                        tabPanel("Viewing Options",
                                                 radioGroupButtons(
                                                   inputId = "joinMulti_viewOutput",
                                                   label = "View Query Output In",
                                                   choices = c("Table Form" = "TABLE",
                                                               "Text Form" = "TEXT"),
                                                   status = "primary"),
                                                 prettyCheckbox(inputId="joinMulti_view_sql_query",
                                                                label="View SQL Code",
                                                                value=FALSE),
                                                 div(style="display: inline-block;vertical-align:top;padding-top:30px;padding-left:30px",
                                                     materialSwitch(inputId = "joinMulti_turn_limit_on",
                                                                    label = NULL, 
                                                                    value = TRUE,
                                                                    status = "primary")),
                                                 div(style="display: inline-block;vertical-align:top; width: 10px;",HTML("<br>")),
                                                 div(style="display: inline-block;vertical-align:top;",
                                                     textInput(inputId = "joinMulti_limit_amount",
                                                               label = "Limit Viewing Results To:",
                                                               value = "10")),
                                                 
                                        ),#end tabPanel
                                        tabPanel("Save Data",
                                                 h4("Save Joined Table to Database"),
                                                 fluidRow(column(width=3,
                                                                 textInput(inputId ="joinMulti_save2Db_title",
                                                                           label=NULL,
                                                                           value = "",
                                                                           placeholder = "Type New Table Name",
                                                                           width = NULL)),
                                                          column(width=3,
                                                                 actionBttn(inputId="joinMulti_save2Db_bttn",
                                                                            label="Save to Database",
                                                                            style="unite",
                                                                            color="primary",
                                                                            size="sm",
                                                                            block=FALSE,
                                                                            no_outline=FALSE,
                                                                            icon=icon("save")), align="left")
                                                 ),#endFluidRow
                                                 hr(),
                                                 h4("Download Joined Table to .csv"),
                                                 fluidRow(column(width=3,
                                                                 textInput(inputId ="joinMultiData_download_title",
                                                                           label=NULL,
                                                                           value = "",
                                                                           placeholder = "Type Download TItle (no extension)",
                                                                           width = NULL)),
                                                          column(width=3,
                                                                 downloadBttn(outputId="download_joinMulti_data",
                                                                              label="Download",
                                                                              style="unite",
                                                                              color="primary",
                                                                              size="sm",
                                                                              block=FALSE,
                                                                              no_outline=FALSE), align="left")
                                                 )#end FluidRow
                                                 
                                        )#end tabPanel
                                      ),#end tabBox
                                      hr(),
                                      fluidRow(
                                        column(width=3,
                                               offset=8,
                                               actionBttn(
                                                 inputId = "JoinMulti_Send_Query",
                                                 label = "Join Databases", 
                                                 style = "simple",
                                                 color = "primary"))  
                                      )#end fluidRow
                              )#end box
                            ), #end fluidRow
                            
                            fluidRow(
                              conditionalPanel(condition = "input.joinMulti_view_sql_query",
                                               column(width=12,
                                                      h3("Sql Query Input"),
                                                      verbatimTextOutput(outputId="view_sql_query_for_joinMulti")))
                            ), #end fluidRow
                           fluidRow(
                             conditionalPanel(condition="input.joinMulti_view_tables",
                                              rHandsontableOutput("load_db_rhandsometable_joinMulti"))
                           ),
                            fluidRow(
                              column(width=12,
                                     #conditional panel setup that allows the text or table output to be seen
                                     conditionalPanel(condition="input.joinMulti_viewOutput == 'TEXT'",
                                                      verbatimTextOutput(outputId="view_joinMulti_query")),
                                     conditionalPanel(condition="input.joinMulti_viewOutput == 'TABLE'",
                                                      rHandsontableOutput("joinMulti_output_rhandsometable")))
                            )#end fluidRow
                            
)#end tabitem
