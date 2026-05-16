TAB_JoinDatabase <- tabItem(tabName = "TAB_JoinDatabase", 
                            
#____________________________________
#ToolTip Help
#____________________________________
                          fluidRow(
                              column(width=2,
                                     offset=10,
                                     dropdownButton(
                                       status="info",
                                       icon=icon("info"),
                                       width="1000px",
                                       size="xs",
                                       right = TRUE,
                                       tooltip=tooltipOptions(title = "Click for help",
                                                              placement="left"),
                                       h2('Join Database'),
                                       p("This will contain a pdf to help explain the technical stuff of what we doing")
                                       
                                     ), #end dropdownButton
                                     align="right")
                            ), #end fluidRow
                            br(),
                            #shinyDirButton(id = "indir", label = "Choose directory", title = "Choose a directory")
                            fluidRow(
                                     box(title="Join Database Tables",
                                         status="primary", 
                                         solidHeader=TRUE,
                                         closable = FALSE,
                                         collapsible = TRUE,
                                         width=12,
                                         tabBox(
                                           title = "",
                                           id = "tabbox1",
                                           width=12,
                                           tabPanel("Join Tables",
                                                    fluidRow(
                                                      #end Tabbox
                                                      column(width=12,
                                                             "Select first table to join and all tables to join with it.",
                                                             prettyCheckbox(inputId="join_custom_joinby",
                                                                            label="The default joins on all matching variables.  I would like to select the variables to join by",
                                                                            value=NULL)
                                                             )
                                                    ), #end fluidRow
                                                    hr(),
                                                    fluidRow(
                                                      column(width=4,
                                                             selectInput(inputId="join_first_table",
                                                                         label="Select Starting Table",
                                                                         choices = character())),
                                                      column(width=4,
                                                             pickerInput(inputId="join_select_tables_to_join",
                                                                         label="Select Tables to Join", 
                                                                         choices=character(), 
                                                                         multiple=TRUE)),
                                                      column(width=4,
                                                             prettyRadioButtons(inputId ="join_type_of_join",
                                                                                label="Choose Join Type",
                                                                                outline=TRUE,
                                                                                choices=c("Left Join" = "LEFT JOIN",
                                                                                          "Inner Join" = "INNER JOIN",
                                                                                          "Full Join" = "FULL JOIN")))
                                                    )#end fluidRow
                                                    ,conditionalPanel(condition="input.join_custom_joinby"
                                                                      ,fluidRow(column(width=4
                                                                                       ,offset = 4
                                                                                       ,pickerInput(inputId="join_vars_custom"
                                                                                                    ,label = "Custom Join By:"
                                                                                                    ,choices=character(),
                                                                                                    multiple=TRUE))))
                                           ),#end tabPanel
                                           # tabPanel("Select Values",
                                           #          fluidRow(
                                           #            pickerInput(inputId="join_select_choices",
                                           #                        label="Select Columns", 
                                           #                        choices=character(), 
                                           #                        options=list('actions-box'=TRUE), 
                                           #                        multiple=TRUE)
                                           #          ),#end FluidRow
                                                    # fluidRow(
                                                    #   uiOutput("join_remaining_tables_ui")
                                                    # )#end fluidRow
                                           #),#end tabPanel
                                           # tabPanel("Join Options",
                                           #          h4("*Non-Functional*")
                                           #          ),
                                           tabPanel("Viewing Options",
                                                    radioGroupButtons(
                                                      inputId = "join_viewOutput",
                                                      label = "View Query Output In",
                                                      choices = c("Table Form" = "TABLE",
                                                                  "Text Form" = "TEXT"),
                                                      status = "primary"),
                                                    prettyCheckbox(inputId="join_view_sql_query",
                                                                   label="View SQL Code",
                                                                   value=FALSE),
                                                    div(style="display: inline-block;vertical-align:top;padding-top:30px;padding-left:30px",
                                                        materialSwitch(inputId = "join_turn_limit_on",
                                                                       label = NULL, 
                                                                       value = TRUE,
                                                                       status = "primary"))
                                                    # div(style="display: inline-block;vertical-align:top; width: 10px;",HTML("<br>")),
                                                    # div(style="display: inline-block;vertical-align:top;",
                                                    #     textInput(inputId = "join_limit_amount",
                                                    #               label = "Limit Viewing Results To:",
                                                    #               value = "10")),
                                                    # 
                                                  ),#end tabPanel
                                           tabPanel("Save Data",
                                                    h4("Save Joined Table to Database"),
                                                    fluidRow(column(width=3,
                                                                    textInput(inputId ="join_save2Db_title",
                                                                              label=NULL,
                                                                              value = "",
                                                                              placeholder = "Type New Table Name",
                                                                              width = NULL)),
                                                             column(width=3,
                                                                    actionBttn(inputId="join_save2Db_bttn",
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
                                                                    textInput(inputId ="joinData_download_title",
                                                                              label=NULL,
                                                                              value = "",
                                                                              placeholder = "Type Download TItle (no extension)",
                                                                              width = NULL)),
                                                             column(width=3,
                                                                    downloadBttn(outputId="download_join_data",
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
                                                    inputId = "Join_Send_Query",
                                                    label = "Join Databases", 
                                                    style = "simple",
                                                    color = "primary"))  
                                         )#end fluidRow
                                     )#end box
                            ), #end fluidRow
           
                            fluidRow(
                              conditionalPanel(condition = "input.join_view_sql_query",
                                               column(width=12,
                                                      h3("Sql Query Input"),
                                                      verbatimTextOutput(outputId="view_sql_query_for_join")))
                            ), #end fluidRow
                            fluidRow(
                              column(width=12,
                                     #conditional panel setup that allows the text or table output to be seen
                                     conditionalPanel(condition="input.join_viewOutput == 'TEXT'",
                                                      shinycssloaders::withSpinner(verbatimTextOutput(outputId="view_join_query"))),
                                     conditionalPanel(condition="input.join_viewOutput == 'TABLE'",
                                                      shinycssloaders::withSpinner(rHandsontableOutput("join_output_rhandsometable"))))
                            )#end fluidRow
                            
)#end tabitem

