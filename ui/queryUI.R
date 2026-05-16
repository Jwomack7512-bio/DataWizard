#This tab corresponds to the "Load Database" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------


TAB_Query <- tabItem(tabName = "TAB_Query", 
                            tags$h2("Query Options"),
                            fluidRow(
                              column(width=9,
                                 box(
                                   #this is a box that holds the import data options.
                                   title="Data Options", 
                                   status="primary", 
                                   solidHeader=TRUE, 
                                   collapsible=TRUE, 
                                   width=NULL,
                                   tabBox(
                                     title = NULL, width = 12, 
                                     # The id lets us use input$tabset1 on the server to find the current tab
                                     id = "tabset1",
 #__________________________________________________________________________________________________________
 
 #TABPANEL: Basics
 
 # This is a tab of the tabbox that sets up the basic query.
 # Allows user to select table from DB to choose along with which columns of data
 # Allows user to enter patient id and filter by it (which is the whole point I beleive)
 # Applies a 10 limit to the query to keep the searches small but user can change it
 # It currently supports up to four filters and uses shinyjs to hide them and make more appear.
 
 #__________________________________________________________________________________________________________
                                     tabPanel("Basics",
                                         fluidRow(
                                           column(width=4,
                                                  selectInput(inputId = "query_db_table",
                                                              label = "Select Table", 
                                                              choices = character())),
                                           column(width=4,
                                                  pickerInput(inputId="query_db_table_columns",
                                                              label="Select Columns to Add", 
                                                              choices=character(), 
                                                              options=list('actions-box'=TRUE), 
                                                              multiple=TRUE)), 
                                           column(width=4,
                                                  textInput(inputId = "filter_value",
                                                            label = "Type Patient Number to Filter By", 
                                                            value = "16938528"))
                                         ),#end fluidRow
                                         
                                            
                                         #apparently if I don't have this button as a requirement then the program wants to be slower than me procrastinating on my hw. 
                                         div(style="display: inline-block;align:right;"),
                                             actionBttn(
                                           inputId = "Send_Query",
                                           label = "Query Database", 
                                           style = "simple",
                                           color = "primary"
                                         )
                                   
                                 ),#end tabPanel
 #__________________________________________________________________________________________________________
 
 #TABPANEL: FILTER DATA
 
 # This is a tab of the tabbox that is used to apply filters to the database query.
 # It currently supports up to four filters and uses shinyjs to hide them and make more appear.
 
 #__________________________________________________________________________________________________________
                                 tabPanel("Filter",
                                          fluidRow(
                                            column(width = 6,
                                                   radioGroupButtons(
                                                     inputId = "FILTER_NUMBER_OPTIONS",
                                                     label = "Number of Filters to Apply",
                                                     choices = c("One", 
                                                                 "Two", "Three", "Four"),
                                                     justified = TRUE,
                                                     checkIcon = list(
                                                       yes = icon("ok", 
                                                                  lib = "glyphicon"))
                                                   )
                                            )#endCOlumn
                                          ), #endFluidRow
                                          fluidRow(
                                            column(width=1,
                                                   #This div is used to center checkboxInputs because checkbox inputs want to 
                                                   #personally annoy me and be out of line with everything else in the FluidRow
                                                   div(style = "display: inline-block;"),
                                                   materialSwitch(inputId="filter_on", 
                                                                  label="Toogle", 
                                                                  value=FALSE, 
                                                                  status='primary')), 
                                            column(width = 3,
                                                   selectInput(inputId="filter_var", 
                                                               label = "Variable", 
                                                               character())),
                                            #uiOutput("filter_var_ui")),
                                            column(width = 2,
                                                   pickerInput(inputId="filter_sym", 
                                                               label = "Condition", 
                                                               choices = list(
                                                                       numerical = c("=", "!=", "<", ">"),
                                                                       categorical = c("=" = "equal_cat",
                                                                                       "!=" = "not_equal_cat")))),
                                            column(width = 3,
                                                   textInput(inputId="filter_num", 
                                                             label="Input", 
                                                             value = ""))

                                          ), #endFluidROW
                                          #this div uses shinyjs to hide this filter row.  This row will be added depending on the value
                                          #of FILTER_NUMBER_OPTIONS
                                          div(id="filter_div_2",
                                              fluidRow(
                                                column(width=1,
                                                       #This div is used to center checkboxInputs because checkbox inputs want to 
                                                       #personally annoy me and be out of line with everything else in the FluidRow
                                                       div(style = "display: inline-block;"),
                                                       materialSwitch(inputId="filter_on_2", 
                                                                      label="Toogle", 
                                                                      value=FALSE, 
                                                                      status='primary')), 
                                                column(width = 3,
                                                       selectInput(inputId="filter_var_2", 
                                                                   label = "Variable", 
                                                                   character())),
                                                #uiOutput("filter_var_ui")),
                                                column(width = 2,
                                                       pickerInput(inputId="filter_sym_2", 
                                                                   label = "Condition", 
                                                                   choices = list(
                                                                           numerical = c("=", "!=", "<", ">"),
                                                                           categorical = c("=" = "equal_cat",
                                                                                           "!=" = "not_equal_cat")))),
                                                column(width = 3,
                                                       textInput(inputId="filter_num_2", 
                                                                 label="Input", 
                                                                 value = ""))
                                                
                                              ) #endFluidROW
                                          ) %>%shinyjs::hidden(),   
                                          
                                          div(id="filter_div_3",
                                              fluidRow(
                                                column(width=1,
                                                       #This div is used to center checkboxInputs because checkbox inputs want to 
                                                       #personally annoy me and be out of line with everything else in the FluidRow
                                                       div(style = "display: inline-block;"),
                                                       materialSwitch(inputId="filter_on_3", 
                                                                      label="Toogle", 
                                                                      value=FALSE, 
                                                                      status='primary')), 
                                                column(width = 3,
                                                       selectInput(inputId="filter_var_3", 
                                                                   label = "Variable", 
                                                                   character())),
                                                #uiOutput("filter_var_ui")),
                                                column(width = 2,
                                                       pickerInput(inputId="filter_sym_3", 
                                                                   label = "Condition", 
                                                                   choices = list(
                                                                           numerical = c("=", "!=", "<", ">"),
                                                                           categorical = c("=" = "equal_cat",
                                                                                           "!=" = "not_equal_cat")))),
                                                column(width = 3,
                                                       textInput(inputId="filter_num_3", 
                                                                 label="Input", 
                                                                 value = ""))
                                                
                                              ) #endFluidROW
                                          ) %>%shinyjs::hidden(), #end Div
                                          
                                          div(id="filter_div_4",
                                              fluidRow(
                                                column(width=1,
                                                       #This div is used to center checkboxInputs because checkbox inputs want to 
                                                       #personally annoy me and be out of line with everything else in the FluidRow
                                                       div(style = "display: inline-block;"),
                                                       materialSwitch(inputId="filter_on_4", 
                                                                      label="Toogleg
                                                                      ", 
                                                                      value=FALSE, 
                                                                      status='primary')), 
                                                column(width = 3,
                                                       selectInput(inputId="filter_var_4", 
                                                                   label = "Variable", 
                                                                   character())),
                                                #uiOutput("filter_var_ui")),
                                                column(width = 2,
                                                       pickerInput(inputId="filter_sym_4", 
                                                                   label = "Condition", 
                                                                   choices = list(
                                                                           numerical = c("=", "!=", "<", ">"),
                                                                           categorical = c("=" = "equal_cat",
                                                                                           "!=" = "not_equal_cat")))),
                                                column(width = 3,
                                                       textInput(inputId="filter_num_4", 
                                                                 label="Input", 
                                                                 value = ""))
                                                
                                              ) #endFluidROW
                                          ) %>%shinyjs::hidden() #end Div
                                 )#end tabPanel
                               )#end tabBox
                             )#end Box
                              ),#end column
 
 #__________________________________________________________________________________________________________
 
 #SideBox with Viewing Options
 
 # This is the side box used in this program
 
 #__________________________________________________________________________________________________________
                           column(width=3,
                                  box(
                                     #this is a box that holds the import data options.
                                     title="Viewing Options", 
                                     status="primary", 
                                     solidHeader=TRUE, 
                                     collapsible=TRUE, 
                                     width=NULL,
                                     fluidRow(
                                       div(style="display: inline-block;vertical-align:top;padding-top:30px;padding-left:30px",
                                           materialSwitch(inputId = "turn_limit_on",
                                                          label = NULL, 
                                                          value = TRUE,
                                                          status = "primary")),
                                       div(style="display: inline-block;vertical-align:top; width: 10px;",HTML("<br>")),
                                       div(style="display: inline-block;vertical-align:top;",
                                           textInput(inputId = "query_limit_amount",
                                                     label = "Limit Viewing Results To:",
                                                     value = "10"))
                                     ),#end FluidRow
                                     fluidRow(
                                       column(width=10, offset=1,
                                              radioGroupButtons(
                                                inputId = "query_viewOutput",
                                                label = "View Query Output In", 
                                                choices = c("Text Form", "Table Form"),
                                                status = "primary"))
                                      ), #end fluidRow
                                     fluidRow(
                                       column(width=10, offset = 1,
                                              awesomeCheckbox(inputId="query_show_sql_input",
                                                              label = "Show SQL Input", 
                                                              value = TRUE))
                                     )#end fluidRow
                                     
                                     
                                     )#end box
                                  ) #end column
                            ),# endFluid row
 
 #__________________________________________________________________________________________________________
 
 #Text/Table Output
 
 # This part of the UI code is involed in creating the text/table outputs under the box on page
 
 #__________________________________________________________________________________________________________
                            conditionalPanel(condition = "input.query_show_sql_input",
                                             h3("Sql Query Input"),
                                             verbatimTextOutput(outputId="view_sql_query")),

                           fluidRow(
                             column(width=12,
                                    #conditional panel setup that allows the text or table output to be seen
                                    conditionalPanel(condition="input.query_viewOutput == 'Text Form'",
                                                     verbatimTextOutput(outputId="view_query")),
                                    conditionalPanel(condition="input.query_viewOutput == 'Table Form'",
                                                     rHandsontableOutput("output_rhandsometable"))
                             ) #end column
                           ) # end fluidRow

) # end tabItem
