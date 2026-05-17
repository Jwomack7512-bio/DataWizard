#This tab corresponds to the "Data Management" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 22, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_DATAVIEW <- tabItem(tabName = "TAB_DATAVIEW",
        #this row will create a tabbox that will be used to play with the data. 
        #ideal it can select rows, filter, and other such options
        
        fluidRow(column(width = 12,
          box(
            #this is a box that holds the import data options.
            title = "Data Processing", 
            statu = "primary", 
            solidHeader = TRUE, 
            collapsible = TRUE, 
            width = NULL,
            tabBox(
              title = NULL, 
              width = 12, 
              # The id lets us use input$tabset1 on the server to find the current tab
              id = "tabset1",
#__________________________________________________________________________________________________________


#TABPANEL: IMPORT DATA


#__________________________________________________________________________________________________________

              tabPanel("Choose Data",
                       fluidRow(column(width = 8,
                                       div(style = "padding-left: 20px;",
                                           awesomeRadio(inputId = "db_or_dt"
                                                        ,label = "Where to load data from"
                                                        ,choices = c("Connect Database", "Load Data Table")
                                                        ,inline = TRUE
                                                        ,status = "danger"))
                                       ,conditionalPanel(condition = "input.db_or_dt == 'Connect Database'",
                                                        
                                                        pickerInput(inputId = "main_datatable_to_use",
                                                                    label = "Datatable to use",
                                                                    choices = c("Uploaded database" = "uploaded",
                                                                                "Joined Table" = "joined",
                                                                                "MultiJoined Table" = "multiJoin"),
                                                                    selected = "joined"),
                                                        conditionalPanel(condition = "input.main_datatable_to_use=='uploaded'",
                                                                         pickerInput(inputId = "table_from_uploaded_to_use",
                                                                                     label = "Select Table to",
                                                                                     choices = c()))
                                                        
                                                        # ,column(width=3,
                                                        #        radioButtons(
                                                        #                inputId = "dataUI_TABLE_OPTIONS",
                                                        #                label = "Select Table Style",
                                                        #                choices = c("rhandsomeTable", "R Default Table", "Data Table from DT Package")))
                                                        
                                       )
                                       ,conditionalPanel(condition = "input.db_or_dt == 'Load Data Table'",
                                                         bs_embed_tooltip(
                                                                 fileInput(inputId = "datatable_in", 
                                                                           label = "Import File"),
                                                                 title = "File types: .csv, .txt, .xls, xlsx, .sav, .sas7bdat, .xpt",
                                                                 placement = "right")
                                       )
                                       ,pickerInput(inputId = "main_column_select",
                                                   label = "Columns to Use",
                                                   multiple = TRUE,
                                                   options = list(`actions-box` = TRUE),
                                                   choices = c())
                                       )
                                ,conditionalPanel(condition = "input.db_or_dt == 'Load Data Table'",
                                                  column(width = 3
                                                         ,offset = 1
                                                         ,box(title = "Advanced Options",
                                                              status = NULL,
                                                              solidHeader = FALSE,
                                                              collapsible = TRUE,
                                                              collapsed = TRUE,
                                                              width = NULL,
                                                              checkboxInput(inputId = "main_option_first_row_not_header"
                                                                            ,label = "No Header Row"
                                                                            ,value = FALSE)
                                                              ,numericInput(inputId = "main_option_skip_rows"
                                                                            ,label = "Skip Rows"
                                                                            ,value = 0
                                                                            ,min = 0)
                                                              ,hr()
                                                              ,selectInput(inputId = "main_option_separator"
                                                                           ,label = "Column Separator (CSV/TXT only)"
                                                                           ,choices = c("Comma ( , )"    = ","
                                                                                       ,"Semicolon ( ; )" = ";"
                                                                                       ,"Tab"             = "\t"
                                                                                       ,"Pipe ( | )"      = "|"
                                                                                       ,"Space"           = " ")
                                                                           ,selected = ",")
                                                              ,selectInput(inputId = "main_option_encoding"
                                                                           ,label = "File Encoding (CSV/TXT only)"
                                                                           ,choices = c("UTF-8"    = "UTF-8"
                                                                                       ,"Latin-1"  = "latin1"
                                                                                       ,"UTF-16"   = "UTF-16")
                                                                           ,selected = "UTF-8")
                                                              ,textInput(inputId = "main_option_na_strings"
                                                                         ,label = "NA String(s) — comma-separated"
                                                                         ,value = "NA"
                                                                         ,placeholder = "NA, N/A, ., -99")
                                                         ) #end box
                                                  ) #column end
                                                  )
                                
                               )

                       
                       ),#end tablPanel ImportData


#__________________________________________________________________________________________________________

#TABPANEL: FILTER DATA

#__________________________________________________________________________________________________________

              tabPanel("Filter",
                       fluidRow(
                         column(width = 3,
                                pickerInput(
                                  inputId = "FILTER_NUMBER_OPTIONS",
                                  label = "Number of Filters to Apply",
                                  choices = c("No Filters",
                                              "1",
                                              "2", 
                                              "3", 
                                              "4"
                                              ,"5"
                                              ,"6"
                                              ,"7"
                                              ,"8"))
                                )
                       ), #endFluidRow
                       div(id="filter_div_1",
                       fluidRow(
                         column(width=2,
                                #This div is used to center checkboxInputs because checkbox inputs want to
                                #personally annoy me and be out of line with everything else in the FluidRow
                                div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                materialSwitch(inputId="filter_on_1",
                                               label="Filter 1",
                                               value=FALSE,
                                               status='primary'))),
                         column(width = 2,
                                selectInput(inputId="filter_var_1",
                                            label = "Variable",
                                            character())),
                         #uiOutput("filter_var_ui")),
                         column(width = 2,
                                pickerInput(inputId="filter_sym_1",
                                            label = "Condition",
                                            choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                         column(width = 3,
                                #this opens a panel for categorical inputs for the user
                                conditionalPanel(condition="input.filter_sym_1=='=' || input.filter_sym_1=='>' || input.filter_sym_1=='<' || input.filter_sym_1=='!='",
                                                 textInput(inputId="filter_text_1",
                                                           label="Value",
                                                           value = "")),
                                conditionalPanel(condition="input.filter_sym_1=='between' || input.filter_sym_1=='!between'" ,
                                                 textInput(inputId="filter_num_min_1",
                                                              label="Lower Limit",
                                                              value=""))),
                         column(width = 3,
                                        conditionalPanel(condition="input.filter_sym_1=='between' || input.filter_sym_1=='!between'",
                                                          textInput(inputId="filter_num_max_1",
                                                                       label="Upper Limit",
                                                                        value=""))
                                ) #end Column
                       ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       #this div uses shinyjs to hide this filter row.  This row will be added depending on the value
                       #of FILTER_NUMBER_OPTIONS
                       div(id="filter_div_2",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_2",
                                                             label="Filter 2",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_2",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_2",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_2=='=' || input.filter_sym_2=='>' || input.filter_sym_2=='<' || input.filter_sym_2=='!='",
                                                           textInput(inputId="filter_text_2",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_2=='between' || input.filter_sym_2=='!between'" ,
                                                           textInput(inputId="filter_num_min_2",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_2=='between' || input.filter_sym_2=='!between'",
                                                           textInput(inputId="filter_num_max_2",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_3",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_3",
                                                             label="Filter 3",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_3",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_3",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_3=='=' || input.filter_sym_3=='>' || input.filter_sym_3=='<' || input.filter_sym_3=='!='",
                                                           textInput(inputId="filter_text_3",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_3=='between' || input.filter_sym_3=='!between'" ,
                                                           textInput(inputId="filter_num_min_3",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_3=='between' || input.filter_sym_3=='!between'",
                                                           textInput(inputId="filter_num_max_3",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_4",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_4",
                                                             label="Filter 4",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_4",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_4",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_4=='=' || input.filter_sym_4=='>' || input.filter_sym_4=='<' || input.filter_sym_4=='!='",
                                                           textInput(inputId="filter_text_4",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_4=='between' || input.filter_sym_4=='!between'" ,
                                                           textInput(inputId="filter_num_min_4",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_4=='between' || input.filter_sym_4=='!between'",
                                                           textInput(inputId="filter_num_max_4",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_5",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_5",
                                                             label="Filter 5",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_5",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_5",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_5=='=' || input.filter_sym_5=='>' || input.filter_sym_5=='<' || input.filter_sym_5=='!='",
                                                           textInput(inputId="filter_text_5",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_5=='between' || input.filter_sym_5=='!between'" ,
                                                           textInput(inputId="filter_num_min_5",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_5=='between' || input.filter_sym_5=='!between'",
                                                           textInput(inputId="filter_num_max_5",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_6",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_6",
                                                             label="Filter 6",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_6",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_6",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_6=='=' || input.filter_sym_6=='>' || input.filter_sym_6=='<' || input.filter_sym_6=='!='",
                                                           textInput(inputId="filter_text_6",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_6=='between' || input.filter_sym_6=='!between'" ,
                                                           textInput(inputId="filter_num_min_6",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_6=='between' || input.filter_sym_6=='!between'",
                                                           textInput(inputId="filter_num_max_6",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_7",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_7",
                                                             label="Filter 7",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_7",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_7",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_7=='=' || input.filter_sym_7=='>' || input.filter_sym_7=='<' || input.filter_sym_7=='!='",
                                                           textInput(inputId="filter_text_7",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_7=='between' || input.filter_sym_7=='!between'" ,
                                                           textInput(inputId="filter_num_min_7",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_7=='between' || input.filter_sym_7=='!between'",
                                                           textInput(inputId="filter_num_max_7",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       div(id="filter_div_8",
                           fluidRow(
                                   column(width=2,
                                          #This div is used to center checkboxInputs because checkbox inputs want to
                                          #personally annoy me and be out of line with everything else in the FluidRow
                                          div(style="display: inline-block;vertical-align:top; padding-top:30px;",
                                              materialSwitch(inputId="filter_on_8",
                                                             label="Filter 8",
                                                             value=FALSE,
                                                             status='primary'))),
                                   column(width = 2,
                                          selectInput(inputId="filter_var_8",
                                                      label = "Variable",
                                                      character())),
                                   #uiOutput("filter_var_ui")),
                                   column(width = 2,
                                          pickerInput(inputId="filter_sym_8",
                                                      label = "Condition",
                                                      choices = c("=", "!=", "<", ">", "between", "!between", "remove NA"))),
                                   column(width = 3,
                                          #this opens a panel for categorical inputs for the user
                                          conditionalPanel(condition="input.filter_sym_8=='=' || input.filter_sym_8=='>' || input.filter_sym_8=='<' || input.filter_sym_8=='!='",
                                                           textInput(inputId="filter_text_8",
                                                                     label="Value",
                                                                     value = "")),
                                          conditionalPanel(condition="input.filter_sym_8=='between' || input.filter_sym_8=='!between'" ,
                                                           textInput(inputId="filter_num_min_8",
                                                                     label="Lower Limit",
                                                                     value=""))),
                                   column(width = 3,
                                          conditionalPanel(condition="input.filter_sym_8=='between' || input.filter_sym_8=='!between'",
                                                           textInput(inputId="filter_num_max_8",
                                                                     label="Upper Limit",
                                                                     value=""))
                                   ) #end Column
                           ) #endFluidROW
                       ) %>%shinyjs::hidden(),
                       "Note: if filtering by date, you may need to convert the values using the convert function in the edit tab"
                       
              ),#end tabPanel

#__________________________________________________________________________________________________________


#TABPANEL: Mutate DATA


#__________________________________________________________________________________________________________

tabPanel("Create Variable",
         #uiOutput("checkbox")),
         fluidRow(
           column(width=6,
                  #buttons to switch case for mutate options - transformation,
                  radioGroupButtons(inputId="mutate_radio_options",
                                    label="Choices",
                                    choices=c("Transformations" = "Transformations",
                                              "Conditional Mutation" = "Conditional_mutate",
                                              "Multiple Conditions" = "Multiple_conditions",
                                              "Date Difference" = "Date_difference"),
                                    status="primary"))),
                  #conditionalPanel for Transformation selection
                  conditionalPanel(condition="input.mutate_radio_options =='Transformations'",
                                   fluidRow(
                                     column(width=3,
                                            #pickerOptions for transformation options
                                            pickerInput(inputId="mutate_transformation_options",
                                                        label="Select Transformation",
                                                        choices=c("log(x)" = "log",
                                                                  "log(x+1)" = "logp1",
                                                                  "sqrt(x)" = "sqrt",
                                                                  "ax+b" = "axpb"))
                                            ), #end column

                                     #conditional panel for log options
                                     conditionalPanel(condition="input.mutate_transformation_options == 'log'",

                                                        column(width=3,
                                                             selectInput(inputId="mutate_trans_log",
                                                                         label="Select Column for log(x)",
                                                                         choices = character())),
                                                        column(width=3,
                                                             textInput(inputId="mutate_trans_log_name",
                                                                       label="New Variable Name",
                                                                       value="",
                                                                       placeholder="Type variable name here"))),
                                     #conditional panel for log(x+1)
                                     conditionalPanel(condition="input.mutate_transformation_options == 'logp1'",

                                                      column(width=3,
                                                             selectInput(inputId="mutate_trans_logp1",
                                                                         label="Select Column for log(x+1)",
                                                                         choices = character())),
                                                      column(width=3,
                                                             textInput(inputId="mutate_trans_logp1_name",
                                                                       label="New Variable Name",
                                                                       value="",
                                                                       placeholder="Type variable name here"))),
                                     #conditional panel for sqrt(x)
                                     conditionalPanel(condition="input.mutate_transformation_options == 'sqrt'",

                                                      column(width=3,
                                                             selectInput(inputId="mutate_trans_sqrt",
                                                                         label="Select Column for sqrt(x)",
                                                                         choices = character())),
                                                      column(width=3,
                                                             textInput(inputId="mutate_trans_sqrt_name",
                                                                       label="New Variable Name",
                                                                       value="",
                                                                       placeholder="Type variable name here"))),
                                     #conditional panel for ax + b
                                     conditionalPanel(condition="input.mutate_transformation_options == 'axpb'",

                                                      column(width=3,
                                                             selectInput(inputId="mutate_trans_axpb",
                                                                         label="Select Column for x",
                                                                         choices = character())),
                                                      column(width=3,
                                                             textInput(inputId="mutate_trans_axpb_name",
                                                                       label="New Variable Name",
                                                                       value="",
                                                                       placeholder="Type variable name here")))




                                  ),#end fluidRow
                                  #this conditional panel displays a and b options for ax+b
                                  #The other panel is based on a fluid row.  This uses additional rows so had to be created outside the initial fluidrow
                                  conditionalPanel(condition="input.mutate_transformation_options == 'axpb'",
                                                   fluidRow(column(width=3,
                                                                   offset = 3,
                                                                   textInput(inputId="mutate_trans_axpb_a",
                                                                             label = "a",
                                                                             value=""))
                                                   ),#end fluidRow
                                                   fluidRow(column(width=3,
                                                                   offset = 3,
                                                                   textInput(inputId="mutate_trans_axpb_b",
                                                                             label = "b",
                                                                             value=""))
                                                   )#end fluidRow
                                  ),#end conditional Panel
                                  conditionalPanel(condition="input.mutate_transformation_options=='logp1'",
                                                   fluidRow(column(width=3,
                                                                   checkboxInput(inputId="logp1_custom_input",
                                                                                 label="Input Custom Value",
                                                                                 value = FALSE)),
                                                            conditionalPanel(condition="input.logp1_custom_input",
                                                                           column(width=3,
                                                                                  textInput(inputId="logp1_custom_input_value",
                                                                                            label = "Custom Value",
                                                                                            value= "")))
                                                            ) #end FluidRow
                                                   )#end conditionalPanel logp1

                            ),#end conditionalPanel for transformation selection
         conditionalPanel(condition="input.mutate_radio_options =='Conditional_mutate'",
                          fluidRow(column(width=3,
                                          prettyCheckbox(inputId="mutate_conditMut_isChar",
                                                         label="Condition is non numeric",
                                                         value = FALSE))),

                                           fluidRow(
                                             column(width = 3,
                                                    selectInput(inputId="conditional_mutate_var",
                                                                label = "Variable",
                                                                choices=character())),
                                             column(width = 2,
                                                    pickerInput(inputId="conditional_mutate_condition",
                                                                label = "Condition",
                                                                choices =  c("=" = "==",
                                                                             "!=" = "!=",
                                                                             "<" = "<",
                                                                             ">" = ">"))),
                                             column(width = 3,
                                                    textInput(inputId="conditional_mutate_condition_text",
                                                              label="Categorical Input",
                                                              value = "")),
                                             column(width=3,
                                                    textInput(inputId="conditional_mutate_name",
                                                              label="New Variable Name",
                                                              value="",
                                                              placeholder="Type variable name here"))
                                ),#end fluidRow
                          fluidRow(
                                  column(width=3,
                                         offset=8,
                                         textInput(inputId="conditional_mutate_value_condit_true",
                                                   label = "Value if Conditional Statement is True",
                                                   value = ""),
                                  ) #end Column
                          ), #end Fluidrow
                          fluidRow(
                                  column(width=3,
                                         offset=8,
                                         textInput(inputId="conditional_mutate_value_condit_false",
                                                   label="Value if Conditional Statement is False",
                                                   value=""))
                          )#end fluidRow
                      ),#end conditional Panel Conditional Mutate
         conditionalPanel(condition="input.mutate_radio_options =='Multiple_conditions'",
                          fluidRow(column(width=4,
                                          selectInput(inputId="mutate_multicondit_select_column",
                                                      label="Select Column to Perform Mutate On",
                                                      choices=character())),
                                   column(width=4,
                                          div(style="display: inline-block;vertical-align:top;padding-top:20px",
                                                  actionButton(inputId = "push_options_for_multiConditions",
                                                               label = 'Begin',
                                                               class="btn-primary",
                                                               style="color:#FFF"), alight="left"))
                                   ), #end FluidRow

                          hr(),
                          fluidRow(column(width=4,
                                          uiOutput("multiple_outputs_select_colunms")),

                                   column(width=4,
                                          uiOutput("mulitple_outputs_categorical"))
                                  )#end fluidRow
         ),#end conditionalPanel for multiple conditions
         conditionalPanel(condition="input.mutate_radio_options =='Date_difference'",
                          fluidRow(column(width=9,
                                          pickerInput(inputId="date1",
                                                      label="First Column of Dates",
                                                      choices = c()),
                                          pickerInput(inputId="date2",
                                                      label="Second Column of Dates",
                                                      choices = c()),
                                          textInput(inputId="date_difference_name",
                                                    label="Column Name of Date Difference",
                                                    value="",
                                                    placeholder = "New Variable Name"),
                                          "*Difference = First Column of Dates - Second Column of Dates"),
                                   column(width=3,
                                          prettyRadioButtons(inputId = "date_difference_units",
                                                               label = "Units"
                                                               ,choices = c("auto",
                                                                            "weeks",
                                                                            "days",
                                                                            "hours",
                                                                            "mins")))
                                   )
                          
         )

         # ,fluidRow(column(width=12,
         #                 actionButton(inputId = "mutate_push",
         #                            label = 'Mutate',
         #                            class="btn-primary",
         #                            style="color:#FFF")),
         #          align="right")
                  #) #end column
                #) #end fluidRow
         ),#end tabPanel

#__________________________________________________________________________________________________________


#TABPANEL: EDIT DATA


#__________________________________________________________________________________________________________

            tabPanel("Edit",
                     radioGroupButtons(inputId="edit_radio_options",
                                       label="Choices",
                                       choices=c("Value Change" = "val_change"
                                                 ,"Convert" = "num_2_char"),
                                       status="primary"),
                     conditionalPanel(condition="input.edit_radio_options=='val_change'",
                                      fluidRow(column(width=4,
                                                      selectInput(inputId="data_edit_select_column",
                                                                  label="Select Column of data to Change",
                                                                  choices = character())),
                                               column(width=3,
                                                      pickerInput(inputId="data_edit_select_value",
                                                                  label = "Select value to change",
                                                                  choices=character())),
                                               column(width=3,
                                                      textInput(inputId="data_edit_new_value",
                                                                label="Change to:",
                                                                value=""))
                                      )#end fluidRow
                                      ),#end conditionalPanel
                     conditionalPanel(condition="input.edit_radio_options=='num_2_char'",
                                      radioButtons(inputId="edit_numChar_conversion_choice",
                                                   label= "Select Column to Convert from",
                                                   choices=c("Numeric to Character" = "num2char"
                                                             ,"Character to Numeric" = "char2num"
                                                             ,"Convert to Date" = "str2date")),
                                      fluidRow(column(width=3,
                                                      selectInput(inputId="edit_data_column_to_convert_numChar",
                                                                  label="Select Column to Convert",
                                                                  choices=character())),
                                               column(width=3,
                                                      "Type of Current Var:",
                                                      verbatimTextOutput("edit_typeofVar"))
                                               ),#end fluidRow

                                      )#end conditionalPanel edit radio options

                     ),#end TabPanel Edit
#__________________________________________________________________________________________________________

#TABPANEL: SORT DATA

#__________________________________________________________________________________________________________

              tabPanel("Sort",

                       fluidRow(
                         column(width = 3,
                                radioGroupButtons(
                                  inputId = "ARRANGE_NUMBER_OPTIONS",
                                  label = "Number of Variables to Sort By",
                                  choices = c("One",
                                              "Two"),
                                  justified = TRUE,
                                  checkIcon = list(
                                    yes = icon("ok",
                                               lib = "glyphicon"))
                                )
                         )#endCOlumn
                       ), #endFluidRow

                       fluidRow(
                         column(width=1,
                                div(style = "display: inline-block;"),
                                materialSwitch(inputId="arrange_on_1",
                                            label='Turn On',
                                            value=FALSE,
                                            status='primary')),
                         column(width=4,
                                selectInput(inputId="arrange1",
                                            label="Variable",
                                            choices = character())),

                         column(width=2,
                                div(style = "display: inline-block;"),
                                checkboxInput(inputId="desc1",
                                              label="Descending Order"))
                       ), #end Fluid Row

                       div(id="sort_div",
                           fluidRow(
                             column(width=1,
                                    div(style = "display: inline-block;"),
                                    materialSwitch(inputId="arrange_on_2",
                                                   label='Turn On',
                                                   value=FALSE,
                                                   status='primary')),
                             column(width=4,
                                    selectInput(inputId="arrange2",
                                                label="Variable",
                                                character())),
                             column(width=2,
                                    div(style = "display: inline-block;"),
                                    checkboxInput(inputId="desc2",
                                                  label="Descending Order"))
                           )#end Fluid Row
                       ) %>%shinyjs::hidden()

              ),#end tabPanel


#__________________________________________________________________________________________________________

#TABPANEL: Table Options

#__________________________________________________________________________________________________________

tabPanel("Table Options"
         # ,checkboxInput("dataview_table_filter_options"
                       # ,label = "Show Table Filters"
                       # ,value=FALSE)
         ,checkboxInput(inputId = "dataview_table_bordered"
                        ,label = "Bordered Table"
                        ,value=FALSE)
         
),

#__________________________________________________________________________________________________________

#TABPANEL: DOWNLOAD DATA

#__________________________________________________________________________________________________________

              tabPanel("Download Data",
                       textInput(inputId ="dataview_download_title",
                                 label=NULL,
                                 value = "",
                                 placeholder = "Type Download TItle",
                                 width = NULL
                       ),
                       # radioGroupButtons(
                       #   inputId = "dataview_download_radiobuttons",
                       #   label = NULL,
                       #   choices = c(".jpg",
                       #               ".png", ".pdf"),
                       #   individual = TRUE,
                       #   checkIcon = list(
                       #     yes = tags$i(class = "fa fa-circle",
                       #                  style = "color: steelblue"),
                       #     no = tags$i(class = "fa fa-circle-o",
                       #                 style = "color: steelblue"))
                       # ),
                       downloadBttn(outputId="downloadData",
                                    label="Download",
                                    style="unite",
                                    color="primary",
                                    size="sm",
                                    block=FALSE,
                                    no_outline=FALSE)

              )#end tabPanel

            )#end tabBox
                ,fluidRow(column(width=12,
                                 actionButton(inputId = "datamanagement_sendQuery",
                                             label = 'Send Query',
                                             class="btn-primary",
                                             style="color:#FFF")),
                         align="right")
          ) #end box
         )#end column
        ),#end fluidRow
#__________________________________________________________________________________________________________

#Table Output using Conditional Panels

#__________________________________________________________________________________________________________

        radioGroupButtons(
                inputId = "dataView_type_of_view",
                label = "Type of View",
                choices = c("View" = "DataView",
                            "Structure" = "data_struc",
                            "Summary" = "data_sum"),
                justified = TRUE,
                checkIcon = list(
                        yes = icon("ok",
                                   lib = "glyphicon"))),
        hr(),
        conditionalPanel(condition="input.dataView_type_of_view=='DataView'",
                                DT::dataTableOutput("dataview_output_DT_table")),
        # conditionalPanel(condition="input.dataUI_TABLE_OPTIONS=='rhandsomeTable'",
        #                  rHandsontableOutput("dataview_output_rhandsometable")),
        # conditionalPanel(condition="input.dataUI_TABLE_OPTIONS=='R Default Table'",
        #                  div(style = 'overflow-x: scroll', tableOutput("dataview_output_rtable"))),
        # conditionalPanel(condition="input.dataUI_TABLE_OPTIONS=='Data Table from DT Package'",
        #                  DT::dataTableOutput("dataview_output_DT_table"))),
        conditionalPanel(condition="input.dataView_type_of_view=='data_struc'",
                                          verbatimTextOutput("dataview_output_dataTable_structure")),
        conditionalPanel(condition="input.dataView_type_of_view=='data_sum'",
                                          "Numerical",
                                          DT::dataTableOutput("dataview_output_data_summary"),
                                          "Categorical",
                                          DT::dataTableOutput("dataview_output_dataTable_text")
                                        # verbatimTextOutput("myTableSummary")
                         )





)#end tabitem




