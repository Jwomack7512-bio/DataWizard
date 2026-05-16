#__________________________________________________________________________

#JOIN000 - Join Tab

#This tab allows the option for the user to join multiple tables for a query
#which is kind of the point of this application I suppose

#__________________________________________________________________________


#creates an array that stores the choice values for the "join_select_tables_to_join"
#this selects all the tables in the db and removes the first selected to give the 
#user the option of selecting from the remaining values
my_choices <- reactive({
  req(input$join_first_table) #requires the first variable to be created
  my_choices <- dbListTables(my_db())[!(dbListTables(my_db()) %in% input$join_first_table)] #stores choices to output where its the db minus the first join variable
})

#updates the pickerinput to contain the values from teh my_choices array to create the render UI for join_remaining_tables_ui
observeEvent(input$join_first_table, {
  updatePickerInput(session,
                    "join_select_tables_to_join",
                    choices = my_choices())
})

#updates the selectInput with the table names of the loaded sqlite database
observeEvent(input$Button_load_database, {
  updateSelectInput(session,
                    "join_first_table",
                    choices = dbListTables(my_db()))
})

#updates the values for the column selection of the first join table
# observeEvent(input$join_select_tables_to_join, {
#   req(input$join_select_tables_to_join)
#   updatePickerInput(session,
#                     "join_select_choices",
#                     choices = select_values(),
#                     selected = select_values())
# })

#this fills the select input for variable to join by. It checks which variables the tables have in common
#and outputs those as choices
observeEvent(input$join_first_table, {
  req(input$join_first_table)
  updateSelectInput(session,
                    "join_var_to_join",
                    choices = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$join_first_table))))
})

observeEvent(input$join_select_tables_to_join,{
  req(input$join_custom_joinby)
  
  table1<-colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$join_first_table)))
  if(length(input$join_select_tables_to_join)==1){
    table2<-colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$join_select_tables_to_join)))
  }else{
    temp_table <- c()
    for(i in seq(length(input$join_select_tables_to_join))){
      table <- colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$join_select_tables_to_join[i])))
      #temp_table <- c(temp_table, table)
      if(i==1){
        temp_table <- table
      }else{
        temp_table <- temp_table[temp_table %in% unique(table)]
      }
    }
    table2 <- unique(temp_table)
  }

  mychoices <- table1[table1 %in% table2]
  updatePickerInput(session,
                    "join_vars_custom",
                    choices=mychoices,
                    selected = mychoices)
})

#renders ui that dynamically creates the amount of tables to join on
#the idea is that for every var picked in "join_select_tables_to_join" a picker
#input will be created for the user to select which columns to use
output$join_remaining_tables_ui <- renderUI({
  req(input$join_select_tables_to_join) #require user selects picker input tables to generate
  
  num_of_tables <- length(input$join_select_tables_to_join) #find number of tables user has selected
  tables <- input$join_select_tables_to_join #stores to array the inputs selected in the picker input
  
  lapply(seq(num_of_tables), function(i){ #dynamically creates the inputs for the number of variables selected
    
    fluidRow(hr(), column(width=4,
                          #creates the picker inputs that allows the user to select the columns of interest in the table
                          pickerInput(inputId = paste0("col_", tables[i]),
                                      label=paste0("Choose columns for ", tables[i]),
                                      choices=c("*", colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", tables[i])))),
                                      multiple=TRUE,
                                      selected = "*")
    ), #end Column
    column(width=4,
           pickerInput(inputId=paste0("DA_var2join_", tables[i]),
                       label="Select Variable(s) to Join By (Max 3)",
                       choices=colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", tables[i]))),
                       multiple=TRUE,
                       options=list("max-options"=3))),
    # column(width=4,
    #        #creates the radio buttons that lets the user pick the type of join desired
    #        prettyRadioButtons(inputId = paste0("radio_", tables[i]),
    #                           label="Choose Join Type",
    #                           outline=TRUE,
    #                           choices=c("left join",
    #                                     "inner join",
    #                                     "full join")),
    #        h6("These buttons do not work currently nor do the choosing columns inputs"),
    #        
    #        ) #end column
    
    ) #end fluidRow
  }) #end lapply
}) #end renderUI

#this function returns colnames user selects to view in final table output
#It grabs the colnames of each table in database selected then concats them and removes duplicates
# select_values <- reactive({
#   req(input$join_select_tables_to_join)
#   select_terms <- vector() #initialize starting vector
#   
#   first_table_name = input$join_first_table    #first table
#   first_table_cols = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$join_first_table))) #first table column names
#   select_terms <- append(select_terms, first_table_cols) #add colnames to vector
#   
#   num_of_tables <- length(input$join_select_tables_to_join) #find number of tables user has selected
#   tables_to_join <- input$join_select_tables_to_join #names of tables to join by
#   for(i in seq(num_of_tables)){ #for each table in selected targets
#     current_table_cols = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", tables_to_join[i]))) #get colnames of current table
#     select_terms <- append(select_terms, current_table_cols) #add colnames to vector
#   }
#   select_terms <- unique(select_terms) #remove all duplicates from array
#   
#   return(select_terms)
# })
#w <- Waiter$new()
# w <- Waiter$new(
#   html = spin_google(), 
#   color = "black",
#   h4("Loading Data")
# )
#performs query for join when button is pressed, storing the result 
sqlQuery_join <- eventReactive(input$Join_Send_Query, {
  #This observe just prints statements to the console 
  # observe({
  #   main_table = tbl(my_db(), input$join_first_table)
  #   vectorOfTables <- sql_tables_to_list(my_db(), input$join_select_tables_to_join)
  #   print(my_join_data(input$join_type_of_join, main_table, vectorOfTables))
  #   })
  #waiter_show(html = waiting_screen, color = "black")
  #w$show()
  waiter_show(html = tagList(
    spin_flower(),
    h4("Joining Datasets...")
  ), color = "black")
  main_table = tbl(my_db(), input$join_first_table) #set main table for join
  vectorOfTables <- sql_tables_to_list(my_db(), input$join_select_tables_to_join) #creates vector of list of tables to join
  tableOut <- my_join_data(input$join_type_of_join, main_table, vectorOfTables, input$join_custom_joinby, input$join_vars_custom) #join tables
  #$tableOut <- tableOut %>% select(input$join_select_choices) %>% collect() #select values to view in output table, collect needed to finalize
  tableOut <- tableOut %>% collect()
  #Sys.sleep(3) # do something that takes time
  waiter_hide()
  #w$hide() # hide the waiter
  
  return(tableOut)
}) 

#outputs query to text output
output$view_join_query <- renderPrint({sqlQuery_join()})

#outputs query to table output 
output$join_output_rhandsometable <- renderRHandsontable({
  rhandsontable(sqlQuery_join(), readOnly=TRUE, contextMenu = FALSE)
})

#prints the sql query for the user to see.  
output$view_sql_query_for_join <- renderPrint({
  main_table = tbl(my_db(), input$join_first_table) #set main table for join
  vectorOfTables <- sql_tables_to_list(my_db(), input$join_select_tables_to_join) #creates vector of list of tables to join
  tableOut <- my_join_data(input$join_type_of_join, main_table, vectorOfTables, input$join_custom_joinby, input$join_vars_custom) #join tables
  #tableOut <- tableOut %>% select(input$join_select_choices) #select values to view in output table
  tableOut <- tableOut %>% explain() #displays sql query that dplyr uses
})

#download joined database table to csv
output$download_join_data <- downloadHandler(
  filename = function(){
    paste(input$joinData_download_title, ".csv", sep = "")
  },
  content = function(file){
    write.csv(sqlQuery_join(), file, row.names = FALSE)
  }
)

#when save to database button is pressed, value is written to database
#updates values of select/picker inputs
observeEvent(input$join_save2Db_bttn, {
  table_name = input$join_save2Db_title #name saved to table in db
  DBI::dbWriteTable(my_db(), table_name, sqlQuery_join()) #writes table to database
  
  db = parseFilePaths(volumes, input$find_database_location)$datapath
  session$sendCustomMessage(type = 'testmessage',
                            message = paste("Table, ", table_name, ", saved to db, ", substr(db, 3, nchar(db))))
})



