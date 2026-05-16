#__________________________________________________________________________

#QUERY000 - Query Tab

#This tab us where all the magic happens. Allows the user generate a query
#statment that is used to view the required database.  This app is meant to
#quickly look up a patients information from a large value of csv files so
#it will include options more general to that project.

#__________________________________________________________________________

#****************************FUNCTIONS***********************************

#this function builts the string for the search of a single table in the sql database
select_data_for_query <- function(db_table, table_col_names){
  #This adds the columns of the table together that the user selects from a pickerinput that will be table_col_names variable
  if(length(table_col_names) > 0){
    count = 0
    for(col_name in table_col_names){
      if(count==0){col_string <- col_name}
      else{col_string <- paste(col_string, ", ", col_name, sep="")}
      count = count + 1
    }#end for
    #this else selects all columns if none are selected
  }else{col_string = "* "}
  #creates the output in sql form pasting together the string vars
  string_to_output <- paste("SELECT", col_string, "FROM", db_table)
}

#this function creates the string output for the filter var
filter_for_query <- function(filter_variable, filter_value, filter_boolean){
  filter_string <- paste(filter_variable, filter_boolean, filter_value, sep="")
  string_to_output <- paste("WHERE", filter_string)
}

filters_for_query <- function(filter_variables, filter_booleans, filter_values){
  #original with pat_num
  first_filter <- paste(filter_variables[1], filter_booleans[1], filter_values[1], sep="")
  filter_strings = ""
  
  #filter 1
  if(input$filter_on){
    #checks if the filter is using the categorical boolenas
    if(input$filter_sym == "equal_cat" | input$filter_sym == "not_equal_cat"){
      #converts the search term to a string: term -> 'term'
      #this is needed for otherwise the sql will intepret it as integer and crash the search
      filter_values[2] = paste("'", filter_values[2], "'", sep="") 
      #this changes the boolen value to its proper form for sql query
      filter_booleans[2] = ifelse(input$filter_sym == "equal_cat", "=", "!=")
    }
    filter_strings <- paste(filter_strings, " AND ", filter_variables[2], filter_booleans[2], filter_values[2], sep="")
  }
  
  #filter 2
  if(input$filter_on_2){
    if(input$filter_sym_2 == "equal_cat" | input$filter_sym_2 == "not_equal_cat"){
      #converts the search term to a string: term -> 'term'
      #this is needed for otherwise the sql will intepret it as integer and crash the search
      filter_values[3] = paste("'", filter_values[3], "'", sep="") 
      #this changes the boolen value to its proper form for sql query
      filter_booleans[3] = ifelse(input$filter_sym_2 == "equal_cat", "=", "!=")
    }
    filter_strings <- paste(filter_strings," AND ", filter_variables[3], filter_booleans[3], filter_values[3], sep="")
  }
  
  #filter 3
  if(input$filter_on_3){
    if(input$filter_sym_3 == "equal_cat" | input$filter_sym_3 == "not_equal_cat"){
      #converts the search term to a string: term -> 'term'
      #this is needed for otherwise the sql will intepret it as integer and crash the search
      filter_values[4] = paste("'", filter_values[4], "'", sep="") 
      #this changes the boolen value to its proper form for sql query
      filter_booleans[4] = ifelse(input$filter_sym_3 == "equal_cat", "=", "!=")
    }
    filter_strings <- paste(filter_strings, " AND ", filter_variables[4], filter_booleans[4], filter_values[4], sep="")
  }
  
  #filter 4
  if(input$filter_on_4){
    if(input$filter_sym_4 == "equal_cat" | input$filter_sym_4 == "not_equal_cat"){
      #converts the search term to a string: term -> 'term'
      #this is needed for otherwise the sql will intepret it as integer and crash the search
      filter_values[5] = paste("'", filter_values[5], "'", sep="") 
      #this changes the boolen value to its proper form for sql query
      filter_booleans[5] = ifelse(input$filter_sym_4 == "equal_cat", "=", "!=")
    }
    filter_strings <- paste(filter_strings, " AND ", filter_variables[5], filter_booleans[5], filter_values[5], sep="")
  }
  
  #combine all filter statements to make the sql output
  string_to_output <- paste("WHERE ", first_filter, filter_strings, sep="" )
}
#this output creates the string output for the limit query
#sets the max amount of rows shown in the query
limit_for_query <- function(limit_value){
  string_to_output <- paste("LIMIT", limit_value)
}

#this function assembles the sql query to print out line by line for the user to view
assembleQuery_for_print <- function(select, filter, limit){
  #write lines here allows us to return he text of the query for the user in case they are interested
  #it was alot of hard work for me to figure out how to do this stuff so I'm interested in seeing my own hard work
  
  #the select variables are added
  assembleQuery <- c(select, filter)
  #if these checkmarks are turned on then the corresponding sql query is added to the final result
  #if(input$turn_filter_on){assembleQuery <- c(assembleQuery, filter)}
  if(input$turn_limit_on){assembleQuery<-c(assembleQuery, limit)}
  #stores the sql querey in a easy print format for the user
  query_string <- writeLines(assembleQuery)
}

#this assembles the query in a form that can be processed by dbGetQuery (its a string that is all one line)
assembleQuery <-function(select, filter, limit){
  #writelines breaks this.Can use it to display the data but
  #that can't be put into the dbGetQuery because it returns null and fucks with my program.
  
  #the select variables are added
  assembleQuery <- paste(select, filter)
  #if these checkmarks are turned on then the corresponding sql query is added to the final result
  #the elses declaring the assemble equal to itself is necessary.  I don't remember why. But if delete them it break.
  #Returns this error: unable to find an inherited method for function 'dbGetQuery' for signature '"SQLiteConnection", "NULL"'
  #if(input$turn_filter_on){assembleQuery <- paste(assembleQuery, filter)}else{assembleQuery <- assembleQuery}
  if(input$turn_limit_on){assembleQuery <- paste(assembleQuery, limit)}else{assembleQuery <- assembleQuery}
  
}
#************************************************************************


#updates the selectInput with the table names of the loaded sqlite database
observeEvent(input$Button_load_database, {
  updateSelectInput(session,
                    "query_db_table",
                    choices = dbListTables(my_db()))
  
  
})
# observeEvent(input$Button_load_database, {
#   updateSelectInput(session,
#                     "database_select_tables",
#                     choices = dbListTables(my_db()))
# })
#Updates the choice values of pickerinput with the column names of the selected table
observeEvent(input$query_db_table, {
  req(input$query_db_table)
  updatePickerInput(session,
                    "query_db_table_columns",
                    choices = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$query_db_table))))
})

#this triggers when button is pressed.  In runs the SQL Query and outputs text and table outputs
#I had to place it in a button.  For some reason having sqlQuery on its own seems to slow the program to a ridicolous level. Like so fucking slow
#so while I would like the user to be able to see their query in real time it just doesn't seem to be a real possibilit
#however after the button is pressed, all changes to inputs will be seen in query real time  Not sure why that doesn't slow.
observeEvent(input$Send_Query, {
  #performs query and stores the result in this variable
  sqlQuery <- reactive({
    select <- select_data_for_query(input$query_db_table, input$query_db_table_columns)
    
    filter_vars <- c("patient_num", input$filter_var, input$filter_var_2, input$filter_var_3, input$filter_var_4)
    filter_booleans <- c("=", input$filter_sym, input$filter_sym_2, input$filter_sym_3, input$filter_sym_4)
    filter_values <- c(input$filter_value, input$filter_num, input$filter_num_2, input$filter_num_3, input$filter_num_4)
    filter <- filters_for_query(filter_vars, filter_booleans, filter_values)
    print(filter_vars)
    print(filter_booleans)
    print(filter_values)
    limit <- limit_for_query(input$query_limit_amount)
    query <- assembleQuery(select, filter, limit)
    dbGetQuery(my_db(), query)
  })
  
  #outputs query to text output
  output$view_query <- renderPrint({sqlQuery()})
  
  #outputs query to table output (RHandsontable, DT datatable failed to load data for some reason)
  output$output_rhandsometable <- renderRHandsontable({
    rhandsontable(sqlQuery(), readOnly=TRUE, contextMenu = FALSE)
  })
})

#prints the sql query for the user to see.  Since this doesn't ping the database It doesn't slow it
output$view_sql_query <- renderPrint({
  select <- select_data_for_query(input$query_db_table, input$query_db_table_columns)
  
  filter_vars <- c("patient_num", input$filter_var, input$filter_var_2, input$filter_var_3, input$filter_var_4)
  filter_operators <- c("=", input$filter_sym, input$filter_sym_2, input$filter_sym_3, input$filter_sym_4)
  filter_values <- c(input$filter_value, input$filter_num, input$filter_num_2, input$filter_num_3, input$filter_num_4)
  filter <- filters_for_query(filter_vars, filter_operators, filter_values)
  
  limit <- limit_for_query(input$query_limit_amount)
  assembleQuery_for_print(select, filter, limit)
})
#   #__________________________________________________________________________
# 
#   #Filter Tab of Tabbox
# 
#   #This controls all the shinyjs of the filter tabbox tab as well has populating
#   #choices and other such important things
# 
#   #__________________________________________________________________________

#Shows filters in a reactive way using shinyjs depending on the selection of the filter number scrollbar
observeEvent(input$FILTER_NUMBER_OPTIONS, {
  if(input$FILTER_NUMBER_OPTIONS=="Four"){
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")}
  else if(input$FILTER_NUMBER_OPTIONS=="Three"){
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::hide("filter_div_4")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="Two"){
    shinyjs::show("filter_div_2")
    shinyjs::hide("filter_div_3")
    shinyjs::hide("filter_div_4")
  }
  else{
    shinyjs::hide("filter_div_2")
    shinyjs::hide("filter_div_3")
    shinyjs::hide("filter_div_4")
  }
})

#updates the filter options with values from sqlDB
observeEvent(input$query_db_table, {
  req(input$query_db_table)
  
  #runs query to get choices
  options <- colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$query_db_table)))
  
  #updates the filter variables with the options variable above
  updateSelectInput(session,
                    "filter_var",
                    choices = options)
  updateSelectInput(session,
                    "filter_var_2",
                    choices = options)
  updateSelectInput(session,
                    "filter_var_3",
                    choices = options)
  updateSelectInput(session,
                    "filter_var_4",
                    choices = options)
})