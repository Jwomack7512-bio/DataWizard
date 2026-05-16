#__________________________________________________________________________

# MULTIJ000 - multiJoin Tab

#This tab allows the option for the user to join multiple tables for a query
#which is kind of the point of this application I suppose

#__________________________________________________________________________



#**********LOAD NEW DB TAB**********#

#allows user to choose file for datatbase starting in working directory.  Filetypes allows only folders and .sqlite files to be seen
#shinyFileChoose(input,'find_database_location', roots=root, session=session, filetypes=c('', 'sqlite'))
#volumes <- c('wd'='.', Home = fs::path_home(),  "R Installation" = R.home(), getVolumes()())


shinyFileChoose(input,"find_database_location_joinMulti", roots = volumes, session = session)

#stores the location of the choosen databse
db_loc_2 <- reactive({
  input$find_database_location_joinMulti})

output$database_name_location_output_joinMulti <- renderText({
  path = parseFilePaths(volumes, input$find_database_location_joinMulti)$datapath
  if(rlang::is_empty(path)){"Please Select a Database file to load (.sqlite, .db)"}
  else{path}
})

#creates the database file to be used throughout this app
my_db_2 <- reactive({
  db = parseFilePaths(volumes, input$find_database_location_joinMulti)$datapath
  t <- DBI::dbConnect(RSQLite::SQLite(), db)
})

db2_name <- reactive({
  req(input$Button_load_database_joinMulti)
  db = parseFilePaths(volumes, input$find_database_location_joinMulti)$name
  return(db)
})

observeEvent(input$Button_load_database_joinMulti, {
  updateSelectInput(session,
                    "joinMulti_select_4_table_view",
                    choices = dbListTables(my_db_2()))
  session$sendCustomMessage(type = 'testmessage',
                            message = "Database Loaded")
})

#create list of table names from two databases to be used as a choice input 
tables_from_all_Dbs <- reactive({
  req(input$Button_load_database_joinMulti) #require both buttons to load databases be pressed
  
  list_of_tables <- vector(mode="list", length=2) #create output to hold all tables from the 2 datatbases
  db1_columns <- dbListTables(my_db()) #get table names from first database
  db2_columns <- dbListTables(my_db_2()) #get table names from second database
  
  db1_name <- db_name()
  db2_name <- db2_name()
  list_of_tables[[1]] <- db1_columns #store table names to list for db1
  list_of_tables[[2]] <- db2_columns #store table names to list for db2
  names(list_of_tables) <- c(db1_name, db2_name)
  #list_of_tables <- list(db1_name=db1_columns, "Db2"=db2_columns)
  return(list_of_tables)
})

observeEvent(input$Button_load_database_joinMulti, {
  db = db_name()
  db_2 = db2_name()
  
  updatePickerInput(session,
                    "joinMulti_select_db",
                    choices = c(db, db_2))
})

#updates pickerinput with values from both tables
observeEvent(input$joinMulti_first_table, {
  req(input$Button_load_database_joinMulti) #require both buttons to load databases be pressed
  
  list_of_tables <- vector(mode="list", length=2) #create output to hold all tables from the 2 datatbases
  db1_columns <- dbListTables(my_db()) #get table names from first database
  db2_columns <- dbListTables(my_db_2()) #get table names from second database
  first_table = input$joinMulti_first_table
  
  user_selected_table <- input$joinMulti_select_db #store db the user wants to var
  if(length(db1_columns)>2 & length(db2_columns>2)){
    if(user_selected_table==db_name()){ #if db1 is selected
      db1_columns <- db1_columns[!db1_columns %in% first_table]
    }else{ #if db2 is selected
      db2_columns <- db2_columns[!db2_columns %in% first_table]
    }
  }
  
  db1_name <- db_name()
  db2_name <- db2_name()
  list_of_tables[[1]] <- db1_columns #store table names to list for db1
  list_of_tables[[2]] <- db2_columns #store table names to list for db2
  names(list_of_tables) <- c(db1_name, db2_name)
  updatePickerInput(session,
                    "joinMulti_select_vars_to_join",
                    choices = list_of_tables)
})

#test print to see values selected for both tables
observe({
  req(input$joinMulti_first_table) #require both buttons to load databases be pressed
  
  # list_of_tables <- vector(mode="list", length=2) #create output to hold all tables from the 2 datatbases
  # db1_columns <- dbListTables(my_db()) #get table names from first database
  # db2_columns <- dbListTables(my_db_2()) #get table names from second database
  # print(db1_columns)
  # print(db2_columns)
  # first_table = input$joinMulti_first_table
  # 
  # user_selected_table <- input$joinMulti_select_db #store db the user wants to var
  # if(user_selected_table==db_name()){ #if db1 is selected
  #   db1_columns <- db1_columns[!db1_columns %in% first_table]
  # }else{ #if db2 is selected
  #   db2_columns <- db2_columns[!db2_columns %in% first_table]
  # }
  # print("AFter Removing")
  # print(db1_columns)
  # print(db2_columns)
  # db1_name <- db_name()
  # db2_name <- db2_name()
  # list_of_tables[[1]] <- db1_columns #store table names to list for db1
  # list_of_tables[[2]] <- db2_columns #store table names to list for db2
  # names(list_of_tables) <- c(db1_name, db2_name)
  # print(list_of_tables)
  print(input$joinMulti_select_vars_to_join)
})

#updates selectInput with tables in db once db is selected
observeEvent(input$joinMulti_select_db, {
  user_selected_table <- input$joinMulti_select_db #store db the user wants to var
  if(user_selected_table==db_name()){ #if db1 is selected
    starting_table_choices = dbListTables(my_db()) #store tables from db1 to var
  }else{ #if db2 is selected
    starting_table_choices = dbListTables(my_db_2()) #store tables from db2 to var
  }
  
  #update select input to select starting table
  updateSelectInput(session,
                    "joinMulti_first_table",
                    choices = starting_table_choices)
})

observeEvent(input$joinMulti_select_db, {
  
  #update select input to select starting table
  updatePickerInput(session,
                    "joinMulti_table1_joinChoices",
                    choices = dbListTables(my_db()))
  
  updatePickerInput(session,
                    "joinMulti_table2_joinChoices",
                    choices = dbListTables(my_db_2()))
})

#loads tables in db2 so user can see them if they decide to do so.
output$load_db_rhandsometable_joinMulti <- renderRHandsontable({
  req(input$joinMulti_select_4_table_view)
  rhandsontable(dbGetQuery(my_db_2(), sprintf("SELECT * FROM %s LIMIT 10", input$joinMulti_select_4_table_view)),
                readOnly=TRUE,
                contextMenu = FALSE)
})

#performs query for join when button is pressed, storing the result 
sqlQuery_Multijoin <- eventReactive(input$JoinMulti_Send_Query, {
  
  #This observe just prints statements to the console 
  observe({
    print("test")
    # print(paste0("finalVec",finalVector))
    # print(paste0("tableOut", tableOut))
  })

  user_selected_table <- input$joinMulti_select_db #store db the user wants to var
  if(user_selected_table==db_name()){ #if db1 is selected
    main_table = tbl(my_db(), input$joinMulti_first_table) #set main table for join
    vectorOfTablesDb1 <- sql_tables_to_list(my_db(), input$joinMulti_table1_joinChoices) #creates vector of list of tables to join
    vectorOfTablesDb2 <- sql_tables_to_list(my_db_2(), input$joinMulti_table2_joinChoices) #creates vector of list of tables to join
    finalVector <- c(vectorOfTablesDb1, vectorOfTablesDb2)
    tableOut <- my_join_data(input$joinMulti_type_of_join, main_table, finalVector) #join tables

  }else{ #if db2 is selected
    main_table = tbl(my_db_2(), input$joinMulti_first_table) #set main table for join
    vectorOfTablesDb1 <- sql_tables_to_list(my_db_2(), input$joinMulti_table1_joinChoices) #creates vector of list of tables to join
    vectorOfTablesDb2 <- sql_tables_to_list(my_db(), input$joinMulti_table2_joinChoices) #creates vector of list of tables to join
    finalVector <- c(vectorOfTablesDb1, vectorOfTablesDb2)
    tableOut <- my_join_data(input$joinMulti_type_of_join, main_table, finalVector) #join tables
  }



  #tableOut <- tableOut %>% select(input$join_select_choices) %>% collect() #select values to view in output table, collect needed to finalize
  return(tableOut)
}) 

#outputs query to table output 
output$joinMulti_output_rhandsometable <- renderRHandsontable({
  rhandsontable(sqlQuery_Multijoin(), readOnly=TRUE, contextMenu = FALSE)
})
