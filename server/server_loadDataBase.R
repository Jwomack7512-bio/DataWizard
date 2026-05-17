#__________________________________________________________________________

# LOAD_DB000 - Load Database Tab

#This tab allows the user to load an '.sqlite' file that will be used in the
#query tab. It also currently allows the user to view the data in the DBs. 

#__________________________________________________________________________  
#   


#stores working directory in variable
#root = c(wd=".")

#allows user to choose file for datatbase starting in working directory.  Filetypes allows only folders and .sqlite files to be seen
#shinyFileChoose(input,'find_database_location', roots=root, session=session, filetypes=c('', 'sqlite'))
volumes <- c('wd'='.', Home = fs::path_home(),  "R Installation" = R.home(), getVolumes()())
shinyFileChoose(input,"find_database_location_server", roots = volumes, session = session)
#stores the location of the choosen databse
db_loc <- reactive({
  input$find_database_location_server})

output$database_name_location_output <- renderText({
  path = parseFilePaths(volumes, input$find_database_location_server)$datapath
  if(rlang::is_empty(path)){"No file selected"}
  else{path}
})


my_db <- reactive({
  if(input$from_server_or_not == "Local"){
    db = input$find_database_location$datapath
    t <- DBI::dbConnect(RSQLite::SQLite(), db)
  }
  else if(input$from_server_or_not == "Server"){
    db = parseFilePaths(volumes, input$find_database_location_server)$datapath
    t <- DBI::dbConnect(RSQLite::SQLite(), db)
  }
})


observeEvent(input$Button_load_database, {
  updateSelectInput(session,
                    "database_select_tables",
                    choices = dbListTables(my_db()))
  
  rv$createDb_pressed_last = FALSE
})

# observeEvent(input$Button_load_database_server, {
#   updateSelectInput(session,
#                     "database_select_tables",
#                     choices = dbListTables(my_db()))
# })

#generates a table that can be viewed.  This will display one table of the database at the time for the uer
new_table <- reactive({
  req(input$database_select_tables)
  tbl(my_db(), input$database_select_tables)
  
})
# 
# #prints the head view of the database selected column
output$head_view_of_tbl <- renderPrint({
  req(input$database_select_tables)
  #sprintf is used to substituion the sting value of the input in
  dbGetQuery(my_db(), sprintf("SELECT * FROM %s LIMIT 10", input$database_select_tables))
})
# 
output$load_db_rhandsometable <- renderRHandsontable({
  req(input$Button_load_database)
  rhandsontable(dbGetQuery(my_db(), sprintf("SELECT * FROM %s LIMIT 10", input$database_select_tables)),
                readOnly=TRUE,
                contextMenu = FALSE)
})

# Send the selected table to the Data Processing tab
observeEvent(input$load_db_send_to_processing, {
  req(input$database_select_tables)

  full_table <- dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$database_select_tables))

  rv$db_sent_df   <- full_table
  rv$db_sent_name <- input$database_select_tables

  # Reset processing state so the new table starts fresh
  rv$mutate_flag <- FALSE
  v$df_final     <- NULL

  # Pre-populate the column picker with all columns selected
  updatePickerInput(session,
                    "main_column_select",
                    choices  = colnames(full_table),
                    selected = colnames(full_table))

  # Navigate to Data Processing tab
  updateTabItems(session, "sidebarMenu", selected = "TAB_DATAVIEW")
})
