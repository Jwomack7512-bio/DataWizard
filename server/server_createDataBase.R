#__________________________________________________________________________

#CREATE000 - Create Data Tab

#This tab is meant to allow the user to select a directory containing a list
#of ".csv" files that will be added together to make a sql database that
#can be used in the future

#__________________________________________________________________________

#****************************FUNCTIONS***********************************

#this function is used to created the sql database from from values in a multi.js
createSQL_database <- function(){
  #find_path_from_name()
  #creates database filename from userinput and ending value
  my_db_file <- paste0(input$create_database_name, ".sqlite")
  db <- DBI::dbConnect(RSQLite::SQLite(), my_db_file)
  #this for loop selects each csv in the multi, adds a path to it, and then adds it to sqlite with its path
  for (index in seq(1,length(input$database_tables))) {
    #creates full string path to ".csv file"
    #csv_file = paste0(path(), "/", input$database_tables[index])
    csv_file_name = input$database_tables[index]
    print("FILE NAME FOUND")
    csv_file = find_path_from_name(csv_file_name)
    #creates the name of the table by taking name of table and removing .csv.  This will be the name of it in the sql db
    tbl_name = substring(input$database_tables[index], 1, nchar(input$database_tables[index]) - 4)
    #adds csv file to database with table name calculated above
    dbWriteTable(db, tbl_name, csv_file, row.names = FALSE, header = TRUE)
    #read.csv.sql(csv_file, sql=sprintf("CREATE TABLE %s AS SELECT * FROM file", tbl_name, dbname=my_db_file))
    # csv_to_sqlite(csv_file, 
    #               my_db_file =my_db_file, 
    #               tbl_name)
    
    # return(my_db_file)
  }
  dbDisconnect(db)
}

coonect_to_created_database <- function(){
  #find_path_from_name()
  #creates database filename from userinput and ending value
  my_db_file <- paste0(input$create_database_name, ".sqlite")
  db <- DBI::dbConnect(RSQLite::SQLite(), my_db_file)
  #this for loop selects each csv in the multi, adds a path to it, and then adds it to sqlite with its path
  for (index in seq(1,length(input$database_tables))) {
    #creates full string path to ".csv file"
    #csv_file = paste0(path(), "/", input$database_tables[index])
    csv_file_name = input$database_tables[index]
    print("FILE NAME FOUND")
    csv_file = find_path_from_name(csv_file_name)
    #creates the name of the table by taking name of table and removing .csv.  This will be the name of it in the sql db
    tbl_name = substring(input$database_tables[index], 1, nchar(input$database_tables[index]) - 4)
    #adds csv file to database with table name calculated above
    dbWriteTable(db, tbl_name, csv_file, row.names = FALSE, header = TRUE)
    #read.csv.sql(csv_file, sql=sprintf("CREATE TABLE %s AS SELECT * FROM file", tbl_name, dbname=my_db_file))
    # csv_to_sqlite(csv_file, 
    #               my_db_file =my_db_file, 
    #               tbl_name)
    
    # return(my_db_file)
  }
  dbDisconnect(db)
}

find_path_from_name <- function(selected_name){
  for (i in seq(1, nrow(input$fileIn))) {
    if (input$fileIn$name[i] == selected_name) {
      data_path = input$fileIn$datapath[i]
      break
    }
  }
  return(data_path)
  
}
#************************************************************************

# allows user to select a directory
# I choose to run all data searching from the working directory as allowing the user to choose from C drive cause permission warningss

output$files = renderPrint({
  input$mydata
})

rv <- reactiveValues(
  createDb_pressed_last            = FALSE,  # tracks which db path was last used
  mutate_flag                      = FALSE,
  single_upload_table_name_changed = FALSE,
  db_sent_df                       = NULL,   # full table sent from Load Database tab
  db_sent_name                     = NULL,   # table name, shown in Data Processing banner
  active_dp_panel                  = NULL,   # which DP toolbar panel is currently visible
  active_scatter_panel             = NULL,
  active_histogram_panel           = NULL,
  active_boxplot_panel             = NULL,
  active_violin_panel              = NULL,
  active_line_panel                = NULL,
  active_bar_panel                 = NULL,
  # Gallery + session
  gallery                          = list(), # list of gallery_entry objects
  gallery_active_id                = NULL,
  pending_session_path             = NULL,
  pending_scatter_strata_restore   = NULL,
  pending_boxplot_strata_restore   = NULL,
  pending_violin_strata_restore    = NULL,
  pending_histogram_strata_restore = NULL,
  pending_bar_strata_restore       = NULL,
  # Statistical Testing hub — pipeline + per-test panel toggles
  analyses                         = list(), # ordered list of pipeline entries
  pipeline_run_counter             = 0L,     # incremented by Run All to force re-render
  active_ttest_panel               = NULL,
  active_chisq_panel               = NULL,
  active_wilcox_panel              = NULL,
  active_kruskal_panel             = NULL,
  active_anova_panel               = NULL,
  active_anova2_panel              = NULL,
  active_corr_panel                = NULL,
  active_variance_panel            = NULL,
  active_descriptive_panel         = NULL,
  anova_interaction_terms          = character(0), # replaces global values_to_multiply_anova
  anova2_interaction_terms         = character(0)
)


#adds choosen directory to var
shinyDirChoose(input, 'dir', roots = c('wd' = '.'))
dir <- reactive(input$dir)
#prints the chosen directory for the user to view
output$dir <- renderText(as.character(dir()))

# This concats a path string to be used in later calculations to form the table
#I honestly don't remember how it works but it does so yeah.
path <- reactive({
  print(as.character(dir()))
  # gets current working directory
  home <- getwd()
  # # adds chosen directory path to home path creating full path string
  cat("Path is: ", home, "/", unlist(dir()$path[-1]), sep="")
  #print(parseDirPath(input$dir))
  file.path(home, unlist(dir()$path[-1]), collapse = .Platform$file.sep)
  # return(print(parseDirPath(input$dir)))
})

# prints a message for user. Once Dir chosen it displays the directory path
output$files2 <- renderText(
  if(as.character(dir())=="0"){out <- "Select Directory with .csv files for Database"}
  # else{list.files(path=path(), pattern="*.csv$")}
  else{path()}

)

#generates multi.js using the csv files in path as choices. This needs to be generated as the path is not known before hand
#and multi.js has trouble functioning with an update value function
# output$csv_files_out <- renderUI({
#   req(input$mydata)
#   multiInput(
#     inputId = "database_tables", label = "Select .csv files to add to sql database",
#     #choices = list.files(path=path(), pattern="*.csv$"),
#     choices = input$fileIn$name,
#     width = "475px"
#   )
# })

observeEvent(input$fileIn, {
  updateMultiInput(session,
                   "database_tables",
                   #removes choice in anova_SELECT_D from inputs (basically removes the dependent var)
                   choices = input$fileIn$name,
                   selected=NULL)
})

#disables button if no databases are in the selected multi table
observe({
  if(is.null(input$database_tables) || input$database_tables == ""){
    disable("create_database_button")
  }
  else{
    enable("create_database_button")
  }
})

#when button is pressed, sql db is created using function
observeEvent(input$create_database_button, {
  createSQL_database()
  rv$createDb_pressed_last = TRUE
})

# output$download_database <- downloadHandler(
#   filename = function() {
#     paste(input$create_database_name, ".sqlite", sep = "")
#   },
#   content = function(my_db) {
#     my_db_file <- paste0(input$create_database_name, ".sqlite")
#     db <- DBI::dbConnect(RSQLite::SQLite(), my_db_file)
#     
#   }
# )
output$download_database <- downloadHandler(
  filename = function(){
    paste(input$create_database_name, ".sqlite", sep = "")
  },
  content = function(con){
    my_db_file <- paste0(input$create_database_name, ".sqlite")
    file.copy(my_db_file, con)
  })

#Sends Javescript message to user when table is finished being created
observeEvent(input$create_database_button, {
  session$sendCustomMessage(type = 'testmessage',
                            message = 'Data Table Creation Finished')
})
