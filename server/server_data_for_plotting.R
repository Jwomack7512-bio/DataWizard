#this script will hold all the servers that contorl the right side bar options.
#specifically it will load options and choose which of the data values are being used.  
#additionally it will control the overall main data for plotting

#choose which value is currently being used. 

####Single table from loaded database###########################################
#observe data being loaded, change to this data
observeEvent(input$Button_load_database, {
  updatePickerInput(session,
                    "main_datatable_to_use",
                    selected = "uploaded")
  

  updatePickerInput(session,
                    "table_from_uploaded_to_use",
                    choices = dbListTables(my_db()))
})

observeEvent(input$main_datatable_to_use, {
  req(input$main_datatable_to_use=="uploaded")
 # rv$single_upload_column_names_changed_flag = TRUE
  updatePickerInput(session,
                    "main_column_select",
                    choices = c()
  )
  
  # updatePickerInput(session,
  #                   "main_column_select",
  #                   choices = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$table_from_uploaded_to_use)))
  #                  )
})

observeEvent(input$table_from_uploaded_to_use, {
  rv$single_upload_table_name_changed = TRUE
  updatePickerInput(session,
                    "main_column_select" 
                    ,choices = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$table_from_uploaded_to_use)))
                    ,selected = colnames(dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$table_from_uploaded_to_use)))
                    )
})


####Joined table from loaded database###########################################
#observe join data button pressed, change to this data
observeEvent(input$Join_Send_Query, {
  updatePickerInput(session,
                    "main_datatable_to_use",
                    selected="joined")
})

observeEvent(input$main_datatable_to_use, {
  req(input$main_datatable_to_use=="joined")
  updatePickerInput(session,
                    "main_column_select",
                    choices = colnames(sqlQuery_join()),
                    selected = colnames(sqlQuery_join()))
})

#observe the joined data for select data
# observeEvent(input$join_select_choices, {
#   updatePickerInput(session,
#                     "main_column_select",
#                     choices = input$join_select_choices,
#                     selected = input$join_select_choices)
# })

######Multi Joined Table for different dbs######################################
#observe multi data button being pressed, change to this data
observeEvent(input$JoinMulti_Send_Query, {
  updatePickerInput(session,
                    "main_datatable_to_use",
                    selected="multiJoin")
})

################## Selecteding df to use for plotting ##########################

df_join <- reactive({
  
  if(input$db_or_dt == "Load Data Table")
  {
    req(input$datatable_in)
    if(endsWith(input$datatable_in$datapath, ".csv")) #csv file
    {
      read.csv(file=input$datatable_in$datapath
               ,header = !input$main_option_first_row_not_header
               ,skip = input$main_option_skip_rows)
    } 
    else if(endsWith(input$datatable_in$datapath, ".txt")) #text file
    {
      read.table(input$datatable_in$datapath
                 ,header = !input$main_option_first_row_not_header
                 ,skip = input$main_option_skip_rows)
    }
    else if(endsWith(input$datatable_in$datapath, ".xls")) #old excel
    {
      as.data.frame(read_excel(path=input$datatable_in$datapath
                               ,col_names = !input$main_option_first_row_not_header
                               ,skip = input$main_option_skip_rows))
    } 
    else if(endsWith(input$datatable_in$datapath, ".xlsx")) #new excel
    {
      as.data.frame(read_excel(input$datatable_in$datapath
                               ,col_names = !input$main_option_first_row_not_header
                               ,skip = input$main_option_skip_rows))
    }
    else if(endsWith(input$datatable_in$datapath, ".sav"))
    {
      read_sav(input$datatable_in$datapath)
    }
    else if(endsWith(input$datatable_in$datapath, ".sas7bdat"))
    {
      read_sas(data_file = input$datatable_in$datapath
               ,skip = input$main_option_skip_rows)
    }
    else if(endsWith(input$datatable_in$datapath, "xpt"))
    {
      read_xpt(file = input$datatable_in$datapath
               ,skip = input$main_option_skip_rows)
    }
  }
  else if(input$db_or_dt == "Connect Database")
  {
    #set up dataframe if user wants to use a table from the original uploaded database
    if(input$main_datatable_to_use=="uploaded")
    {
      df_out <- dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$table_from_uploaded_to_use))
    }
    else if(input$main_datatable_to_use=='joined')
    {
      df_out <- sqlQuery_join()
    }  
  }
  
})

#observe({colnames(df_join())})

observeEvent(input$datatable_in, {
  updatePickerInput(session,
                    "main_column_select",
                    choices = colnames(df_join()),
                    selected = colnames(df_join()))
})


