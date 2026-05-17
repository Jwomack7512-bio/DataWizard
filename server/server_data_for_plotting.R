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

  # If a table was explicitly sent from the Load Database tab, use it directly.
  # This bypasses both the file upload path and the db_or_dt toggle.
  if (!is.null(rv$db_sent_df)) return(rv$db_sent_df)

  if(input$db_or_dt == "Load Data Table")
  {
    req(input$datatable_in)

    ext <- tolower(tools::file_ext(input$datatable_in$datapath))

    na_strings <- trimws(strsplit(input$main_option_na_strings, ",")[[1]])
    if (length(na_strings) == 0 || all(na_strings == "")) na_strings <- "NA"

    tryCatch({
      if (ext == "csv")
      {
        read.csv(file        = input$datatable_in$datapath,
                 header      = !input$main_option_first_row_not_header,
                 skip        = input$main_option_skip_rows,
                 sep         = input$main_option_separator,
                 fileEncoding = input$main_option_encoding,
                 na.strings  = na_strings)
      }
      else if (ext == "txt")
      {
        read.table(input$datatable_in$datapath,
                   header      = !input$main_option_first_row_not_header,
                   skip        = input$main_option_skip_rows,
                   sep         = input$main_option_separator,
                   fileEncoding = input$main_option_encoding,
                   na.strings  = na_strings)
      }
      else if (ext == "xls")
      {
        as.data.frame(read_excel(path      = input$datatable_in$datapath,
                                 col_names = !input$main_option_first_row_not_header,
                                 skip      = input$main_option_skip_rows))
      }
      else if (ext == "xlsx")
      {
        as.data.frame(read_excel(input$datatable_in$datapath,
                                 col_names = !input$main_option_first_row_not_header,
                                 skip      = input$main_option_skip_rows))
      }
      else if (ext == "sav")
      {
        as.data.frame(read_sav(input$datatable_in$datapath))
      }
      else if (ext == "sas7bdat")
      {
        as.data.frame(read_sas(data_file = input$datatable_in$datapath,
                               skip      = input$main_option_skip_rows))
      }
      else if (ext == "xpt")
      {
        as.data.frame(read_xpt(file = input$datatable_in$datapath,
                               skip = input$main_option_skip_rows))
      }
      else
      {
        showNotification(paste0("Unsupported file type: .", ext,
                                ". Supported: csv, txt, xls, xlsx, sav, sas7bdat, xpt"),
                         type = "error", duration = 10)
        NULL
      }
    }, error = function(e) {
      showNotification(paste("Import error:", conditionMessage(e)),
                       type = "error", duration = 10)
      NULL
    })
  }
  else if(input$db_or_dt == "Connect Database")
  {
    if(input$main_datatable_to_use=="uploaded")
    {
      df_out <- dbGetQuery(my_db(), sprintf("SELECT * FROM %s", input$table_from_uploaded_to_use))
    }
    else if(input$main_datatable_to_use=='joined')
    {
      df_out <- sqlQuery_join()
    }
    df_out
  }

})

#observe({colnames(df_join())})

observeEvent(input$datatable_in, {
  updatePickerInput(session,
                    "main_column_select",
                    choices = colnames(df_join()),
                    selected = colnames(df_join()))
})


