
#__________________________________________________________________________

# MVIEW000 - MultiView Tab

#This tab allows the option for the user to view multiple tables at once

#__________________________________________________________________________


#updates the selectInput with the table names of the loaded sqlite database
observeEvent(input$Button_load_database, {
  updatePickerInput(session,
                    "multiView_selectTables",
                    choices = dbListTables(my_db()))
})

data_tables <- reactive({
  req(input$multiView_selectTables)
  output <- input$multiView_selectTables
})

tableize <- function(db_table_names, pat_id){
  tables <- list() #generate blank list
  for(x in db_table_names){
    tabledata <- dbGetQuery(my_db(), sprintf("SELECT * FROM %s WHERE patient_num=%s", x, pat_id)) #load table from database
    tables[[as.character(x)]] <-
      print(xtable(tabledata, caption=paste("Variable:", x)),
            type="html", include.rownames = FALSE,
            #html.table.attributes='class="data table table-bordered table-condensed"',
            border=1,
            caption.placement="top")
  }
  return(lapply(tables,paste))
}

output$multiview_tables <- renderUI({
  req(input$multiView_selectTables)
  
  out <- unlist(tableize(input$multiView_selectTables, input$multiView_patient_ID))
  return(div(style="overflow-x:scroll",HTML(out),class="shiny-html-output"))
})

for (i in seq_len(3)) {
  
  id <- paste0("dt", i)
  output$id <- DT::renderDataTable(dbGetQuery(my_db(), sprintf("SELECT * FROM %s LIMIT 10", data_tables()[i])))
  
  #print(i)
  
}



