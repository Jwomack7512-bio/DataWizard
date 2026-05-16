
############################################################################################################
############################################################################################################
############################################################################################################
############################################################################################################
#**********************************************************************************************************

#TABITEM: TableOne - Table Statistics
# TABLEONE000

#**********************************************************************************************************
############################################################################################################
############################################################################################################
############################################################################################################
############################################################################################################

#changes the picker in UI to have select options for all column names to allow user to select which categorical variables there are
observeEvent(input$main_column_select, {
  updatePickerInput(session, "TABLEONE_CHOOSE_CATEGORICAL2", choices = input$main_column_select, selected=NULL)
})

#updates selectInput to df_to_use() options so user can select a strata variable if desired
observeEvent(input$TABLEONE_CHOOSE_CATEGORICAL2, {
  updatePickerInput(session, "TABLEONE_CHOOSE_STRATA2", choices = input$TABLEONE_CHOOSE_CATEGORICAL2, selected=NULL)
})

observeEvent(input$TABLEONE_CHOOSE_CATEGORICAL2, {
  updatePickerInput(session,
                    "TABLEONE_CHOOSE_NONNORMAL2",
                    #this removes all the categorical values from the total list and only displays the continuous ones
                    choices = c(setdiff(input$TABLEONE_CHOOSE_CATEGORICAL2, input$main_column_select), setdiff(input$main_column_select, input$TABLEONE_CHOOSE_CATEGORICAL2)),
                    selected=NULL)
})

#output$tableone_data_output_continous2 <- renderDataTable({
output$tableone_data_output_continous2 <- renderTable({
  catigorical_variables <- input$TABLEONE_CHOOSE_CATEGORICAL2
  
  #stores strata variable from user select input
  strata_variable <- input$TABLEONE_CHOOSE_STRATA2
  nonnormal_variables <- input$TABLEONE_CHOOSE_NONNORMAL2
  
  # 
  # if(input$TABLEONE_ACTIVATE_STRATA)
  # {
  #   tableone_output <- CreateTableOne(data = df_to_use(), factorVars = catigorical_variables, strata=strata_variable)
  # }
  # else
  # {
  #   tableone_output <- CreateTableOne(data=df_to_use(), factorVars = catigorical_variables)
  # }
  # 
  # DT::datatable(round(as.data.frame.list(tableone_output$ContTable), 2)
  #               ,colnames=c("n", "miss", "% miss", "mean", "sd", "median", "25%", "75%", "min", "max", "skew", "kurt")
  #               ,filter="none"
  #               ,options=list(
  #                 dom = 't'
  #                 ,scroller = TRUE
  #                 ,scrollX = TRUE
  #                 #,scrollY = "500px"
  #                 ,columnDefs = list(list(className='dt-center'
  #                                         ,targets = "_all"))))
  
 vtable::st(df_to_use()
           ,out="return"
           ,group = ifelse(input$TABLEONE_ACTIVATE_STRATA2, input$TABLEONE_CHOOSE_STRATA2, NA)
           )
 
  

})
