#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

#Tab: DataView
#DATAVIEW000

#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

# ── Toolbar panel toggle logic ────────────────────────────────────────────
# Each button shows its panel, hides all others, and syncs input$tabset1
# so the server's Edit / Create Variable detection continues to work.
all_dp_panels <- c("dp_panel_data_source","dp_panel_filter","dp_panel_create_var",
                   "dp_panel_edit","dp_panel_sort","dp_panel_download")

open_dp_panel <- function(panel_id, tabset_value) {
  if (identical(rv$active_dp_panel, panel_id)) {
    # Same button clicked while panel is open — close it
    shinyjs::hide(panel_id)
    rv$active_dp_panel <- NULL
  } else {
    # Switch to new panel
    for (p in all_dp_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_dp_panel <- panel_id
    updateSelectInput(session, "tabset1", selected = tabset_value)
  }
}

observeEvent(input$tb_data_source, open_dp_panel("dp_panel_data_source", "Data Source"),
             ignoreInit = TRUE)
observeEvent(input$tb_filter,      open_dp_panel("dp_panel_filter",      "Filter"),
             ignoreInit = TRUE)
observeEvent(input$tb_create_var,  open_dp_panel("dp_panel_create_var",  "Create Variable"),
             ignoreInit = TRUE)
observeEvent(input$tb_edit,        open_dp_panel("dp_panel_edit",        "Edit"),
             ignoreInit = TRUE)
observeEvent(input$tb_sort,        open_dp_panel("dp_panel_sort",        "Sort"),
             ignoreInit = TRUE)
observeEvent(input$tb_download,    open_dp_panel("dp_panel_download",    "Download"),
             ignoreInit = TRUE)
# ─────────────────────────────────────────────────────────────────────────

#Shows filters in a reactive way using shinyjs depending on the selection of the filter number scrollbar
observeEvent(input$FILTER_NUMBER_OPTIONS, {
  if(input$FILTER_NUMBER_OPTIONS=="8")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")
    shinyjs::show("filter_div_5")
    shinyjs::show("filter_div_6")
    shinyjs::show("filter_div_7")
    shinyjs::show("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="7")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")
    shinyjs::show("filter_div_5")
    shinyjs::show("filter_div_6")
    shinyjs::show("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="6")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")
    shinyjs::show("filter_div_5")
    shinyjs::show("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="5")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")
    shinyjs::show("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="4")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::show("filter_div_4")
    shinyjs::hide("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }  
  else if(input$FILTER_NUMBER_OPTIONS=="3")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::show("filter_div_3")
    shinyjs::hide("filter_div_4")
    shinyjs::hide("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="2")
  {
    shinyjs::show("filter_div_1")
    shinyjs::show("filter_div_2")
    shinyjs::hide("filter_div_3")
    shinyjs::hide("filter_div_4")
    shinyjs::hide("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else if(input$FILTER_NUMBER_OPTIONS=="1")
  {
    shinyjs::show("filter_div_1")
    shinyjs::hide("filter_div_2")
    shinyjs::hide("filter_div_3")
    shinyjs::hide("filter_div_4")
    shinyjs::hide("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
  else
  {
    shinyjs::hide("filter_div_1")
    shinyjs::hide("filter_div_2")
    shinyjs::hide("filter_div_3")
    shinyjs::hide("filter_div_4")
    shinyjs::hide("filter_div_5")
    shinyjs::hide("filter_div_6")
    shinyjs::hide("filter_div_7")
    shinyjs::hide("filter_div_8")
  }
})

observeEvent(input$ARRANGE_NUMBER_OPTIONS, {
  if(input$ARRANGE_NUMBER_OPTIONS=="Two"){
    shinyjs::show("sort_div")
    #updateSwitchInput(session, inputId="arrange_on_2", label='Sort', value=FALSE)
  }
  else{
    #updateSwitchInput(session, inputId="arrange_on_2", label='Sort', value=FALSE)
    shinyjs::hide("sort_div")
  }
})

#updates filter variable choices based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session, 
                    "arrange1", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "arrange2", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_1",
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_2", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_3", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_4", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_5", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_6", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_7", 
                    choices = input$main_column_select)
  updateSelectInput(session, 
                    "filter_var_8", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates log(x) variable options
                    "mutate_trans_log", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates log(x+1) variable options 
                    "mutate_trans_logp1", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates sqrt(x) variable options
                    "mutate_trans_sqrt", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates axpb variable options
                    "mutate_trans_axpb", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates the input variable for Conditional Mutation tab in mutate Data tabbox
                    "conditional_mutate_var", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates the select input for conditional mutate options to select column
                    "mutate_multicondit_select_column", 
                    choices = input$main_column_select)
  updatePickerInput(session, 
                    "date1", 
                    choices = input$main_column_select)
  updatePickerInput(session, 
                    "date2", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates the select input for edit column selection
                    "data_edit_select_column", 
                    choices = input$main_column_select)
  updateSelectInput(session,                    #updates the select input for edit column selection
                    "edit_data_column_to_convert_numChar", 
                    choices = input$main_column_select)
})

#Setting a reactive value for data
v = reactiveValues(df_final = NULL)

# ── Database source banner ──────────────────────────────────────────────────
# Shown at the top of the Data Source tab when a table was sent from the
# Load Database tab. Hidden when the user uploads a file or clears manually.
output$dp_db_source_banner <- renderUI({
  req(!is.null(rv$db_sent_df))
  div(class = "dp-db-banner",
    icon("database"),
    HTML(paste0(" Using database table: <strong>", rv$db_sent_name, "</strong>")),
    actionButton(
      inputId = "dp_clear_db_source",
      label   = "Switch to File Upload",
      class   = "btn btn-xs btn-default",
      style   = "margin-left: 12px;"
    )
  )
})

# Clear db override when user explicitly switches back to file upload
observeEvent(input$dp_clear_db_source, {
  rv$db_sent_df   <- NULL
  rv$db_sent_name <- NULL
  rv$mutate_flag  <- FALSE
  v$df_final      <- NULL
})

# Clear db override when a new file is uploaded (file takes priority)
observeEvent(input$datatable_in, {
  rv$db_sent_df   <- NULL
  rv$db_sent_name <- NULL
  rv$mutate_flag  <- FALSE
  v$df_final      <- NULL
})
# ───────────────────────────────────────────────────────────────────────────

observeEvent(input$datamanagement_sendQuery, {
  updatePickerInput(session,
                    "main_column_select",
                    choices = names(df_to_use()),
                    selected=names(df_to_use()))
})

#This section changes the data to the specifics of the using with select, arrange, filter.
modified_df <- eventReactive(input$datamanagement_sendQuery, {
  
  #create filter vectors
  on_off_switches <- c(input$filter_on_1, input$filter_on_2, input$filter_on_3, input$filter_on_4,
                       input$filter_on_5, input$filter_on_6, input$filter_on_7, input$filter_on_8)
  filter_vars <- c(input$filter_var_1, input$filter_var_2, input$filter_var_3, input$filter_var_4,
                   input$filter_var_5, input$filter_var_6, input$filter_var_7, input$filter_var_8)
  filter_symbols <- c(input$filter_sym_1, input$filter_sym_2, input$filter_sym_3, input$filter_sym_4,
                      input$filter_sym_5, input$filter_sym_6, input$filter_sym_7, input$filter_sym_8)
  
  if(input$tabset1=="Edit"){
    
    if(rv$mutate_flag)
    {
      temp_df <- v$df_final
    }
    else
    {
      temp_df <- df_join()
      rv$mutate_flag <- TRUE
    }
    if(input$edit_radio_options == "val_change"){
      #rv$mutate_flag <- TRUE
      column_to_edit = input$data_edit_select_column
      value_to_change = input$data_edit_select_value
      value_to_change_to = input$data_edit_new_value
      #temp_df <- v$df_final
      
      positions <- which(temp_df[[column_to_edit]]==value_to_change)
      for(i in positions){
        temp_df[[column_to_edit]][i] <- value_to_change_to
      }
      v$df_final <- temp_df
    }
    else if(input$edit_radio_options == "num_2_char"){
      #rv$mutate_flag <- TRUE
      column_to_edit = input$edit_data_column_to_convert_numChar
      #temp_df <- v$df_final
      if(input$edit_numChar_conversion_choice == "num2char"){
        temp_df[[column_to_edit]] <- as.character(temp_df[[column_to_edit]])
      }else if(input$edit_numChar_conversion_choice == "char2num"){
        temp_df[[column_to_edit]] <- as.numeric(temp_df[[column_to_edit]])
      }else if(input$edit_numChar_conversion_choice == "str2date"){
        temp_df[[column_to_edit]] <- anydate(temp_df[[column_to_edit]])
      }
      v$df_final <- temp_df
    }
  } 
  #This controls the data if mutate tab is open
  else if(input$tabset1=="Create Variable"){
    ###########################################check for name error
    if(input$mutate_radio_options == "Transformations"){
      if(input$mutate_transformation_options == 'log'){
        colname = input$mutate_trans_log_name
      }
      else if(input$mutate_transformation_options == 'logp1'){
        colname = input$mutate_trans_logp1_name
      }
      else if(input$mutate_transformation_options == 'sqrt'){
        colname = input$mutate_trans_sqrt_name
      }
      else if(input$mutate_transformation_options == 'axpb'){
        colname = input$mutate_trans_axpb_name
      }
    }
    else if(input$mutate_radio_options == "Conditional_mutate"){
      colname = input$conditional_mutate_name
    }else if(input$mutate_radio_options == "Multiple_conditions"){
      colname = input$multiCondit_mutate_newColumnName
    }else if(input$mutate_radio_options == "Date_difference"){
      colname = input$date_difference_name
    }
    #observe({print(v$df_final)})
    #observe({print(head(rv$mutate_flag))})
    ifelse(rv$mutate_flag, current_col_names<-colnames(v$df_final), current_col_names<-colnames(df_join())) #get current names in column
    if(colname %in% current_col_names){#this stops the program from crashing when the same name is used to create a column of data
      # #message popup
      session$sendCustomMessage(type = 'testmessage',
                                message = 'Column Name already exists! Please change name and run again')
      if(rv$mutate_flag==FALSE)
      {
        observe({print("BROOM BROOM")})
        modified_df <- df_join() %>%
          dplyr::select(input$main_column_select) %>%
          #is on this chunk of code will filter the data by selected filter symbol
          {eval(parse(text=create_filter_function(on_off_switches, filter_vars, filter_symbols)))} %>%  #filter function
          #sort using arrange 1 and arrange 2 with option to sort in descending order
          {if(input$arrange_on_1){
            #if second arrange is on then it uses the second arrange and the first to make a sort function
            if(input$arrange_on_2){
              #checks if descending sort is on first arrange and off on the second
              if(input$desc1 && !input$desc2){arrange(., desc(.data[[input$arrange1]]), .data[[input$arrange2]])
              }else if(input$desc1 && input$desc2){arrange(., desc(.data[[input$arrange1]]), desc(.data[[input$arrange2]]))
              }else if(!input$desc1 && input$desc2){arrange(., .data[[input$arrange1]], desc(.data[[input$arrange2]]))
              }else{arrange(., .data[[input$arrange1]], .data[[input$arrange2]])}
            }
            #if second arrange is off and first arrange is selected in descending order
            else if(input$desc1){arrange(., desc(.data[[input$arrange1]]))
            }else{arrange(., .data[[input$arrange1]])
            }
          } else .}
        v$df_final = modified_df
        modified_df}
      else
      {
        observe({print("running this")})
        modified_df <- v$df_final %>%
          select(input$main_column_select) %>%
          {eval(parse(text=create_filter_function(on_off_switches, filter_vars, filter_symbols)))} %>%  #filter function
          #sort using arrange 1 and arrange 2 with option to sort in descending order
          {if(input$arrange_on_1){
            #if second arrange is on then it uses the second arrange and the first to make a sort function
            if(input$arrange_on_2){
              #checks if descending sort is on first arrange and off on the second
              if(input$desc1 && !input$desc2){arrange(., desc(.data[[input$arrange1]]), .data[[input$arrange2]])
              }else if(input$desc1 && input$desc2){arrange(., desc(.data[[input$arrange1]]), desc(.data[[input$arrange2]]))
              }else if(!input$desc1 && input$desc2){arrange(., .data[[input$arrange1]], desc(.data[[input$arrange2]]))
              }else{arrange(., .data[[input$arrange1]], .data[[input$arrange2]])}
            }
            #if second arrange is off and first arrange is selected in descending order
            else if(input$desc1){arrange(., desc(.data[[input$arrange1]]))
            }else{arrange(., .data[[input$arrange1]])
            }
          } else .}
        #v$df_final <- modified_df
        modified_df
      }
    }
    ########################################################
    ####Begin Data Processing##############################
    else{
      observe({print("THIS RUNS BROOM BROOM")})
      if(rv$mutate_flag==FALSE){ #if no mutation or editing has been done yet
        modified_df <- df_join() %>% #use original dataset
          select(input$main_column_select)

        if(input$mutate_radio_options == "Transformations"){
          if(input$mutate_transformation_options == 'log'){
            modified_df <- modified_df  %>%
              mutate(!!input$mutate_trans_log_name:=log10(.data[[input$mutate_trans_log]]))
          }
          else if(input$mutate_transformation_options == 'logp1'){
            if(input$logp1_custom_input==TRUE){
              modified_df <- modified_df  %>%
                mutate(!!input$mutate_trans_logp1_name:=log10(.data[[input$mutate_trans_logp1]]+as.numeric(input$logp1_custom_input_value))) 
            }else{
              modified_df <- modified_df  %>%
                mutate(!!input$mutate_trans_logp1_name:=log10(.data[[input$mutate_trans_logp1]]+1))
            }
          }
          else if(input$mutate_transformation_options == 'sqrt'){
            modified_df <- modified_df  %>%
              mutate(!!input$mutate_trans_sqrt_name:=sqrt(.data[[input$mutate_trans_sqrt]]))
          }
          else if(input$mutate_transformation_options == 'axpb'){
            modified_df <- modified_df  %>%
              mutate(!!input$mutate_trans_axpb_name:=(as.numeric(input$mutate_trans_axpb_a)*.data[[input$mutate_trans_axpb]]+as.numeric(input$mutate_trans_axpb_b)))
          }
        }
        else if(input$mutate_radio_options == "Conditional_mutate"){
          #set up three individual statements to build a conditional statement
          #variable (condition) >
          if(input$mutate_conditMut_isChar){
            # sets the variable and check var to be "var" to "'var'" so the string can be compared
            variable = paste0("'", modified_df[[input$conditional_mutate_var]], "'")
            condition = input$conditional_mutate_condition
            check_var = paste0("'", input$conditional_mutate_condition_text, "'")
          }else{
            #does a numerical comparison, converting checkvar from string to numeric
            variable = modified_df[[input$conditional_mutate_var]]
            condition = input$conditional_mutate_condition
            check_var = as.numeric(input$conditional_mutate_condition_text)
          }
          
          #create array for mutation replacing values depending on conditions
          TF_array <- evaluate_conditional_statements(variable, condition, check_var)
          col_to_add <- create_conditional_column(TF_array, input$conditional_mutate_value_condit_true, input$conditional_mutate_value_condit_false)
          print(col_to_add)
          
          #bind column to dataframe
          modified_df <- cbind(modified_df, col_to_add)
          names(modified_df)[names(modified_df)=="col_to_add"] <- input$conditional_mutate_name #give name to column
        }
        
        else if(input$mutate_radio_options == "Multiple_conditions"){
          variables = paste0("'", modified_df[[input$mutate_multicondit_select_column]], "'") #store variables as strings for eval
          
          check_vars_wihtout_spaces <- sort(unique(gsub(" ", "_", modified_df[[input$mutate_multicondit_select_column]]))) #remove spaces to find correct input
          
          check_vars <- sort(unique(modified_df[[input$mutate_multicondit_select_column]])) #get array of variables to compare with
          check_vars <- paste0("'", check_vars, "'") #make variables strings for comparison
          
          col_to_add <- vector()
          for(i in seq(length(check_vars))){ #for all unique values in the select input
            text_in <- paste0("input$mutate_condit_", check_vars_wihtout_spaces[i]) #create string for DA input
            text_in_evaluated <- eval(parse(text=text_in)) #evaluate the input to get its value
            
            bool<- evaluate_conditional_statements(variables, "==", check_vars[i]) #create vector of booleans if column of data matches the check varaiable
            for(j in seq(length(bool))){ #for all the var in the boolean vector
              if(bool[j]==TRUE){ #if the value is true then in add the change var to new array (ie. iris dataset, user wants setosa=1.  matches setosa with TRUE then places 1 in new vector everywhere setosa is)
                col_to_add[j] = text_in_evaluated
              }
            }
          }
          #print(col_to_add)
          modified_df <- cbind(modified_df, col_to_add) #bind new column of user wanted data to df
          names(modified_df)[names(modified_df)=="col_to_add"] <- input$multiCondit_mutate_newColumnName #give name to column
        }
        else if(input$mutate_radio_options == "Date_difference"){
          dates1 <- input$date1
          dates2 <- input$date2
          #new_data <- modified_df[[dates1]] - modified_df[[dates2]]
          new_data <- difftime(modified_df[[dates1]], modified_df[[dates2]], unit = input$date_difference_units)
          modified_df <- cbind(modified_df, new_data)
          names(modified_df)[names(modified_df)=="new_data"] <- input$date_difference_name
        }
          rv$mutate_flag <- TRUE
          v$df_final <- modified_df
          modified_df
      }
      else{ #if mutation has already taken place
        modified_df <- v$df_final %>%
          select(input$main_column_select)
        #if transformations is selected in the mutate data tabbox tab
        if(input$mutate_radio_options == "Transformations"){
          
          if(input$mutate_transformation_options == 'log'){
            modified_df <- modified_df %>%
              mutate(!!input$mutate_trans_log_name:=log10(.data[[input$mutate_trans_log]]))
          }
          else if(input$mutate_transformation_options == 'logp1'){
            if(input$logp1_custom_input==TRUE){
              modified_df <- modified_df %>%
                mutate(!!input$mutate_trans_logp1_name:=log10(.data[[input$mutate_trans_logp1]]+as.numeric(input$logp1_custom_input_value))) 
            }else{
              modified_df <- modified_df %>%
                mutate(!!input$mutate_trans_logp1_name:=log10(.data[[input$mutate_trans_logp1]]+1))
            }
          }
          else if(input$mutate_transformation_options == 'sqrt'){
            modified_df <- modified_df %>%
              mutate(!!input$mutate_trans_sqrt_name:=sqrt(.data[[input$mutate_trans_sqrt]]))
          }
          else if(input$mutate_transformation_options == 'axpb'){
            modified_df <- modified_df %>%
              mutate(!!input$mutate_trans_axpb_name:=(as.numeric(input$mutate_trans_axpb_a)*.data[[input$mutate_trans_axpb]]+as.numeric(input$mutate_trans_axpb_b)))
          }
        }#end transformation options
        else if(input$mutate_radio_options == "Conditional_mutate"){
          if(input$mutate_conditMut_isChar){
            # sets the variable and check var to be "var" to "'var'" so the string can be compared
            variable = paste0("'", modified_df[[input$conditional_mutate_var]], "'")
            condition = input$conditional_mutate_condition
            check_var = paste0("'", input$conditional_mutate_condition_text, "'")
          }else{
            #does a numerical comparison, converting checkvar from string to numeric
            variable = modified_df[[input$conditional_mutate_var]]
            condition = input$conditional_mutate_condition
            check_var = as.numeric(input$conditional_mutate_condition_text)
          }
          
          #create array for mutation replacing values depending on conditions
          TF_array <- evaluate_conditional_statements(variable, condition, check_var)
          col_to_add <- create_conditional_column(TF_array, input$conditional_mutate_value_condit_true, input$conditional_mutate_value_condit_false)
          
          modified_df <- cbind(modified_df, col_to_add) #bind column to dataframe
          names(modified_df)[names(modified_df)=="col_to_add"] <- input$conditional_mutate_name #add name to column that was added
        }#end conditional mutate
        else if(input$mutate_radio_options == "Multiple_conditions"){
          variables = paste0("'", modified_df[[input$mutate_multicondit_select_column]], "'") #store variables as strings for eval
          
          check_vars_wihtout_spaces <- sort(unique(gsub(" ", "_", modified_df[[input$mutate_multicondit_select_column]]))) #remove spaces to find correct input
          
          check_vars <- sort(unique(modified_df[[input$mutate_multicondit_select_column]])) #get array of variables to compare with
          check_vars <- paste0("'", check_vars, "'") #make variables strings for comparison
          
          col_to_add <- vector()
          for(i in seq(length(check_vars))){ #for all unique values in the select input
            text_in <- paste0("input$mutate_condit_", check_vars_wihtout_spaces[i]) #create string for DA input
            text_in_evaluated <- eval(parse(text=text_in)) #evaluate the input to get its value
            
            bool<- evaluate_conditional_statements(variables, "==", check_vars[i]) #create vector of booleans if column of data matches the check varaiable
            for(j in seq(length(bool))){ #for all the var in the boolean vector
              if(bool[j]==TRUE){ #if the value is true then in add the change var to new array (ie. iris dataset, user wants setosa=1.  matches setosa with TRUE then places 1 in new vector everywhere setosa is)
                col_to_add[j] = text_in_evaluated
              }
            }
          }
          #print(col_to_add)
          modified_df <- cbind(modified_df, col_to_add) #bind new column of user wanted data to df
          names(modified_df)[names(modified_df)=="col_to_add"] <- input$multiCondit_mutate_newColumnName #give name to column
        }
        else if(input$mutate_radio_options == "Date_difference"){
          dates1 <- input$date1
          dates2 <- input$date2
          #new_data <- modified_df[[dates1]] - modified_df[[dates2]]
          new_data <- difftime(modified_df[[dates1]], modified_df[[dates2]], units = input$date_difference_units)
          modified_df <- cbind(modified_df, new_data)
          names(modified_df)[names(modified_df)=="new_data"] <- input$date_difference_name
        }#end multiple conditions
        v$df_final <- modified_df
        modified_df
      }
    }
  }
  else
  { #if not mutate or edit tabs
    if(rv$mutate_flag==FALSE)
    {
      observe({print("BROOM BROOM")})
      modified_df <- df_join() %>%
        dplyr::select(input$main_column_select) %>%
        #is on this chunk of code will filter the data by selected filter symbol
        {eval(parse(text=create_filter_function(on_off_switches, filter_vars, filter_symbols)))} %>%  #filter function
        #sort using arrange 1 and arrange 2 with option to sort in descending order
        {if(input$arrange_on_1){
          #if second arrange is on then it uses the second arrange and the first to make a sort function
          if(input$arrange_on_2){
            #checks if descending sort is on first arrange and off on the second
            if(input$desc1 && !input$desc2){arrange(., desc(.data[[input$arrange1]]), .data[[input$arrange2]])
            }else if(input$desc1 && input$desc2){arrange(., desc(.data[[input$arrange1]]), desc(.data[[input$arrange2]]))
            }else if(!input$desc1 && input$desc2){arrange(., .data[[input$arrange1]], desc(.data[[input$arrange2]]))
            }else{arrange(., .data[[input$arrange1]], .data[[input$arrange2]])}
          }
          #if second arrange is off and first arrange is selected in descending order
          else if(input$desc1){arrange(., desc(.data[[input$arrange1]]))
          }else{arrange(., .data[[input$arrange1]])
          }
        } else .}
      v$df_final = modified_df
      modified_df}
    else
    {
      observe({print("running this")})
      modified_df <- v$df_final %>%
        select(input$main_column_select) %>%
        {eval(parse(text=create_filter_function(on_off_switches, filter_vars, filter_symbols)))} %>%  #filter function
        #sort using arrange 1 and arrange 2 with option to sort in descending order
        {if(input$arrange_on_1){
          #if second arrange is on then it uses the second arrange and the first to make a sort function
          if(input$arrange_on_2){
            #checks if descending sort is on first arrange and off on the second
            if(input$desc1 && !input$desc2){arrange(., desc(.data[[input$arrange1]]), .data[[input$arrange2]])
            }else if(input$desc1 && input$desc2){arrange(., desc(.data[[input$arrange1]]), desc(.data[[input$arrange2]]))
            }else if(!input$desc1 && input$desc2){arrange(., .data[[input$arrange1]], desc(.data[[input$arrange2]]))
            }else{arrange(., .data[[input$arrange1]], .data[[input$arrange2]])}
          }
          #if second arrange is off and first arrange is selected in descending order
          else if(input$desc1){arrange(., desc(.data[[input$arrange1]]))
          }else{arrange(., .data[[input$arrange1]])
          }
        } else .}
      #v$df_final <- modified_df
      modified_df
    }
  }
})

df_to_use <- reactive({
  if (!is.null(sample_data())) return(sample_data())
  if(input$datamanagement_sendQuery >= 1)
  {
    df <- modified_df()
  }
  else
  {
    df <- df_join()
  }
  req(!is.null(df))
  return(df)
})

#----------------------------------------------------
#Mutate data
#MUTATE000
#this is done after all the filtering and selecting. I think that makes the most sense
#----------------------------------------------------

#change choices on picker input/label on textInput if conditional checkbox is chosen
#removes "<"/">" for categorical input and changes label between "Numerical"/"Catergorical"
observeEvent(input$mutate_conditMut_isChar, {
  if(input$mutate_conditMut_isChar==0){
    updatePickerInput(session,
                      "conditional_mutate_condition", 
                      label = "Condition", 
                      choices =  c("=" = "==",
                                   "!=" = "!=", 
                                   "<" = "<", 
                                   ">" = ">"))
    updateTextInput(session,
                    "conditional_mutate_condition_text",
                    label="Numerical Input")
  }
  else if(input$mutate_conditMut_isChar == 1){
    updatePickerInput(session,
                      "conditional_mutate_condition", 
                      label = "Condition", 
                      choices =  c("=" = "==",
                                   "!=" = "!="))
    
    updateTextInput(session,
                    "conditional_mutate_condition_text",
                    label="Categorical Input")
  }
})


varChoices <- eventReactive(input$push_options_for_multiConditions,{
  varChoices <- sort(unique(df_to_use()[[input$mutate_multicondit_select_column]]))
})

observeEvent(input$push_options_for_multiConditions,{
  output$multiple_outputs_select_colunms <- renderUI({
    req(input$mutate_multicondit_select_column)
    textInput(inputId="multiCondit_mutate_newColumnName",
              label="New Column Name",
              value=paste0(input$mutate_multicondit_select_column, "_mutate"))
  })
})

output$mulitple_outputs_categorical <- renderUI({
  req(input$mutate_multicondit_select_column)
  
  lev_with_spaces <- varChoices()
  lev <- gsub(" ", "_", varChoices())
  lapply(seq_along(lev), function(i){
    textInput(inputId = paste0("mutate_condit_", lev[i]),
              label=paste0("If value =  ", lev_with_spaces[i], " then change to:"),
              value=i-1
    )
  })
})

#updates the select input for variable selection of column edit selection
observeEvent(input$data_edit_select_column, {
  if(rv$mutate_flag)
  {
    my_values <- unique(sort(v$df_final[[input$data_edit_select_column]]))
  }
  else
  {
    my_values <- unique(sort(df_join()[[input$data_edit_select_column]]))
  }
  updatePickerInput(session, 
                    "data_edit_select_value", 
                    choices = my_values
  )
})

#-------------------------------------------------------------------------------

#EDIT TAB

#-------------------------------------------------------------------------------

# observeEvent(input$edit_push,{
# 
#   rv$mutate_flag <- TRUE
#   column_to_edit = input$data_edit_select_column
#   value_to_change = input$data_edit_select_value
#   value_to_change_to = input$data_edit_new_value
#   temp_df <- v$df_final
#   
#   positions <- which(temp_df[[column_to_edit]]==value_to_change)
#   for(i in positions){
#     temp_df[[column_to_edit]][i] <- value_to_change_to
#   }
#   v$df_final <- temp_df
# })



output$edit_typeofVar <- renderPrint({
  req(input$main_column_select)
  out = typeof(df_to_use()[[input$edit_data_column_to_convert_numChar]])
  cat(out)
})

#ifelse doesn't seem to work in the table functions.  It seems to create a list that fails.
#using the if else in a reactive statement works tho.  
#So this is the final dataframe to use
# df_to_use <- reactive({
#   
#   if(rv$mutate_flag){ #if the mutate button has been used we use df_to_use2
#     #df_to_use2()
#     df_to_use()
#     #v$df_final
#   }else{df_to_use()} #else we use the original data frame.
# })



#_________________________________
#Table Outputs

#creates excel like table.  One option of conditional panel
output$dataview_output_rhandsometable <- renderRHandsontable({
  
  rhandsontable(df_to_use(), 
                width = input$rht_width_input, 
                height = input$rht_height_input, 
                readOnly=TRUE, 
                contextMenu = FALSE)
})

#creates a standard r table for data.  One option of conditional panel
output$dataview_output_rtable <- renderTable(df_to_use(),
                                    striped=TRUE,
                                    hover=TRUE,
                                    bordered=TRUE)

#creates a DT style table for data.  One option of conditional panel
output$dataview_output_DT_table <- renderDataTable(df_to_use()
                                                   ,rownames = FALSE
                                                   #,filter=ifelse(input$dataview_table_filter_options, "top", "none")
                                                   ,class=ifelse(!input$dataview_table_bordered, "display", "cell-border stripe")
                                                   #,filter="none"
                                                   ,options=list(
                                                      dom='ltip'
                                                      ,scroller = TRUE
                                                      ,scrollX = TRUE
                                                      ,scrollY = "500px"
                                                      ,lengthMenu = list(c(25, 50, 100, -1), c("25", "50", "100", "All"))
                                                      ,columnDefs = list(list(className='dt-center'
                                                                              ,targets = "_all"))
                                                    ))

# #mainly used to show is column is "num" or "str"
output$dataview_output_dataTable_structure <- renderDataTable({
  df  <- df_to_use()
  req(!is.null(df) && ncol(df) > 0)
  n   <- nrow(df)

  tbl <- data.frame(
    Column  = names(df),
    Type    = sapply(df, function(x) class(x)[1]),
    N       = n - sapply(df, function(x) sum(is.na(x))),
    Missing = sapply(df, function(x) {
      m <- sum(is.na(x))
      if (m == 0) "—" else paste0(m, " (", round(100 * m / n, 1), "%)")
    }),
    `Sample Values` = sapply(df, function(x) {
      vals <- head(unique(na.omit(x)), 4)
      paste(vals, collapse = ", ")
    }),
    stringsAsFactors = FALSE,
    check.names      = FALSE
  )

  DT::datatable(
    tbl,
    rownames  = FALSE,
    options   = list(
      dom       = "tp",
      paging    = FALSE,
      scrollX   = TRUE,
      searching = FALSE,
      columnDefs = list(list(className = "dt-left", targets = "_all"))
    ),
    class = "display"
  ) %>%
    DT::formatStyle("Type",
      backgroundColor = DT::styleEqual(
        c("numeric","integer","character","factor","logical","Date","POSIXct"),
        c("#e8f4fd","#e8f4fd","#fef9e7","#fdebd0","#eafaf1","#f9ebea","#f9ebea")
      ),
      fontWeight = "600"
    )
})

output$dataview_output_data_summary <- renderDataTable({
  df <- df_to_use()
  num_cols <- names(df)[sapply(df, is.numeric)]

  if (length(num_cols) == 0) {
    return(DT::datatable(
      data.frame(Message = "No numeric columns in this dataset."),
      rownames = FALSE, class = "compact stripe",
      options = list(dom = "t", paging = FALSE, searching = FALSE)
    ))
  }

  summary_df <- do.call(rbind, lapply(num_cols, function(col) {
    x  <- df[[col]]
    n  <- length(x)
    m  <- sum(is.na(x))
    xc <- x[!is.na(x)]
    data.frame(
      Column  = col,
      N       = n,
      Missing = m,
      Miss_pct = paste0(round(m / n * 100, 1), "%"),
      Mean    = if (length(xc)) round(mean(xc), 4) else NA_real_,
      SD      = if (length(xc) > 1) round(sd(xc), 4) else NA_real_,
      Min     = if (length(xc)) round(min(xc), 4) else NA_real_,
      Q1      = if (length(xc)) round(quantile(xc, 0.25, names = FALSE), 4) else NA_real_,
      Median  = if (length(xc)) round(median(xc), 4) else NA_real_,
      Q3      = if (length(xc)) round(quantile(xc, 0.75, names = FALSE), 4) else NA_real_,
      Max     = if (length(xc)) round(max(xc), 4) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  DT::datatable(
    summary_df,
    rownames = FALSE,
    class    = "display",
    colnames = c("Column", "N", "Missing", "Missing %", "Mean", "SD", "Min", "Q1", "Median", "Q3", "Max"),
    options  = list(
      dom       = "t",
      paging    = FALSE,
      scrollX   = TRUE,
      searching = FALSE,
      columnDefs = list(list(className = "dt-right", targets = 1:10))
    )
  )
})

output$dataview_output_dataTable_text <- renderDataTable({
  df <- df_to_use()
  cat_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x) || is.logical(x))]

  if (length(cat_cols) == 0) {
    return(DT::datatable(
      data.frame(Message = "No categorical columns in this dataset."),
      rownames = FALSE, class = "display",
      options = list(dom = "t", paging = FALSE, searching = FALSE)
    ))
  }

  summary_df <- do.call(rbind, lapply(cat_cols, function(col) {
    x  <- df[[col]]
    n  <- length(x)
    m  <- sum(is.na(x))
    xc <- x[!is.na(x)]
    uniq <- length(unique(xc))
    top3 <- if (length(xc) > 0) {
      tbl   <- sort(table(as.character(xc)), decreasing = TRUE)
      top_n <- min(3, length(tbl))
      paste(paste0(names(tbl)[seq_len(top_n)], " (", tbl[seq_len(top_n)], ")"), collapse = ", ")
    } else ""
    data.frame(
      Column     = col,
      N          = n,
      Missing    = m,
      Miss_pct   = paste0(round(m / n * 100, 1), "%"),
      Unique     = uniq,
      Top_Levels = top3,
      stringsAsFactors = FALSE
    )
  }))

  DT::datatable(
    summary_df,
    rownames = FALSE,
    class    = "display",
    colnames = c("Column", "N", "Missing", "Missing %", "Unique Values", "Top Levels (count)"),
    options  = list(
      dom       = "t",
      paging    = FALSE,
      scrollX   = TRUE,
      searching = FALSE,
      columnDefs = list(list(className = "dt-right", targets = 1:4))
    )
  )
})
#mainly used to show is column is "num" or "str"
output$output_dataTable_text <- renderPrint({str(df_to_use())})

#creates textoutput showing quick summary of data
#mainly used to show 5 number summary/factoring
output$output_data_summary <- renderPrint({summary(df_to_use())})

output$downloadData <- downloadHandler(
  filename = function(){
    paste(input$dataview_download_title, ".csv", sep = "")
  },
  content = function(file){
    write.csv(df_to_use(), file, row.names = FALSE)
    
  }
)



