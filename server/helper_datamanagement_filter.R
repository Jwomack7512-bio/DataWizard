################# FUNCTION: evaluate_conditional_statements ####################
# Takes tables in database and makes tbls of them so dplyr can be used

# Inputs:
# variable - an array holding all values from a column of data
# condition - condition of evaluation expression (i.e >, =, <)
# check_var - variable that all var in 'variables' are compared against

# Outputs:
# vector of TRUE/FALSE depending on if evaluated expression is true
################################################################################

create_filter_function <- function(on_off_switches, filter_vars, filter_symbols){
    #paste the conditional statement together
    filter_statement = "" 
    var_already_filtered <- vector()
    print(length(on_off_switches))
    print(on_off_switches)
    print(filter_vars)
    print(filter_symbols)
    num_switches_on <- sum(on_off_switches, na.rm=TRUE)
    paste("the number of on switches is", num_switches_on)
    if(num_switches_on > 0)
    {
        for(i in seq(length(on_off_switches)))
        {
            if(on_off_switches[i] == TRUE & !(filter_vars[i] %in% var_already_filtered)) #run if filter is turned on and the current filter variable hasn't already been added to a different query
            {
                var_already_filtered <- append(var_already_filtered, filter_vars[i]) #add variable to vector to check if its been filtered over already as multi filters are added together
                to_add <- ""  #initialize variable to hold current filter statement
                if(filter_symbols[i] == ">")
                {
                    to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] > input$filter_text_", i)
                }
                else if(filter_symbols[i] == "<")
                {
                    to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] < input$filter_text_", i)
                }
                else if(filter_symbols[i] == "=")
                {
                    to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] == input$filter_text_", i)
                }
                else if(filter_symbols[i] == "!=")
                {
                    to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] != input$filter_text_", i)
                }
                # else if(filter_symbols[i] == "equal")
                # {
                #     to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] == input$filter_text_", i)
                # }
                # else if(filter_symbols[i] == "not equal")
                # {
                #     to_add <- paste0("filter(., .data[[input$filter_var_", i, "]] != input$filter_text_", i)
                # }
                else if(filter_symbols[i] == "remove NA")
                {
                    to_add <- paste0("filter(., !is.na(.data[[input$filter_var_", i, "]])")
                }
                else if(filter_symbols[i] == "between")
                {
                    to_add <- paste0("filter(., between(.data[[input$filter_var_", i, "]], input$filter_num_min_", i, ", input$filter_num_max_", i, ")")
                }
                else if(filter_symbols[i] == "!between")
                {
                    to_add <- paste0("filter(., !between(.data[[input$filter_var_", i, "]], input$filter_num_min_", i, ", input$filter_num_max_", i, ")")
                }
                
                if(i == length(on_off_switches)) #if on last filter variable, there is not need to check for repeating elements
                {
                    #pass
                }
                else
                {
                    more_options_to_add <- FALSE
                    for(j in seq(i+1, length(on_off_switches)))
                    {
                        if(on_off_switches[j] == TRUE & filter_vars[i] == filter_vars[j])
                        {
                            if(filter_symbols[j] == ">")
                            {
                                to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] > input$filter_num_", j)
                            }
                            else if(filter_symbols[j] == "<")
                            {
                                to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] < input$filter_num_", j)
                            }
                            else if(filter_symbols[j] == "=")
                            {
                                if(filter_symbols[i] == "=" | filter_symbols[i] == ">" | filter_symbols[i] == "<")
                                {
                                    to_add <- paste0(to_add, " | .data[[input$filter_var_", j, "]] == input$filter_num_", j)
                                }
                                else
                                {
                                    to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] == input$filter_num_", j)
                                }
                            }
                            else if(filter_symbols[j] == "!=")
                            {
                                to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] != input$filter_num_", j)
                            }
                            else if(filter_symbols[j] == "equal")
                            {
                                to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] == input$filter_text_", j)
                            }
                            else if(filter_symbols[j] == "not equal")
                            {
                                to_add <- paste0(to_add, " & .data[[input$filter_var_", j, "]] != input$filter_text_", j)
                            }
                            else if(filter_symbols[j] == "remove NA")
                            {
                                to_add <- paste0(to_add, " & !is.na(.data[[input$filter_var_", j, "]])")
                            }
                            else if(filter_symbols[j] == "between")
                            {
                                to_add <- paste0(to_add, " & between(.data[[input$filter_var_", j, "]], input$filter_num_min_", j, "input$filter_num_max_", j, ")")
                            }
                        }
                    }
                }
                to_add <- paste0(to_add, ") %>% ")
                filter_statement <- paste0(filter_statement, to_add) 
            }
        }
        filter_statement <- substr(filter_statement, 1, nchar(filter_statement)-4) #remove last 4 char to remove "%>% "
        print(filter_statement)
    }
    else
    {
        print("else triggered in helper data management script")
        filter_statement = "."
    }
    
    return(filter_statement)
}