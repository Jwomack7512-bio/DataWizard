#****************************FUNCTIONS***********************************

#This script holds the functions used in the join tab of the JQuery APP

#Includes: limit_for_query
#          select_for_join
#          join_for_query
#          join_assembleQuery_for_print
#          join_assembleQuery








###################### FUNCTION: limit_for_query ###############################
# This output creates the string output for the limit query
# Sets the max amount of rows shown in the query

# Inputs:
# limit_value - value to select how many values to show

# Outputs:
# returns string statement for limit output (LIMIT 10)
################################################################################

limit_for_query <- function(limit_value){
  string_to_output <- paste("LIMIT", limit_value)
}


######################## FUNCTION: select_for_join #############################
# This function creates the SELECT statement for sql join function. 
# Creates end result of "SELECT table1.var1, table2.var....table5.var1 FROM table1"

# Inputs:
# first_table - The name of the original table to join on
# additional_tables - array of string values containing search terms: table2.var1, table2,var2, etc
#                   - additional_table values are drawn from the select_data() reactive function in join tab

# Outputs:
# Returns string statement for select output of sql states
################################################################################

select_for_join <- function(first_table, tables_dot_column_list){
  col_string <- vector() #intiiate vector
  count = 1 #count is used to find last value of vector
  for(search_item in tables_dot_column_list){
    if(count == length(tables_dot_column_list)){ #last term
      col_string <- paste0(col_string, search_item) #"table.var"
    }else{
      col_string <- paste0(col_string, search_item, ", ") #"table.var, "
    }
    count = count + 1 #increment count
  }
  
  #creates the output in sql form pasting together the string vars
  string_to_output <- paste("SELECT", col_string, "FROM", first_table) #create final output
  
  return(string_to_output)
}


######################## FUNCTION: join_for_query ##############################
# Builds Join statements for different tables on join variable.
# JOIN table2 on table1.join_var=table2.join_var

# Inputs:
# tables - vector of table names used for
# joinTables - Array of var for join: "tab1.var1=tab2.var1" (this comes from join_by_values reactive function)
# jointype - string that contains join type: "left join or InnerJoin"

# Outputs:
# returns array of join statements
################################################################################

join_for_query <- function(joinTables, jointype){
  
  num_of_join <- length(joinTables) #find number of tables user has selected
  phrases <- vector() #initialize vector to store join phrases
  
  for(i in seq(num_of_join)){ #run for loop for each table name in joinTables
    #build join phrase like "LEFT JOIN table2 ON table1.joinvar=table2.joinvar"
    phrase <- paste0(jointype, " ", joinTables[i])
    #stacks multiple phrases if need be: "LEFT JOIN table2 ....\n LEFT JOIN table 3 .... \n etc"
    phrases <- paste0(phrases, phrase, sep=" ") #concate join phrase to previous phrase
  }
  return(phrases)
}

################### FUNCTION: join_for_query_for_print #########################
# Builds Join statements for different tables on join variable.
# JOIN table2 on table1.join_var=table2.join_var

# Inputs:
# joinTables - Array of var for join: "tab1.var1=tab2.var1" (this comes from join_by_values reactive function)
# jointype - string that contains join type: "left join or InnerJoin"

# Outputs:
# returns array of join statements
################################################################################

join_for_query_for_print <- function(joinTables, jointype){
  
  num_of_join <- length(joinTables) #find number of tables user has selected
  phrases <- vector() #initialize vector to store join phrases
  
  for(i in seq(num_of_join)){ #run for loop for each table name in joinTables
    #build join phrase like "LEFT JOIN table2 ON table1.joinvar=table2.joinvar"
    phrase <- paste0(jointype, " ", joinTables[i])
    #stacks multiple phrases if need be: "LEFT JOIN table2 ....\n LEFT JOIN table 3 .... \n etc"
    if(i==1){
      phrases <- paste0(phrases, phrase, sep=" ") #concate join phrase for first phrase (no \n)
    }else{
    phrases <- paste0(phrases, "\n", phrase, sep=" ") #concate join phrase to previous phrase
    }
  }
  
  return(phrases)
}
################### FUNCTION: join_assembleQuery_for_print #####################
# Purpose: This function assembles the sql query to print out line by line for 
#          the user to view

# Inputs:
# Select - String statement for select of SQL input
# join - String statement for join of SQL input
# limit - String statement for limit of SQL input
# limit_on_or_off - T/F based on if switch for limit is on


# Outputs:
# Returns line by line array of sql statement
################################################################################


join_assembleQuery_for_print <- function(select, join, limit, limit_on_or_off){
  assembleQuery <- c(select, join)
  if(limit_on_or_off){assembleQuery<-c(assembleQuery, limit)}
  query_string <- writeLines(assembleQuery)
}


################### FUNCTION: join_assembleQuery ###############################
# Purpose: Assembles the query in a form that can be processed by dbGetQuery
#         String all in one line

# Inputs:
# select - String statement for select of SQL input
# limit - String statement for limit of SQL input
# join - String statement for join of SQL input

# Output:
# returns sql statement in one line.  Meant to be placed in dbGetQuery
################################################################################

join_assembleQuery <-function(select, join, limit, limit_on_or_off){
  
  #the select variables are added
  assembledQuery <- paste(select, join)
  #the elses declaring the assemble equal to itself is necessary.  I don't remember why. But if delete them it breaks.
  if(limit_on_or_off){assembledQuery <- paste(assembledQuery, limit)}else{assembledQuery <- assembledQuery}
  
  return(assembledQuery)
}



