#****************************FUNCTIONS***********************************

#This script holds the functions used in the join tab of the JQuery APP

#Includes: sql_tables_to_list
#          my_full_join
#          my_join_data



##################### FUNCTION: sql_tables_to_list #############################
# Takes tables in database and makes tbls of them so dplyr can be used

# Inputs:
# database - database that holds all tables to join/modify
# tables_from_database - array of table names in database

# Outputs:
# vector of lists containing each table from database in useable dplyr form
################################################################################

sql_tables_to_list <- function(database, tables_from_database){
  numberOfTables <- length(tables_from_database) #find number of tables
  vectorOfTables <- vector(mode="list", length = numberOfTables) #create list to store tables in
  index <- 1 #set index for current table
  for(table in tables_from_database){
    vectorOfTables[[index]] <- tbl(database, tables_from_database[index]) #store tbl to vector
    index = index + 1 #index to next table
  }
  return(vectorOfTables)
}


######################### FUNCTION: my_full_join ###############################
# Performs a full join on two tables by performing a union on left and right join

# Inputs:
# mainTable - original table to begin joins on 
# Table2Join - Table in db to join with main table
# ifCustomJoin - boolean if user wants to use a custom join
# customJoinVars - variables to use if custom join is selected

# Outputs:
# full join combination of the two input tables
################################################################################
my_full_join <- function(mainTable, Table2Join, ifCustomJoin, customJoinVars){
  
  if(ifCustomJoin){
    first_temp_table = dplyr::left_join(mainTable, Table2Join, by=customJoinVars) #left join on data
    second_temp_table = dplyr::left_join(Table2Join, mainTable, by=customJoinVars) #left join on data switched aka right join
    outputTable = union(first_temp_table, second_temp_table) # union of left & right join = full join
  }else{
    
    first_temp_table = dplyr::left_join(mainTable, Table2Join) #left join on data
    second_temp_table = dplyr::left_join(Table2Join, mainTable) #left join on data switched aka right join
    outputTable = union(first_temp_table, second_temp_table) # union of left & right join = full join
  }


  return(outputTable)
}


######################### FUNCTION: my_join_data ###############################
# Performs join of datasets depending on chosen join type

# Inputs:
# joinType - type of join to be performed (left, full, inner)
# mainTable - original table to begin joins on 
# ListofRemainingTables - Tables in db to join with main table
# ifCustomJoin - boolean if user wants to use a custom join
# customJoinVars - variables to use if custom join is selected

# Outputs:
# result table of the joined database tables
################################################################################
my_join_data <- function(joinType, mainTable, ListofRemainingTables, ifCustomJoin, customJoinVars){
  numberOfTables2join = length(ListofRemainingTables) #number of tables to join
  if(ifCustomJoin){
    if(joinType=="LEFT JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = dplyr::left_join(mainTable, ListofRemainingTables[[i]], by=customJoinVars)}
        else{output_Table = dplyr::left_join(output_Table, ListofRemainingTables[[i]], by=customJoinVars)}
      }
    }
    else if(joinType=="INNER JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = dplyr::inner_join(mainTable, ListofRemainingTables[[i]], by=customJoinVars)}
        else{output_Table = dplyr::inner_join(output_Table, ListofRemainingTables[[i]], by=customJoinVars)}
      }
    }
    else if(joinType=="FULL JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = my_full_join(mainTable, ListofRemainingTables[[i]], ifCustomJoin, customJoinVars)}
        else{output_Table = my_full_join(output_Table, ListofRemainingTables[[i]], ifCustomJoin, customJoinVars)}
      }
    }
  }else{
    if(joinType=="LEFT JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = dplyr::left_join(mainTable, ListofRemainingTables[[i]])}
        else{output_Table = dplyr::left_join(output_Table, ListofRemainingTables[[i]])}
      }
    }
    else if(joinType=="INNER JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = dplyr::inner_join(mainTable, ListofRemainingTables[[i]])}
        else{output_Table = dplyr::inner_join(output_Table, ListofRemainingTables[[i]])}
      }
    }
    else if(joinType=="FULL JOIN"){
      for(i in seq(numberOfTables2join)){ #joins mainTable to first in list and then joins that result to next table in list
        if(i==1){ output_Table = my_full_join(mainTable, ListofRemainingTables[[i]], ifCustomJoin, customJoinVars)}
        else{output_Table = my_full_join(output_Table, ListofRemainingTables[[i]], ifCustomJoin, customJoinVars)}
      }
    }
  }
  
  return(output_Table)
}