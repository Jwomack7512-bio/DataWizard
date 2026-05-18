#This is the server function of the App (Currently contains server for all parts of app)
#-------------------------------------------------------------------------
#  Justin Womack
#  August 26, 2020
#  Last Update: 06/27/2021
#  ZSPH/MCW, Milwaukee, WI, USA
#  Version 2.6
#-------------------------------------------------------------------------

#This vector is meant to store select terms from all selected joins
#I.e. First table to join = Table1.var1, table1.var2.  second = table2.var1
#join_select_values = [Table1.var1, table1.var2, table2.var1]
join_select_values <- vector()
values_to_multiply <- vector()
values_to_multiply_LogReg <- vector()
# values_to_multiply_anova removed — replaced by rv$anova_interaction_terms (see server_createDataBase.R)
values_to_multiply_COX <- vector()

source('server/join_functions.R')
source("server/join_functions_dpylr.R")
source("server/helper_fxns_mutate.R")
source("server/helper_datamanagement_filter.R")
#server <- auth0_server(shinyServer(function(input, output, session){
server <- shinyServer(function(input, output, session){
  #allows for the import of bigger data frames
  options(shiny.maxRequestSize = 30000*1024^2, shiny.port = 8080)
  source(file.path("server", "server_home.R"), local = TRUE)$value
  
  source(file.path("server", "server_createDataBase.R"), local = TRUE)$value
  source(file.path("server", "server_loadDataBase.R"), local = TRUE)$value
  source(file.path("server", "server_queryDataBase.R"), local = TRUE)$value
  source(file.path("server", "server_joinDataBase.R"), local = TRUE)$value
  #source(file.path("server", "server_joinMultiDataBase.R"),  local=TRUE)$value
  #source(file.path("server", "server_viewMultiDataBase.R"), local=TRUE)$value
  source(file.path("server", "server_data_for_plotting.R"), local = TRUE)$value
  
  source(file.path("server", "server_datamanagement.R"), local = TRUE)$value
  source(file.path("server", "server_dataSummary.R"), local = TRUE)$value

  source(file.path("server", "server_graphing_scatterplot.R"), local = TRUE)$value
  source(file.path("server", "server_graphing_boxplot.R"), local = TRUE)$value
  source(file.path("server", "server_graphing_violinplot.R"), local = TRUE)$value
  source(file.path("server", "server_graphing_histogram.R"), local = TRUE)$value
  source(file.path("server", "server_graphing_lineplot.R"), local = TRUE)$value
  source(file.path("server", "server_graphing_barplot.R"), local = TRUE)$value

  source(file.path("server", "server_gallery.R"),  local = TRUE)$value
  source(file.path("server", "server_session.R"),  local = TRUE)$value

  source(file.path("server", "server_tableOne.R"), local = TRUE)$value
  #source(file.path("server", "server_descriptiveStats.R"), local = TRUE)$value
  
  #TABITEM: Statistical Testing hub
  source(file.path("server", "server_uniVarStat_ttest.R"),      local = TRUE)$value
  source(file.path("server", "server_uniVarStat_chisquared.R"), local = TRUE)$value
  source(file.path("server", "server_uniVarStat_wilcox.R"),     local = TRUE)$value
  source(file.path("server", "server_multiVarStat_anova.R"),    local = TRUE)$value
  source(file.path("server", "server_stat_kruskal.R"),          local = TRUE)$value
  source(file.path("server", "server_stat_twoway_anova.R"),     local = TRUE)$value
  source(file.path("server", "server_stat_correlation.R"),      local = TRUE)$value
  source(file.path("server", "server_stat_variance.R"),         local = TRUE)$value
  source(file.path("server", "server_stat_pipeline.R"),         local = TRUE)$value

  #TABITEM: Fit Models
  source(file.path("server", "server_multiVarStat_MLR.R"),    local = TRUE)$value
  source(file.path("server", "server_multiVarStat_LogReg.R"), local = TRUE)$value
  
  #TABITEM: Survival
  source(file.path("server", "server_survival_KM.R"), local = TRUE)$value
  source(file.path("server", "server_survival_cox.R"), local = TRUE)$value
})#end of server
#)
# 
# join_table_1 <- dataInport
# join_multiple_databases <- dataImport
# 
# selects_graphs <- values(join_table_1)




