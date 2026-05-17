#This is the UI of the APP and contains the souce to separate UI files
#-------------------------------------------------------------------------
#  Justin Womack
#  July 22, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

library(shinydashboard)
library(shiny)
library(shinythemes)
library(shinyWidgets)
library(shinydashboardPlus)
library(shinyjs)
library(tidyverse)
library(dplyr)
library(rhandsontable)
library(shinyBS)
library(bsplus)
library(shinyFiles)
library(dbplyr)
library(RSQLite)
library(csv2sql)
library(DBI)
library(colourpicker)
library(xtable)
library(shinyjqui)
library(finalfit)
library(data.table)
library(anytime)
library(DT)
library(ggplot2)
library(gplots)
library(reshape2)
library(plotly)
library(sjPlot)
library(ggpubr)
library(effectsize)
library(rstatix)
library(pROC)
library(shinycssloaders)
library(waiter)
# library(auth0)  # disabled - requires OAuth configuration
library(tableone)
library(foreign) #reads spss files input
library(PresenceAbsence)
library(survival)
# library(survMisc)  # not available for R 4.x
library(nortest)
library(agricolae)
library(gtsummary)
library(survminer)
library(gridExtra)
library(haven)
library(vtable)
library(readxl)
#library(plyr)

source("ui/home_UI.R")
#load files with UI outputs
source("ui/createdataUI.R")
source("ui/loaddatabaseUI.R")
source("ui/queryUI.R")
source("ui/joindbUI.R")
#source(".\\ui\\multiTableView.R")
#source("ui/joinMultiDbUI.R")
source("ui/Graphing_scatterplotUI.R")
source("ui/Graphing_boxplotUI.R")
source("ui/Graphing_violinplotUI.R")
source("ui/Graphing_lineplotUI.R")
source("ui/Graphing_histogramUI.R")
source("ui/Graphing_barplotUI.R")
source("ui/datamanagementUI.R")
source("ui/tableOneUI.R")
source("ui/ST_ttestUI.R")
source("ui/ST_chisquaredUI.R")
source("ui/ST_wilcoxUI.R")
#source("ui/documentationUI.R")
source("ui/contributionsUI.R")
source("ui/ST_multLinearRegressionUI.R")
source("ui/ST_LogRegUI.R")
source("ui/ST_anovaUI.R")
source("ui/ST_survival_KM_UI.R")
source("ui/coxUI.R")
source("ui/descriptive_stats.R")

jsCode <- "shinyjs.activateTab = function(name){
                  setTimeout(function(){
                  $('a[href$=' + '\"#shiny-tab-' + name + '\"' + ']').closest('li').addClass('active')
                  }, 200);
                  }"

jsSelectMenuItem <- "shinyjs.selectMenuItem = function(i){
    setTimeout(function(){
        $('.treeview > a').eq(i).click();
    }, 200);
}"

jsSelectMenuSubItem <- "shinyjs.selectMenuSubItem = function(i){
    setTimeout(function(){
        $('.treeview-menu > li > a').eq(i).click();
    }, 800);
}"

dbHeader <- 
    dashboardHeader(
        title = tagList(img(src = "test.png", height = "40", width = "40"), "My Title")
)

# anchor <- tags$a(tags$img(src = "ctsi_logo_cropped.png", 
#                           height = "40", 
#                           width = "40", 
#                           style = "vertical-align:middle; margin-right:15px"
#                           )
#                  )
# 
# dbHeader$children[[2]]$children <- tags$div(anchor,
#                                             "Data Explorer")

#ui <- auth0_ui(dashboardPagePlus(skin='blue',
ui <- dashboardPage(skin = 'blue',
                    header = dbHeader,
                    sidebar = dashboardSidebar(
                      sidebarMenu(
                        id = "main_tabs",
                        menuItem("Home", tabName = "TAB_Home"),
                        menuItem("Database Management", tabName = "DM", #startExpanded=TRUE,
                                 menuSubItem("Create Database", tabName = "TAB_CreateDatabase", icon = icon("desktop")),
                                 menuSubItem("Load Database", tabName = "TAB_LoadDatabase", icon = icon("upload")),
                                 #menuSubItem("Table View", tabName = "TAB_MultiView", icon = icon("columns")),
                                 #menuSubItem("Query", tabName = "TAB_Query", icon=icon("search")),
                                 menuSubItem("Join", tabName = "TAB_JoinDatabase", icon = icon("link"))
                                 #menuSubItem("Join Multi Db", tabName = "TAB_JoinMultiDB", icon = icon("project-diagram"))
                        ),
                        menuItem("Data Processing", tabName = "TAB_DATAVIEW"),
                        menuItem("Graphing", tabName = "TAB_GRAPHING", icon = icon("chart-area"),
                                 menuSubItem("Scatter Plot", tabName = 'TAB_SCATTER', icon = icon('braille')),
                                 menuSubItem("Histogram", tabName = 'TAB_HISTOGRAM', icon = icon("chart-bar")),
                                 menuSubItem("BoxPlot", tabName = "TAB_BOXPLOT", icon = icon("box")),
                                 menuSubItem("Violin Plot", tabName = "TAB_VIOLIN"),
                                 menuSubItem("Line Plot", tabName = "TAB_LINEPLOT", icon = icon('line-chart')),
                                 menuSubItem("Bar Chart", tabName = "TAB_BARPLOT")
                        ),
                        menuItem("Descriptive Statistics", tabName = "TAB_TABLEONE"),
                        #menuItem("Descriptive Statistics 2", tabName = "TAB_DESCRIPTIVE_STATS"),
                        menuItem("Statistical Testing", tabName = "TAB_UNIVARSTAT",
                                 menuSubItem("t-test", tabName = "TAB_TTEST", icon = NULL),
                                 menuSubItem("Chi-squared", tabName = "TAB_CHISQUARED", icon = NULL),
                                 menuSubItem("Wilcox", tabName = "TAB_WILCOX", icon = NULL),
                                 menuSubItem("Anova", tabName = "TAB_ANOVA", icon = NULL)),
                        menuItem("Fit Models", tabName = "TAB_MULTIVARSTAT",
                                 menuSubItem("Linear Regression", tabName = "TAB_MLR")
                                 ,menuSubItem("Logistic Regression", tabName = "TAB_LogReg")
                                 ,menuSubItem("Kaplan Meier Plot", tabName = "TAB_KAPLAN_MEIER")
                                 ,menuSubItem("Cox Model", tabName = "TAB_COX_SURVIVAL"))
                        #,menuItem("Documentation", tabName = "TAB_DOCUMENTATION")
                        ,menuItem("Contributions", tabName = "TAB_Contributions")
                        
                        ,absolutePanel("Funded by CTSI", bottom = 0, left = 130, fixed = TRUE)
                      )#end SideBarMenu
                    ), #end dashboardSidebar
                    body = dashboardBody(
                      includeScript("./www/text.js"),
                      tags$head(
                        tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
                        # tags$style(
                        #   HTML(
                        #     '#multiview_tables{text-align:center;}'
                        #   )
                        #   )
                      ),
                      
                      #activates shiny javascript so that I can play with vanishing and appearing div files
                      useShinyjs(),
                      extendShinyjs(text = jsCode, functions = c("activateTab")),
                      extendShinyjs(text = jsSelectMenuItem, functions = c("selectMenuItem")), 
                      extendShinyjs(text = jsSelectMenuSubItem, functions = c("selectMenuSubItem")),
                      withMathJax(),
                      use_waiter(),
                      tags$script(src = "popup.js"),
                      
                      
                      #these are the names of the tabitems in the source files (i.e TAB_DATAVIEW <- tabpanel(blah blah blah))
                      tabItems(TAB_Home,
                               TAB_LoadDatabase, 
                               #TAB_Query, 
                               TAB_JoinDatabase,
                               #TAB_MultiView,
                               TAB_CreateDatabase,
                               #TAB_JoinMultiDB,
                               TAB_DATAVIEW,
                               SUBTAB_SCATTER,
                               SUBTAB_BOXPLOT,
                               SUBTAB_VIOLIN,
                               SUBTAB_LINEPLOT,
                               SUBTAB_HISTOGRAM,
                               SUBTAB_BARPLOT,
                               SUBTAB_TABLEONE,
                               #TAB_DESCRIPTIVE_STATS,
                               SUBTAB_TTEST,
                               SUBTAB_CHISQUARED,
                               SUBTAB_WILCOX,
                               SUBTAB_MLR,
                               SUBTAB_LOGREG,
                               SUBTAB_ANOVA,
                               TAB_KAPLAN_MEIER,
                               TAB_COX_SURVIVAL,
                               #TAB_DOCUMENTATION,
                               TAB_Contributions)
                    ) #end dashboardBody
                    ,controlbar = dashboardControlbar(logoutButton()
                                                      ,checkboxInput(inputId = "quick_plot_option"
                                                                     ,label = "Quick Plot"
                                                                     ,value = FALSE)
                    )
) #end dashboardPage
#)