#This tab corresponds to the "Load Database" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 28, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_MultiView <- tabItem(tabName = "TAB_MultiView",
                         h2("TEST"),
                         box(
                           #this is a box that holds the import data options.
                           title="MultiView", 
                           status="primary", 
                           solidHeader=TRUE, 
                           collapsible=TRUE, 
                           width=NULL,
                           fluidRow(
                             column(width=4,
                                    pickerInput(inputId="multiView_selectTables",
                                                label = "select tables to view",
                                                choices = character(),
                                                multiple=TRUE)),
                             column(width=4,
                                    textInput(inputId="multiView_patient_ID",
                                              label="Input Patient ID",
                                              value = "16938528"))
                           )#end FluidRow
                         ),#end box
                         uiOutput("multiview_tables")
                         
                     
                     
)#end tabItem