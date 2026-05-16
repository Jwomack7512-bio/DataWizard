#This tab corresponds to the "Home" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  May 23, 2020
#  Last Update: August 15, 2020
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_Home <- tabItem(tabName = "TAB_Home", 
                    fluidRow(column(width = 4
                                    ,align = "center"
                                    ,actionButton(inputId = "HOME_to_create_database",
                                                label = "",
                                                style = "display:block;
                                                        height: 200px;
                                                        width: 200px;
                                                        font-size: 22px;
                                                        color: #fff;
                                                        background-color: #337ab7;
                                                        background: url('CreateDatabase.png');
                                                        background-size: contain;
                                                        background-repeat: no-repeat;
                                                        background-position: center;
                                                        border-radius: 50%;
                                                        border: 3px solid #3c8dbc;")
                                    # display:block;
                                    # width:80px;
                                    # height:80px;
                                    # line-height:80px;
                                    # border: 2px solid #f5f5f5;
                                    # border-radius: 50%;
                                    # color:#f5f5f5;
                                    #   text-align:center;
                                    # text-decoration:none;
                                    # background: #555777;
                                    #   box-shadow: 0 0 3px gray;
                                    # font-size:20px;
                                    # font-weight:bold;
                                                        # color: #fff; 
                                                        # background-color: #337ab7; 
                                                        # border-color: #2e6da4")
                                    )
                             ,column(width = 4
                                     ,align = "center"
                                     ,actionButton(inputId = "HOME_to_load_database",
                                                 label = "",
                                                 style = "display:block;
                                                        height: 200px;
                                                        width: 200px;
                                                        font-size: 22px;
                                                        color: #fff;
                                                        background-color: #337ab7;
                                                        background: url('UploadDatabase.png');
                                                        background-size: contain;
                                                        background-repeat: no-repeat;
                                                        background-position: center;
                                                        border-radius: 50%;
                                                        border: 3px solid #3c8dbc;"
                                                 )
                                     )
                             ,column(width = 4
                                     ,align = "center"
                                     ,actionButton(inputId = "Home_to_load_datatable",
                                                 label = "",
                                                 style = "display:block;
                                                        height: 200px;
                                                        width: 200px;
                                                        font-size: 22px;
                                                        color: #fff;
                                                        background-color: #337ab7;
                                                        background: url('ImportDatafile.png');
                                                        background-size: contain;
                                                        background-repeat: no-repeat;
                                                        background-position: center;
                                                        border-radius: 50%;
                                                        border: 3px solid #3c8dbc;"
                                                 )
                                     )
                             )

                    
)