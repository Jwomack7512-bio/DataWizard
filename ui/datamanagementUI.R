#This tab corresponds to the "Data Management" Tab of the App
#-------------------------------------------------------------------------
#  Justin Womack
#  July 22, 2020
#  Last Update: May 16, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

TAB_DATAVIEW <- tabItem(tabName = "TAB_DATAVIEW",

  # ── Hidden: tabset1 replacement (server reads input$tabset1 for Edit/Create Variable) ──
  shinyjs::hidden(
    selectInput("tabset1", NULL,
                choices  = c("Data Source", "Filter", "Create Variable", "Edit", "Sort", "Download"),
                selected = "Filter")
  ),

  # ── Hidden: source compat inputs (df_join + join wizard depend on these) ──
  shinyjs::hidden(
    div(id = "dp_hidden_source_inputs",
      radioGroupButtons("db_or_dt", NULL,
                        choices = c("Connect Database", "Load Data Table"),
                        selected = "Load Data Table"),
      pickerInput("main_datatable_to_use", NULL,
                  choices = c("uploaded", "joined", "multiJoin"), selected = "joined"),
      pickerInput("table_from_uploaded_to_use", NULL, choices = c())
    )
  ),

  # ── Database override banner ─────────────────────────────────────────────
  uiOutput("dp_db_source_banner"),

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      actionButton("tb_data_source", HTML("<i class='fa fa-upload'></i> Data Source"),
                   class = "btn dp-tb-btn"),
      actionButton("tb_filter",      HTML("<i class='fa fa-filter'></i> Filter"),
                   class = "btn dp-tb-btn"),
      actionButton("tb_create_var",  HTML("<i class='fa fa-plus-circle'></i> Transform"),
                   class = "btn dp-tb-btn"),
      actionButton("tb_edit",        HTML("<i class='fa fa-pencil'></i> Edit / Convert"),
                   class = "btn dp-tb-btn"),
      actionButton("tb_sort",        HTML("<i class='fa fa-sort'></i> Sort"),
                   class = "btn dp-tb-btn"),
      div(class = "dp-toolbar-sep"),
      actionButton("tb_download",    HTML("<i class='fa fa-download'></i> Download"),
                   class = "btn dp-tb-btn")
    ),
    div(class = "dp-toolbar-right",
      actionButton("datamanagement_sendQuery",
                   HTML("<i class='fa fa-play'></i>&nbsp; Apply &amp; Preview"),
                   class = "btn btn-success dp-tb-apply",
                   style = "color:#fff;")
    )
  ),

  # ── Collapsible panels ────────────────────────────────────────────────────

  # DATA SOURCE panel
  div(id = "dp_panel_data_source", class = "dp-panel",
    div(class = "dp-panel-title", icon("upload"), " Data Source"),
    fluidRow(
      column(width = 5,
        bs_embed_tooltip(
          fileInput("datatable_in", "Upload a data file"),
          title = "Supported: .csv, .txt, .xls, .xlsx, .sav, .sas7bdat, .xpt",
          placement = "right"
        )
      ),
      column(width = 3,
        div(class = "dp-panel-note",
          icon("info-circle"),
          HTML(" For database data, use <strong>Load Database</strong> and click <strong>Send to Data Processing</strong>.")
        )
      ),
      column(width = 4,
        tags$details(
          tags$summary(class = "dp-advanced-toggle", icon("cog"), " Advanced Options"),
          div(class = "dp-advanced-body",
            checkboxInput("main_option_first_row_not_header", "No Header Row", FALSE),
            numericInput("main_option_skip_rows", "Skip Rows", 0, min = 0),
            selectInput("main_option_separator", "Column Separator (CSV/TXT)",
                        choices = c("Comma ( , )" = ",", "Semicolon ( ; )" = ";",
                                    "Tab" = "\t", "Pipe ( | )" = "|", "Space" = " "),
                        selected = ","),
            selectInput("main_option_encoding", "File Encoding (CSV/TXT)",
                        choices = c("UTF-8" = "UTF-8", "Latin-1" = "latin1", "UTF-16" = "UTF-16"),
                        selected = "UTF-8"),
            textInput("main_option_na_strings", "NA String(s) — comma-separated",
                      "NA", placeholder = "NA, N/A, ., -99")
          )
        )
      )
    ),
    div(class = "dp-column-select-row",
      pickerInput("main_column_select", "Columns to include:",
                  multiple = TRUE, options = list(`actions-box` = TRUE), choices = c())
    )
  ) %>% shinyjs::hidden(),

  # FILTER panel
  div(id = "dp_panel_filter", class = "dp-panel",
    div(class = "dp-panel-title", icon("filter"), " Filter Rows"),
    fluidRow(
      column(width = 3,
        pickerInput("FILTER_NUMBER_OPTIONS", "Number of filters to apply",
                    choices = c("No Filters","1","2","3","4","5","6","7","8"))
      ),
      column(width = 9,
        div(class = "dp-panel-note",
          icon("info-circle"),
          " Enable each filter row with the toggle, then set the column, condition, and value.",
          HTML("<br><small>To filter a date column, first convert it in the Edit panel.</small>")
        )
      )
    ),
    div(id = "filter_div_1",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_1","Filter 1",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_1","Variable",character())),
        column(width=2, pickerInput("filter_sym_1","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_1=='='||input.filter_sym_1=='>'||input.filter_sym_1=='<'||input.filter_sym_1=='!='",
            textInput("filter_text_1","Value","")),
          conditionalPanel("input.filter_sym_1=='between'||input.filter_sym_1=='!between'",
            textInput("filter_num_min_1","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_1=='between'||input.filter_sym_1=='!between'",
            textInput("filter_num_max_1","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_2",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_2","Filter 2",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_2","Variable",character())),
        column(width=2, pickerInput("filter_sym_2","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_2=='='||input.filter_sym_2=='>'||input.filter_sym_2=='<'||input.filter_sym_2=='!='",
            textInput("filter_text_2","Value","")),
          conditionalPanel("input.filter_sym_2=='between'||input.filter_sym_2=='!between'",
            textInput("filter_num_min_2","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_2=='between'||input.filter_sym_2=='!between'",
            textInput("filter_num_max_2","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_3",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_3","Filter 3",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_3","Variable",character())),
        column(width=2, pickerInput("filter_sym_3","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_3=='='||input.filter_sym_3=='>'||input.filter_sym_3=='<'||input.filter_sym_3=='!='",
            textInput("filter_text_3","Value","")),
          conditionalPanel("input.filter_sym_3=='between'||input.filter_sym_3=='!between'",
            textInput("filter_num_min_3","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_3=='between'||input.filter_sym_3=='!between'",
            textInput("filter_num_max_3","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_4",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_4","Filter 4",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_4","Variable",character())),
        column(width=2, pickerInput("filter_sym_4","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_4=='='||input.filter_sym_4=='>'||input.filter_sym_4=='<'||input.filter_sym_4=='!='",
            textInput("filter_text_4","Value","")),
          conditionalPanel("input.filter_sym_4=='between'||input.filter_sym_4=='!between'",
            textInput("filter_num_min_4","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_4=='between'||input.filter_sym_4=='!between'",
            textInput("filter_num_max_4","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_5",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_5","Filter 5",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_5","Variable",character())),
        column(width=2, pickerInput("filter_sym_5","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_5=='='||input.filter_sym_5=='>'||input.filter_sym_5=='<'||input.filter_sym_5=='!='",
            textInput("filter_text_5","Value","")),
          conditionalPanel("input.filter_sym_5=='between'||input.filter_sym_5=='!between'",
            textInput("filter_num_min_5","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_5=='between'||input.filter_sym_5=='!between'",
            textInput("filter_num_max_5","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_6",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_6","Filter 6",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_6","Variable",character())),
        column(width=2, pickerInput("filter_sym_6","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_6=='='||input.filter_sym_6=='>'||input.filter_sym_6=='<'||input.filter_sym_6=='!='",
            textInput("filter_text_6","Value","")),
          conditionalPanel("input.filter_sym_6=='between'||input.filter_sym_6=='!between'",
            textInput("filter_num_min_6","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_6=='between'||input.filter_sym_6=='!between'",
            textInput("filter_num_max_6","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_7",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_7","Filter 7",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_7","Variable",character())),
        column(width=2, pickerInput("filter_sym_7","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_7=='='||input.filter_sym_7=='>'||input.filter_sym_7=='<'||input.filter_sym_7=='!='",
            textInput("filter_text_7","Value","")),
          conditionalPanel("input.filter_sym_7=='between'||input.filter_sym_7=='!between'",
            textInput("filter_num_min_7","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_7=='between'||input.filter_sym_7=='!between'",
            textInput("filter_num_max_7","Upper Limit","")))
      )
    ) %>% shinyjs::hidden(),
    div(id = "filter_div_8",
      fluidRow(
        column(width=2,
          div(style="display:inline-block;vertical-align:top;padding-top:30px;",
            materialSwitch("filter_on_8","Filter 8",FALSE,status="primary"))),
        column(width=2, selectInput("filter_var_8","Variable",character())),
        column(width=2, pickerInput("filter_sym_8","Condition",c("=","!=","<",">","between","!between","remove NA"))),
        column(width=3,
          conditionalPanel("input.filter_sym_8=='='||input.filter_sym_8=='>'||input.filter_sym_8=='<'||input.filter_sym_8=='!='",
            textInput("filter_text_8","Value","")),
          conditionalPanel("input.filter_sym_8=='between'||input.filter_sym_8=='!between'",
            textInput("filter_num_min_8","Lower Limit",""))),
        column(width=3,
          conditionalPanel("input.filter_sym_8=='between'||input.filter_sym_8=='!between'",
            textInput("filter_num_max_8","Upper Limit","")))
      )
    ) %>% shinyjs::hidden()
  ) %>% shinyjs::hidden(),

  # TRANSFORM panel  (server checks input$tabset1 == "Create Variable")
  div(id = "dp_panel_create_var", class = "dp-panel",
    div(class = "dp-panel-title", icon("plus-circle"), " Transform — Add New Column"),
    fluidRow(
      column(width = 12,
        radioGroupButtons("mutate_radio_options", "Type:",
                          choices = c("Transformation" = "Transformations",
                                      "Conditional (if/then)" = "Conditional_mutate",
                                      "Multi-category Recode" = "Multiple_conditions",
                                      "Date Difference" = "Date_difference"),
                          status = "primary")
      )
    ),
    conditionalPanel("input.mutate_radio_options=='Transformations'",
      fluidRow(
        column(width=3,
          pickerInput("mutate_transformation_options","Transformation",
                      c("log(x)"="log","log(x+1)"="logp1","sqrt(x)"="sqrt","ax+b"="axpb"))),
        conditionalPanel("input.mutate_transformation_options=='log'",
          column(width=3, selectInput("mutate_trans_log","Column",character())),
          column(width=3, textInput("mutate_trans_log_name","New column name","",placeholder="e.g. log_weight"))),
        conditionalPanel("input.mutate_transformation_options=='logp1'",
          column(width=3, selectInput("mutate_trans_logp1","Column",character())),
          column(width=3, textInput("mutate_trans_logp1_name","New column name","",placeholder="e.g. log1p_count"))),
        conditionalPanel("input.mutate_transformation_options=='sqrt'",
          column(width=3, selectInput("mutate_trans_sqrt","Column",character())),
          column(width=3, textInput("mutate_trans_sqrt_name","New column name","",placeholder="e.g. sqrt_area"))),
        conditionalPanel("input.mutate_transformation_options=='axpb'",
          column(width=3, selectInput("mutate_trans_axpb","Column (x)",character())),
          column(width=3, textInput("mutate_trans_axpb_name","New column name","",placeholder="e.g. scaled_x")))
      ),
      conditionalPanel("input.mutate_transformation_options=='axpb'",
        fluidRow(
          column(width=2,offset=3, textInput("mutate_trans_axpb_a","a (multiplier)","")),
          column(width=2, textInput("mutate_trans_axpb_b","b (offset)",""))
        )
      ),
      conditionalPanel("input.mutate_transformation_options=='logp1'",
        fluidRow(
          column(width=3,
            checkboxInput("logp1_custom_input","Use custom offset instead of +1",FALSE)),
          conditionalPanel("input.logp1_custom_input",
            column(width=3, textInput("logp1_custom_input_value","Custom offset value","")))
        )
      )
    ),
    conditionalPanel("input.mutate_radio_options=='Conditional_mutate'",
      fluidRow(
        column(width=3,
          prettyCheckbox("mutate_conditMut_isChar","Condition is non-numeric",FALSE)),
        column(width=3, selectInput("conditional_mutate_var","Column to test",character())),
        column(width=2, pickerInput("conditional_mutate_condition","Condition",
                                   c("="="==","!="="!=","<"="<",">"=">"))),
        column(width=2, textInput("conditional_mutate_condition_text","Value to test against","")),
        column(width=2, textInput("conditional_mutate_name","New column name","",placeholder="e.g. group_flag"))
      ),
      fluidRow(
        column(width=3,offset=5, textInput("conditional_mutate_value_condit_true","Value if TRUE","")),
        column(width=3, textInput("conditional_mutate_value_condit_false","Value if FALSE",""))
      )
    ),
    conditionalPanel("input.mutate_radio_options=='Multiple_conditions'",
      fluidRow(
        column(width=4, selectInput("mutate_multicondit_select_column","Column to recode",character())),
        column(width=3,
          div(style="padding-top:20px;",
            actionButton("push_options_for_multiConditions","Load Values",
                         class="btn-primary",style="color:#fff")))
      ),
      hr(),
      fluidRow(
        column(width=4, uiOutput("multiple_outputs_select_colunms")),
        column(width=4, uiOutput("mulitple_outputs_categorical"))
      )
    ),
    conditionalPanel("input.mutate_radio_options=='Date_difference'",
      fluidRow(
        column(width=3, pickerInput("date1","First date column",c())),
        column(width=3, pickerInput("date2","Second date column",c())),
        column(width=3, textInput("date_difference_name","New column name","",placeholder="e.g. days_elapsed")),
        column(width=3,
          prettyRadioButtons("date_difference_units","Units",
                             c("auto","weeks","days","hours","mins")))
      ),
      p(class="dp-panel-note", icon("info-circle"), " Result = First column − Second column")
    )
  ) %>% shinyjs::hidden(),

  # EDIT panel  (server checks input$tabset1 == "Edit")
  div(id = "dp_panel_edit", class = "dp-panel",
    div(class = "dp-panel-title", icon("pencil"), " Edit / Convert"),
    radioGroupButtons("edit_radio_options", "Action:",
                      choices = c("Change a Value"="val_change","Convert Column Type"="num_2_char"),
                      status = "primary"),
    conditionalPanel("input.edit_radio_options=='val_change'",
      fluidRow(
        column(width=4, selectInput("data_edit_select_column","Column",character())),
        column(width=3, pickerInput("data_edit_select_value","Current value to replace",character())),
        column(width=3, textInput("data_edit_new_value","Replace with:",""))
      )
    ),
    conditionalPanel("input.edit_radio_options=='num_2_char'",
      radioButtons("edit_numChar_conversion_choice","Convert from:",
                   c("Numeric to Character"="num2char","Character to Numeric"="char2num",
                     "Convert to Date"="str2date")),
      fluidRow(
        column(width=3, selectInput("edit_data_column_to_convert_numChar","Column",character())),
        column(width=3,
          div(class="dp-type-display",
            tags$label("Current type:"),
            verbatimTextOutput("edit_typeofVar")))
      )
    )
  ) %>% shinyjs::hidden(),

  # SORT panel
  div(id = "dp_panel_sort", class = "dp-panel",
    div(class = "dp-panel-title", icon("sort"), " Sort Rows"),
    fluidRow(
      column(width=3,
        radioGroupButtons("ARRANGE_NUMBER_OPTIONS","Sort by:",
                          choices=c("One column"="One","Two columns"="Two"),
                          justified=TRUE,
                          checkIcon=list(yes=icon("ok",lib="glyphicon")))),
      column(width=1,
        div(style="padding-top:20px;",
          materialSwitch("arrange_on_1","On",FALSE,status="primary"))),
      column(width=3, selectInput("arrange1","First column",character())),
      column(width=2, div(style="padding-top:20px;", checkboxInput("desc1","Descending",FALSE))),
      div(id="sort_div",
        column(width=1,
          div(style="padding-top:20px;",
            materialSwitch("arrange_on_2","On",FALSE,status="primary"))),
        column(width=3, selectInput("arrange2","Second column",character())),
        column(width=2, div(style="padding-top:20px;", checkboxInput("desc2","Descending",FALSE)))
      ) %>% shinyjs::hidden()
    )
  ) %>% shinyjs::hidden(),

  # DOWNLOAD panel
  div(id = "dp_panel_download", class = "dp-panel",
    div(class = "dp-panel-title", icon("download"), " Download"),
    fluidRow(
      column(width=4,
        textInput("dataview_download_title","File name","",placeholder="Enter file name")),
      column(width=2,
        div(style="padding-top:25px;",
          downloadBttn("downloadData","Download CSV",style="unite",
                       color="primary",size="sm",block=FALSE,no_outline=FALSE))),
      column(width=3,
        div(style="padding-top:25px;",
          checkboxInput("dataview_table_bordered","Show bordered table in preview",FALSE)))
    )
  ) %>% shinyjs::hidden(),

  # ── Data Preview ──────────────────────────────────────────────────────────
  div(class = "dp-preview-header",
    div(class = "dp-preview-title", icon("table"), tags$strong(" Data Preview")),
    radioGroupButtons("dataView_type_of_view", NULL,
                      choices = c("Table"="DataView","Structure"="data_struc","Summary"="data_sum"),
                      checkIcon = list(yes = icon("ok", lib = "glyphicon")))
  ),
  hr(style="margin-top:6px;margin-bottom:8px;"),
  conditionalPanel("input.dataView_type_of_view=='DataView'",
    DT::dataTableOutput("dataview_output_DT_table")),
  conditionalPanel("input.dataView_type_of_view=='data_struc'",
    DT::dataTableOutput("dataview_output_dataTable_structure")),
  conditionalPanel("input.dataView_type_of_view=='data_sum'",
    div(class="dp-summary-label","Numerical Summary"),
    DT::dataTableOutput("dataview_output_data_summary"),
    div(class="dp-summary-label",style="margin-top:20px;","Categorical Summary"),
    DT::dataTableOutput("dataview_output_dataTable_text"))

) # end tabItem
