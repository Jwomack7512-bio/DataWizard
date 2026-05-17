
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# 
#  # SUBTAB: LinePlot
#  # LINEPLOT000
# 
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# #__________________________________________________________________________________________________________
# 
#updates filter_2 variable choices based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session, "lineplot_xvar", choices = input$main_column_select)
})

#updates filter_2 variable choices based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updatePickerInput(session,
                    "lineplot_yvar",
                    choices = input$main_column_select)
})

#changes xlabel for line plot to selected input
observeEvent(input$lineplot_xvar,{
  updateTextInput(session,
                  "line_xlabel",
                  label="X Label",
                  value=input$lineplot_factor_var)
})

#changes xlabel for line plot to selected input
observeEvent(input$lineplot_yvar,{
  updateTextInput(session,
                  "line_ylabel",
                  label="Y Label",
                  value='Values')
})

# gatherLinePlotData <- function(){
#   req(input$lineplot_yvar)
#   selectedData <- gather(select(df_to_use(), input$lineplot_xvar, input$lineplot_yvar), Variable, Value, -one_of(input$lineplot_xvar))
#   
# }

# #Renders the color panel for each different stratified categorical variable (each at varied distance color levels)
output$line_color_options_popdown <- renderUI({
  #if this require isn't here bad things happen but I think I need to change more
  lev <- sort(unique(gsub(" ", "_",gatherLinePlotData()$Variable)))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_line", numlev[i]),
                label=paste0("Line color: ", lev[i]),
                value=cols[i]
    )
  })
})

#This provides the dynamically allocated number of line type options for each variable in the line plots
output$line_type_options_popdown <- renderUI({
  #if this require isn't here bad things happen but I think I need to change more
  lev <- sort(unique(gsub(" ", "_",gatherLinePlotData()$Variable)))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    selectInput(inputId = paste0("line_type", numlev[i]),
                label=paste0("Line type: ", lev[i]),
                choices = c("solid" = "solid",
                            "Dashed" = "dashed",
                            "Dotted" = "dotted",
                            "Long Dash" = "longdash",
                            "Dot-Dash" = "dotdash"))
  })
})



#prints datat table out to text ouptut (will probably delete)
# output$test <- renderPrint({
#   print(head(gatherLinePlotData()))
# })

#this function talkes multiple inputs, and factors them into one column, creating a second column of corresponding groups
#groups are stored in variable :Variable, call with gatherLinePlotData()$Variable
#data stores in cariable: Value, called same way
gatherLinePlotData <- function(){
  req(input$lineplot_yvar)
  selectedData <- gather(select(df_to_use(), input$lineplot_xvar, input$lineplot_yvar), Variable, Value, -one_of(input$lineplot_xvar))
}

theme_output_line <- function(){
  if (input$theme_output_line=='gray'){
    theme_gray()}
  else if(input$theme_output_line=='bw'){
    theme_bw()}
  else if(input$theme_output_line=='linedraw'){
    theme_linedraw()}
  else if(input$theme_output_line=='light'){
    theme_light()}
  else if(input$theme_output_line=='minimal'){
    theme_minimal()}
  else if(input$theme_output_line=='classic'){
    theme_classic()}
  else if(input$theme_output_line=='void'){
    theme_void()}
  else if(input$theme_output_line=='dark'){
    theme_dark()}
}

plotLineplotInput <- function(){
  if (is.null(input$lineplot_yvar)) {
    g_line <- ggplot(data.frame())
  } else {
    selectedData <- gatherLinePlotData()
    numlev <- seq(length(unique(gatherLinePlotData()$Variable)))
    #create vector of cols for lines
    cols_line <- paste0("c(", paste0("input$cols_line", numlev, collapse=", "), ")")
    cols_line <-eval(parse(text=cols_line))
    
    #create vector of linetypes for lines
    type_line <-  paste0("c(", paste0("input$line_type", numlev, collapse=", "), ")")
    type_line <- eval(parse(text=type_line))
    #print(type_line)
    
    #ggplot function to print using geom_line
    g_line <- ggplot(selectedData, aes(x=selectedData[,1], y=Value, color=Variable)) +
      geom_line(aes(linetype=Variable),
                size=input$line_size_options) +
      scale_color_manual(name=input$line_legend_title,
                         values=cols_line) +
      scale_linetype_manual(name=input$line_legend_title,
                            values=type_line)
    
    if(input$line_show_dots){g_line <- g_line + geom_point()}
    else{g_line <- g_line}
    
    
    if(input$line_axis_confirm){
      g_line <- g_line + scale_x_continuous(limits=c(input$line_xaxis_min, input$line_xaxis_max)
                                            ,breaks = seq(from=input$line_xaxis_min, to=input$line_xaxis_max, by=input$line_xstep)) + 
        scale_y_continuous(limits=c(input$line_yaxis_min, input$line_yaxis_max)
                           ,breaks = seq(input$line_yaxis_min, input$line_yaxis_max, input$line_ystep)) 
    }else{g_line <- g_line}
  }
 
  if (is.null(input$lineplot_yvar)) {
    g_line <- g_line +
      #this adds title, xlabel, and ylabel to graph based upon text inputs
      labs(title = "Go to Inputs dropdown and select variable to plot") + 
      theme(plot.title = element_text(hjust = input$line_title_location, size = input$line_title_text_size)
            ,axis.title.x = element_text(hjust = input$line_xtitle_location, size = input$line_x_axis_title_size)
            ,axis.title.y = element_text(hjust = input$line_ytitle_location, size = input$line_y_axis_title_size)
      )
  } else {
    g_line <- g_line +
      #this adds title, xlabel, and ylabel to graph based upon text inputs
      labs(title = input$line_title,
           x = input$line_xlabel,
           y = input$line_ylabel) +
      #hjust is used to center the title, size is used to change the text size of the title
      theme_output_line() +
      theme(plot.title = element_text(hjust = input$line_title_location, size = input$line_title_text_size)
            ,legend.position = input$line_legend_position
            ,axis.title.x = element_text(hjust = input$line_xtitle_location, size = input$line_x_axis_title_size)
            ,axis.title.y = element_text(hjust = input$line_ytitle_location, size = input$line_y_axis_title_size)
            ,axis.text.x = element_text(size = input$line_x_axis_text_size)
            ,axis.text.y = element_text(size = input$line_y_axis_text_size)
      )
  }

  if (isTRUE(input$line_log_x)) g_line <- g_line + scale_x_log10()
  if (isTRUE(input$line_log_y)) g_line <- g_line + scale_y_log10()

  g_line
}

#create LinePlot using ggplot
output$LinePlot <- renderPlot({
  tryCatch({print(plotLineplotInput())}, error = function(e) {req(FALSE)})
})

output$downloadLine <- downloadHandler(
  filename = function(){
    paste(input$line_download_title, input$line_download_radiobuttons, sep="")
  },
  content = function(file){
    ggsave(file, plotLineplotInput())
  }
)