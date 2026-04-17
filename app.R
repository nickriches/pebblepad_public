
# === APP VERSION INFO ===
# Version: app_v23_2024-12-10
# Last working: 2024-12-10
# Frozen package versions in renv.lock
# ========================

if (file.exists("renv/activate.R")) source("renv/activate.R")

library(stringi)

library(shiny)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(htmltools)
library(DT)
library(bslib)

cat("=== Package Versions ===\n")
cat("stringi:", as.character(packageVersion("stringi")), "\n")
cat("shiny:", as.character(packageVersion("shiny")), "\n")
cat("DT:", as.character(packageVersion("DT")), "\n")
cat("=======================\n\n")

# When everything works, snapshot it
# renv::snapshot()
# When disaster strikes restore to last known good state
# renv::restore()

# Key functions ----

replace_triple_dots_numbers = function(x){
  return(str_replace_all(x, "[\x2e\x2e\x2e][0-9]*", ""))
}

has_forward_slash = function(x){
  return(str_detect(x, "/"))
}


# convert_date_to_iso = function(x){
#   if (identical(nchar(x), integer(0))) return = NA
#   else if (is.na(x)) return = NA
#   else if (nchar(x) >17) return = NA
#   else if (nchar(x) <= 17) return = as.character(strptime(x, format="%d %b %Y %H:%M", tz="GMT"))
#   else return = NA
#   return(return)
# }

convert_date_to_iso = function(x) {
  if (is.na(x) || identical(nchar(x), integer(0))) return(NA)
  n <- nchar(x)
  if (n > 17) return(NA)
  # Try with time first
  result <- strptime(x, format = "%d %b %Y %H:%M", tz = "GMT")
  # If that failed, try date only and default to midnight
  if (is.na(result)) {
    result <- strptime(x, format = "%d %b %Y", tz = "GMT")
  }
  if (is.na(result)) return(NA)
  as.character(result)
}

remove_email = function(x){
  return(str_replace_all(x, "Email_", ""))
}


# Workaround for Chromium Issue 468227 from https://forum.posit.co/t/shinylive-download-works-with-firefox-fails-on-chrome/198542
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}


# Safe render datatable
# safeRenderDataTable <- function(expr, friendly_message = "Unable to generate table. Have you ticked the course checkbox?") {
#   DT::renderDataTable({
#     tryCatch(
#       expr,
#       error = function(e) data.frame(Message = friendly_message)
#     )
#   })
# }

ui <- page_fluid( # UI specificiation
  
  theme = bs_theme(bootswatch = "cerulean"),
  navbarPage("🧭 Pebble Pad Explorer", # navbarPage Pebble Pad Explorer ----
             tabPanel("Enter data",
                      fluidRow(
                        column(3, checkboxInput("tlr", "Truncate long responses", TRUE)
                        ),
                        column(3, checkboxInput("cs", "Case sensitive search", TRUE)),
                        column(3, checkboxInput("ena", "Exclude Not Answered", FALSE)),
                        column(3, checkboxInput("ens", "Exclude No Submission", TRUE))
                      ),
                      
                      fluidRow(
                        column(3, fileInput("upload", NULL, accept = c(".csv", ".tsv"), multiple=TRUE)),
                        column(3, downloadButton("downloadData", "Download")),
                        column(3, uiOutput("select_student_tab1")),
                        column(3, uiOutput("select_submission_tab1"))
                      ),
                      
                      dataTableOutput("dtable")
             ), # end of tabPanel
             
             
             tabPanel("Student reports", # tabPanel Student reports ----
                      
                      
                      fluidRow(
                        column(3, checkboxInput("incLab", "Sort by Label", FALSE)),
                        # column(3, checkboxInput("bbb", "Browser", FALSE))
                      ),
                      
                      uiOutput("acc_container"),
                      
                      fluidRow(
                        column(4, uiOutput("select_student_tab2")),
                        column(4, uiOutput("select_submission_tab2"))
                      ),
                      
                      br(),
                      
                      tabsetPanel(
                        tabPanel("Total reports per student", dataTableOutput("numReports")),
                        tabPanel("Reports with missing data", dataTableOutput("missingData"))
                      )
                      
                      
             ) # end of tab panel
             
  ) # End of navvarPage
) # End of fluidPage

server <- function(input, output, session) { # server ----
  
  
  df <- reactive({ # CREATE tab 1 df ----
    
    req(input$upload)
    
    # browser()
    
    file_names = input$upload$name[str_detect(input$upload$name, regex('workbook', ignore_case = TRUE))]
    data_paths = input$upload$datapath[str_detect(input$upload$name, regex('workbook', ignore_case = TRUE))]
    
    
    if (!identical(file_names, character(0))){
      
      for (i in 1:length(file_names)){
        
        if(tools::file_ext(file_names)[i] == "csv") df = vroom::vroom(data_paths[i], delim = ",")
        if(tools::file_ext(file_names)[i] == "tsv") df = vroom::vroom(data_paths[i], delim = "\t")
        
        
        for(x in 1:length(names(df))){ # pastes first row into variable name
          if(!is.na(df[1,x] == TRUE)){
            names(df)[x] = paste0(names(df)[x], " / ", df[1,x])
          }
        }
        
        names(df) = replace_triple_dots_numbers(names(df))
        
        replace_dash = function(x){
          return(str_replace_all(x, " -", " / ")) # NB not sure what character after dash is
        }
        
        names(df) = replace_dash(names(df))
        
        df = df[2:nrow(df), ]
        
        df$row = as.numeric(row.names(df))  
        df$`submission ID` = paste0(df$Submission, "-", df$row)
        
        names_to_num = max(str_count(names(df), " / ")) + 1
        
        field_seq = c("field1", "field2", "field3", "field4", "field5", "field6", "field7", "field8", "field9", "field10", "field11", "field12", "field13", "field14", "field15", "field16", "field17", "field18", "field19", "field20", "field21", "field22", "field23", "field24", "field25", "field26")
        
        names_to_seq = c()
        
        for(y in 1:names_to_num){
          names_to_seq = c(names_to_seq, field_seq[y])
        }
        
        df = pivot_longer(data = df,
                          cols = names(df)[has_forward_slash((names(df)))],
                          names_sep = " / ",
                          names_to = names_to_seq,
                          values_to = "response")
        
        df$filename = file_names[i]
        
        df %>% relocate(filename) -> df
        
        if(i == 1) df_result = df
        
        if(i > 1) df_result = bind_rows(df_result, df)
        
      }
      
      
      field_columns = names(df_result)[str_detect(names(df_result), "field")]
      
      df_result %>% mutate(combined_field_columns = paste(!!!rlang::syms(field_columns), sep = " - ")) -> df_result
      
      df_result$Submission = sapply(df_result$Submission, remove_email)  
      
      df_result <- df_result %>% relocate(response, .after = last_col())
      
      df_result$iso_date = sapply(df_result$response, convert_date_to_iso)
      
      df_result %>% group_by(`submission ID`) %>% fill(iso_date, .direction = "downup") %>% ungroup() -> df_result
      
      df_result$response_length = nchar(df_result$response)
      
      names(df_result)[names(df_result) == "# of last 31 days logged in"] <- "# 31d log"
      
    }
    
    
    
    # 
    # file_names = input$upload$name[str_detect(input$upload$name, regex('digitalsignature', ignore_case = TRUE))]
    # data_paths = input$upload$datapath[str_detect(input$upload$name, regex('digitalsignature', ignore_case = TRUE))]
    # 
    # 
    # if (!identical(file_names, character(0))){
    # 
    #     for (i in 1:length(file_names)){
    #       
    #       if(tools::file_ext(file_names)[i] == "csv") df = vroom::vroom(data_paths[i], delim = ",")
    #       if(tools::file_ext(file_names)[i] == "tsv") df = vroom::vroom(data_paths[i], delim = "\t")
    #       
    #       
    #       if(i == 1) df_result_sig = df
    #       
    #       if(i > 1) df_result_sig = bind_rows(df_result_sig, df)
    #       
    #       df_result_sig = rename(df_result_sig, assessor_email = Email)
    #       
    #       
    #       df_result = left_join(df_result, df_result_sig, join_by(Username == `Publisher Username`, Submission == `Submission title`))
    #       
    #       na_to_dots <- function(x) ifelse(is.na(x),"...",x)
    #       df_result %>% mutate_if(.predicate = is.character,.funs = na_to_dots) -> df_result
    #         
    #       df_result$`Signed on CHAR` = as.character(df_result$`Signed on`)
    #     }
    #   
    # } # End of loop
    
    return(df_result)
    
    
  })
  
  
  output$downloadData <- downloadHandler(
    
    filename = function() {
      paste("PebblePadDownload_", now(), ".csv", sep="")
    },
    content = function(file) {
      write_csv(df(), file)
    }
  )
  
  
  # https://stackoverflow.com/questions/58526047/customizing-how-datatables-displays-missing-values-in-shiny
  
  output$dtable <- DT::renderDataTable({ # RENDER tab1 df ----
    
    req(df())
    
    df = df()
    
    df$row_num = as.numeric(row.names(df))
    df %>% relocate(row_num) -> df
    
    field_seq = c("field1", "field2", "field3", "field4", "field5", "field6", "field7", "field8", "field9", "field10", "field11", "field12", "field13", "field14", "field15", "field16", "field17", "field18", "field19", "field20", "field21", "field22", "field23", "field24", "field25", "field26")
    
    df <- df %>% relocate(Username, .before = everything())
    
    
    if (input$tlr == TRUE){
      columnDefsList = list(
        list(
          targets = which(names(df)=="response"),
          render = JS("$.fn.dataTable.render.ellipsis( 80, false )")
        ),
        list(
          targets = which(names(df)=="combined_field_columns"),
          render = JS("$.fn.dataTable.render.ellipsis( 20, false )")
        ),
        list(
          targets = which(names(df) %in% c("Workbook CSV", "response")),
          width = "300px"
        ),
        list(
          targets = which(names(df) %in% c("filename")),
          width = "200px"
        ),
        list(
          targets = which(names(df) %in% c(field_seq, "Submission", "submission ID", "field1", "field2", "field3", "field4", "field5", "iso_date")),
          width = "250px"
        )
      )
    }    
    
    
    if (input$tlr == FALSE){
      columnDefsList = list(
        list(
          targets = which(names(df)=="combined_field_columns"),
          render = JS("$.fn.dataTable.render.ellipsis( 20, false )")
        ),
        list(
          targets = which(names(df) %in% c("Workbook CSV", "response")),
          width = "300px"
        ),
        list(
          targets = which(names(df) %in% c("filename")),
          width = "500px"
        ),
        list(
          targets = which(names(df) %in% c(field_seq, "Submission", "submission ID", "field1", "field2", "field3", "field4", "field5", "iso_date")),
          width = "180px"
        )
      )
    }
    
    if (input$cs == TRUE){
      searchList =  list(regex = TRUE, caseInsensitive = FALSE)
    }
    
    if (input$cs == FALSE){
      searchList =  list(regex = TRUE, caseInsensitive = TRUE)
    }
    
    
    submission_ids = unique(df$`submission ID`)
    num_submission_ids = length(submission_ids)
    colours = c("white", "lightcyan", "lightyellow", "mintcream", "wheat", "lightblue", "mistyrose", "lavender", "pink", "khaki")
    colours = rep(colours, ceiling(num_submission_ids/10))
    colours = colours[1:num_submission_ids]
    
    # if(input$bbb == TRUE) browser() 
    
    student = input$select_student_tab1 # select_student ----
    if(!is.null(student)){ 
      if(student != ""){
        df %>% filter(Email == student) -> df
      }
    }
    
    submission = input$select_submission_tab1 # select_student ----
    if(!is.null(submission)){ 
      if(submission != ""){
        df %>% filter(`submission ID` == submission) -> df
      }
    }
    
    if(input$ena == TRUE){
      df %>% 
        filter(df$response != "Not answered") ->
        df
    }
    
    if(input$ens == TRUE){
      df %>% 
        filter(df$Submission != "No submission") ->
        df
    }
    
    
    datatable(df,
              plugins = "ellipsis",
              extensions = c("FixedColumns", "FixedHeader"),
              filter = c("top"),
              # callback = JS(colour_no_response),
              options = list(
                lengthMenu = c(25,50,100,200,500,1000),
                pageLength = 500,
                fixedHeader = TRUE,
                scrollX = TRUE,
                autoWidth = TRUE,
                search = searchList,
                searchHighlight = TRUE,
                fixedColumns = list(leftColumns = 2),
                columnDefs = columnDefsList
              )
    ) %>% formatStyle(
      'submission ID',
      target = 'row',
      backgroundColor = styleEqual(submission_ids, colours)
    ) %>%
      formatStyle(names(df),  # column name
                  backgroundColor = styleEqual("Not answered", "#ffff00")) 
    
    
  })
  
  df_tab2 <- reactive({ # CREATE df_tab2 ----
    
    df = df()
    
    # browser()
    
    # if(input$bbb == TRUE) browser()
    
    submissions = c(input$submission_type_1, input$submission_type_2, input$submission_type_3, input$submission_type_4, input$submission_type_5, input$submission_type_6, input$submission_type_7, input$submission_type_8, input$submission_type_9, input$submission_type_10)
    `%nin%` <- Negate(`%in%`)
    submissions = submissions[submissions %nin% c("")] # List of all submission types
    
    field_columns = c(input$select_field1, input$select_field2, input$select_field3, input$select_field4, input$select_field5, input$select_field6, input$select_field7, input$select_field8, input$select_field9, input$select_field10)
    field_columns = field_columns[field_columns %nin% c("")] 
    field_columns_posn = match(field_columns, names(df)) # Turns field columns into number
    
    value_columns = c(input$select_field1_value, input$select_field2_value, input$select_field3_value, input$select_field4_value, input$select_field5_value, input$select_field6_value, input$select_field7_value, input$select_field8_value, input$select_field9_value, input$select_field10_value)
    value_columns = value_columns[value_columns %nin% c("")] 
    value_columns_posn = match(value_columns, names(df)) # Turns value columns into number
    
    labels = c(input$submission_1_label, input$submission_2_label, input$submission_3_label, input$submission_4_label, input$submission_5_label, input$submission_6_label, input$submission_7_label, input$submission_8_label, input$submission_9_label, input$submission_10_label)
    labels = labels[labels %nin% c("")]
    
    for(i in 1:length(field_columns)){
      
      if(i == 1){
        # Filter submissions so they contain the `submissions` string
        df_1 = filter(df, grepl(submissions[i], df$Submission))
        # Create submissions_search_string variable
        df_1 %>%
          mutate(label_row = as.numeric(grepl(labels[i], df_1[[field_columns[i]]]))) %>% # 1 if label occurs in field_column
          mutate(label = case_when(label_row == 1 ~ df_1[[value_columns_posn[i]]],
                                   TRUE ~ NA)) %>% # creates label variable
          group_by(`submission ID`) %>% # fills in NA values (grouped by Submission)
          fill(label, .direction = "downup") %>% 
          ungroup() %>% 
          mutate(`Submission type` = submissions[i]) %>%
          mutate(answered = as.numeric(df_1$response != "Not answered")) %>%
          mutate(answered = replace_na(answered, 0)) -> # need to get rid of NAs
          df_1
        
        if(length(field_columns) == 1) df_result = df_1
      }
      
      if(i > 1){
        # Filter submissions so they contain the `submissions` string
        df_gt_1 = filter(df, grepl(submissions[i], df$Submission))
        # Create submissions_search_string variable
        df_gt_1 %>%
          mutate(label_row = as.numeric(grepl(labels[i], df_gt_1[[field_columns[i]]]))) %>% # 1 if label occurs in field_column
          mutate(label = case_when(label_row == 1 ~ df_gt_1[[value_columns_posn[i]]],
                                   TRUE ~ NA)) %>% # creates label variable
          group_by(`submission ID`) %>% # fills in NA values (grouped by Submission)
          fill(label, .direction = "downup") %>% 
          ungroup() %>% 
          mutate(`Submission type` = submissions[i]) %>% 
          mutate(answered = as.numeric(df_gt_1$response != "Not answered")) %>%
          mutate(answered = replace_na(answered, 0)) -> # need to get rid of NAs
          df_gt_1
        # And bind...
        if(i == 2) df_result = rbind(df_1, df_gt_1)
        if(i > 2) df_result = rbind(df_result, df_gt_1)
        
      }
      
    }
    
    return(df_result)
    
  })  
  
  
  
  output$numReports <- renderDataTable({ # RENDER tab 2 table 1 ----
    
    
    # browser()
    
    if (input$bbb == TRUE) browser()
    
    # try catch statement ####
    tryCatch(
      {
        ##########################
        
        req(df_tab2(), cancelOutput = TRUE)
        
        df = df_tab2()
        
        # df = read_csv("PebblePadDownload_2025-12-10 15_34_23.670705.csv")
        
        student = input$select_student_tab2 # select_student ----
        if(!is.null(student)){ 
          if(student != ""){
            df %>% filter(Email == student) -> df
          }
        }
        
        submission = input$select_submission_tab2 # select_submission ----
        if(!is.null(submission)){ 
          if(submission != ""){
            df %>% filter(`submission ID` == submission) -> df
          }
        }
        
        # if(input$browser == TRUE) browser()
        
        if(input$incLab == FALSE){
          
          df %>%
            group_by(Email, `Submission type`, `submission ID`) %>%
            summarise(perc_complete = mean(answered)) %>% 
            mutate(contains_not_answered = ifelse(perc_complete < 1, 1, 0)) %>% 
            group_by(Email, `Submission type`) %>%
            summarise(`Total submissions` = n_distinct(`submission ID`),
                      `Partial submissions` = sum(contains_not_answered)) %>% 
            mutate(`Complete submissions` = `Total submissions` - `Partial submissions`) %>% 
            select(-`Total submissions`) ->
            df
          
          df %>% 
            pivot_wider(names_from = "Submission type",
                        values_from = c(`Complete submissions`, `Partial submissions`),
                        names_sort = FALSE,
                        names_vary = "slowest",
                        names_glue = "{`Submission type`} - {.value}") ->
            df
          
          return(
            datatable(df,
                      rownames = FALSE,
                      plugins = "ellipsis",
                      extensions = c("FixedColumns", "FixedHeader"),
                      filter = c("top"),
                      options = list(
                        lengthMenu = c(25,50,100,200,500,1000),
                        pageLength = 500,
                        fixedColumns = list(leftColumns = 1),
                        fixedHeader = TRUE,
                        scrollX = TRUE,
                        autoWidth = FALSE,
                        searchHighlight = TRUE,
                        # fixedColumns = list(leftColumns = 1),
                        # list(width = '50px', targets = 0),  # Set fixed width for row numbers
                        list(width = '100px', targets = "_all", except = 0),  # Apply to data columns only
                        initComplete = JS(
                          "function(settings, json) {",
                          "  $(this.api().table().header()).css({'width': '100%'});",
                          "  this.api().columns.adjust();",
                          "}"
                        )                
                      )
            )
          )
        }
        
        
        if(input$incLab == TRUE){
          
          df %>%
            group_by(Email, `Submission type`, `submission ID`, label) %>%
            summarise(perc_complete = mean(answered)) %>% 
            mutate(contains_not_answered = ifelse(perc_complete < 1, 1, 0)) %>% 
            group_by(Email, `Submission type`, label) %>%
            summarise(`Total submissions` = n_distinct(`submission ID`),
                      `Partial submissions` = sum(contains_not_answered)) %>% 
            mutate(`Complete submissions` = `Total submissions` - `Partial submissions`) %>% 
            select(-`Total submissions`) ->
            df
          
          df %>% 
            pivot_wider(names_from = c("Submission type", "label"),
                        values_from = c(`Complete submissions`, `Partial submissions`),
                        names_sort = FALSE,
                        names_vary = "slowest",
                        names_glue = "{`Submission type`}_{label} _ {.value}") ->
            df
          
          # define ID column (because you check !is.null(id))
          id <- names(df)[1]       
          id_label <- id
          
          # detect how many "_" appear in the column names
          cols <- names(df)[-1]   # exclude ID column
          max_levels <- max(str_count(cols, "_")) + 1
          
          # create names: L1, L2, ..., LN
          level_names <- paste0("L", seq_len(max_levels))
          
          # split dynamically into L1, L2, ..., LN
          header_info <- data.frame(col = cols) %>%
            separate(col, into = level_names, sep = "_", fill = "right", remove = FALSE)
          
          # For each level compute the number of columns under each group
          colspan_info <- map(seq_len(max_levels), function(level) {
            grp_vars <- level_names[1:level]
            header_info %>%
              group_by(across(all_of(grp_vars))) %>%
              summarise(n = n(), .groups = "drop")
          })
          
          # this was the broken bit — lvl_names does not exist
          make_header_row <- function(level) {
            info <- colspan_info[[level]]
            grp_var <- level_names[level]   # FIXED
            
            if (!is.null(id) && level == 1) {
              # include ID column on the left
              c(
                list(tags$th(rowspan = max_levels, id_label)),
                lapply(seq_len(nrow(info)), function(i) {
                  tags$th(
                    colspan = info$n[i],
                    info[[grp_var]][i],
                    style = "text-align:left; padding-left:4px;"
                  )
                })
              )
            } else {
              lapply(seq_len(nrow(info)), function(i) {
                tags$th(
                  colspan = info$n[i],
                  info[[grp_var]][i],
                  style = "text-align:left; padding-left:4px;"
                )
              })
            }
          }
          
          # Build all header levels
          header_rows <- lapply(seq_len(max_levels), make_header_row)
          
          # Build the HTML container
          container <- tags$table(
            class = "display",
            tags$thead(
              lapply(header_rows, function(row) do.call(tags$tr, row))
            )
          )
          
          return(
            datatable(
              df,
              container = container,
              filter = "top",
              extensions = c("FixedColumns", "FixedHeader"),
              rownames = FALSE,
              options = list(pageLength = 500,
                             fixedColumns = list(leftColumns = 1),
                             lengthMenu = c(25,50,100,200,500,1000),
                             scrollX = TRUE,
                             fixedHeader = TRUE,
                             autoWidth = TRUE)
            )
          )
          
        }
        
        
        # Error message statement ##########
      },
      error = function(e) {
        validate("Unable to render table. Please choose option.")
      }
    )
    ####################
    
    
    
    
  })
  
  output$missingData <- renderDataTable({ # RENDER tab 2 table 2 ----
    
    # browser()
    
    if (input$bbb == TRUE) browser()
    
    # try catch statement ####
    tryCatch(
      {
        ##########################
        
        df = df_tab2()
        
        
        student = input$select_student_tab2 # select_student ----
        if(!is.null(student)){ 
          if(student != ""){
            df %>% filter(Email == student) -> df
          }
        }
        
        submission = input$select_submission_tab2 # select_submission ----
        if(!is.null(submission)){ 
          if(submission != ""){
            df %>% filter(`submission ID` == submission) -> df
          }
        }
        
        # Create string which lists fields not answered
        
        process_not_answered_string = function(x){
          dash_posn = str_locate(x, "-")[1]
          x = substr(x, dash_posn+1, nchar(x))
          x = str_replace(x, "- NA", "")
          x = trimws(x)
          return(x)
        }
        
        process_not_answered_string_vec <- Vectorize(process_not_answered_string)
        
        df$not_answered_string = ""
        df$not_answered_string[df$answered == 0] = process_not_answered_string_vec(df$combined_field_columns[df$answered == 0])
        
        if(input$incLab == FALSE){
          
          df %>%
            group_by(Email, `Submission type`, `submission ID`, label) %>%
            summarise(perc_complete = round(100 * mean(answered), 0),
                      `omitted fields` = stri_c(not_answered_string[not_answered_string != ""], collapse = " | ")) %>%
            # group_by(Email, `Submission type`) %>%
            arrange(desc(perc_complete)) ->
            df
          
        }
        
        if(input$incLab == TRUE){
          
          df %>%
            group_by(Email, `Submission type`, `submission ID`, label) %>%
            summarise(
              perc_complete = round(100 * mean(answered), 0),
              `omitted fields` = stri_c(not_answered_string[not_answered_string != ""], collapse = " | ")
            ) %>%
            arrange(
              Email,
              `Submission type`,
              # `submission ID`,
              label,
              desc(perc_complete)
            ) -> df
          
        }
        
        columnDefsList = list(
          list(
            targets = which(names(df)=="omitted fields"),
            render = JS("$.fn.dataTable.render.ellipsis( 80, false )")
          )
        )
        
        email_ids = unique(df$`Email`)
        num_emails = length(email_ids)
        colours = c("white", "lightcyan", "lightyellow", "mintcream", "wheat", "lightblue", "mistyrose", "lavender", "pink", "khaki")
        colours = rep(colours, ceiling(num_emails/10))
        colours = colours[1:num_emails]
        
        
        datatable(df,
                  plugins = "ellipsis",
                  extensions = c("FixedColumns", "FixedHeader"),
                  filter = c("top"),
                  options = list(
                    lengthMenu = c(25,50,100,200,500,1000),
                    pageLength = 500,
                    fixedHeader = TRUE,
                    # pageLength = input$nrows,
                    scrollX = TRUE,
                    autoWidth = TRUE,
                    searchHighlight = TRUE,
                    columnDefs = columnDefsList
                  )
        ) %>% formatStyle(
          'Email',
          target = 'row',
          backgroundColor = styleEqual(email_ids, colours)
        )
        
        
        # Error message statement ##########
      },
      error = function(e) {
        validate("Unable to render table. Please choose option.")
      }
    )
    ####################
    
  })
  
  # Code for student search GUI ----
  
  shared <- reactiveValues(
    choices = NULL,
    selected = NULL
  )
  
  observeEvent(df(), {
    shared$choices <- sort(c("", unique(df()$Email)))
    shared$selected <- shared$choices[1]  # select first by default
  })
  
  output$select_student_tab1 <- renderUI({
    req(shared$choices)
    selectizeInput("select_student_tab1", "Select a student (🔗 across tabs)",
                   choices = shared$choices,
                   selected = shared$selected)
  })
  
  output$select_student_tab2 <- renderUI({
    req(shared$choices)
    selectizeInput("select_student_tab2", "Select a student (🔗 across tabs)",
                   choices = shared$choices,
                   selected = shared$selected)
  })
  
  observeEvent(input$select_student_tab1, { shared$selected <- input$select_student_tab1 })
  observeEvent(input$select_student_tab2, { shared$selected <- input$select_student_tab2 })
  
  observe({
    req(shared$choices)
    updateSelectizeInput(session, "select_student_tab1",
                         choices = shared$choices, selected = shared$selected)
    updateSelectizeInput(session, "select_student_tab2",
                         choices = shared$choices, selected = shared$selected)
  })
  
  
  # Code for submission search GUI ----
  
  shared2 <- reactiveValues(
    choices = NULL,
    selected = NULL
  )
  
  observeEvent(df(), {
    shared2$choices <- sort(c("", unique(df()$`submission ID`)))
    shared2$selected <- shared2$choices[1]  # select first by default
  })
  
  output$select_submission_tab1 <- renderUI({
    req(shared2$choices)
    selectizeInput("select_submission_tab1", "Select a submission (🔗 across tabs)",
                   choices = shared2$choices,
                   selected = shared2$selected)
  })
  
  output$select_submission_tab2 <- renderUI({
    req(shared2$choices)
    selectizeInput("select_submission_tab2", "Select a submission (🔗 across tabs)",
                   choices = shared2$choices,
                   selected = shared2$selected)
  })
  
  observeEvent(input$select_submission_tab1, { shared2$selected <- input$select_submission_tab1 })
  observeEvent(input$select_submission_tab2, { shared2$selected <- input$select_submission_tab2 })
  
  observe({
    req(shared2$choices)
    updateSelectizeInput(session, "select_submission_tab1",
                         choices = shared2$choices, selected = shared2$selected)
    updateSelectizeInput(session, "select_submission_tab2",
                         choices = shared2$choices, selected = shared2$selected)
  })
  
  
  
  #  Update fields in accordion ----
  

  
  
  search_term <- reactive({
    input$search_term
  })
  
  select_student <- reactive({
    input$select_student
  })
  
  # Accordion renderUI
  
  output$acc_container <- renderUI({
    
    field_choices <- sort(c("", "response", names(df())[grepl("field", names(df()))]))  
    
    accordion(
      id = "myAccordion",
      open = FALSE,
      fill = TRUE,
      accordion_panel("Variables",
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 1 FILTER:", value = "", inputId = "submission_type_1")
                        ),
                        column(3, textInput(label = "Sub.Type 1 LABEL: when this string", value = "", inputId = "submission_1_label")),
                        column(3, selectizeInput("select_field1", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field1_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 2 FILTER:", value = "", inputId = "submission_type_2")
                        ),
                        column(3, textInput(label = "Sub.Type 2 LABEL: when this string", value = "", inputId = "submission_2_label")),
                        column(3, selectizeInput("select_field2", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field2_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 3 FILTER:", value = "", inputId = "submission_type_3")
                        ),
                        column(3, textInput(label = "Sub.Type 3 LABEL: when this string", value = "", inputId = "submission_3_label")),
                        column(3, selectizeInput("select_field3", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field3_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 3 FILTER:", value = "", inputId = "submission_type_3")
                        ),
                        column(3, textInput(label = "Sub.Type 3 LABEL: when this string", value = "", inputId = "submission_3_label")),
                        column(3, selectizeInput("select_field3", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field3_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 4 FILTER:", value = "", inputId = "submission_type_4")
                        ),
                        column(3, textInput(label = "Sub.Type 4 LABEL: when this string", value = "", inputId = "submission_4_label")),
                        column(3, selectizeInput("select_field4", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field4_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 5 FILTER:", value = "", inputId = "submission_type_5")
                        ),
                        column(3, textInput(label = "Sub.Type 5 LABEL: when this string", value = "", inputId = "submission_5_label")),
                        column(3, selectizeInput("select_field5", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field5_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 6 FILTER:", value = "", inputId = "submission_type_6")
                        ),
                        column(3, textInput(label = "Sub.Type 6 LABEL: when this string", value = "", inputId = "submission_6_label")),
                        column(3, selectizeInput("select_field6", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field6_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 7 FILTER:", value = "", inputId = "submission_type_7")
                        ),
                        column(3, textInput(label = "Sub.Type 7 LABEL: when this string", value = "", inputId = "submission_7_label")),
                        column(3, selectizeInput("select_field7", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field7_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 8 FILTER:", value = "", inputId = "submission_type_8")
                        ),
                        column(3, textInput(label = "Sub.Type 8 LABEL: when this string", value = "", inputId = "submission_1_label")),
                        column(3, selectizeInput("select_field8", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field8_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 9 FILTER:", value = "", inputId = "submission_type_9")
                        ),
                        column(3, textInput(label = "Sub.Type 9 LABEL: when this string", value = "", inputId = "submission_9_label")),
                        column(3, selectizeInput("select_field9", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field9_value", "choose value from this field", choices = field_choices))
                      ),
                      fluidRow(
                        column(3, textInput(label = "Sub.Type 10 FILTER:", value = "", inputId = "submission_type_10")
                        ),
                        column(3, textInput(label = "Sub.Type 10 LABEL: when this string", value = "", inputId = "submission_10_label")),
                        column(3, selectizeInput("select_field10", "occurs in this field", choices = field_choices)),
                        column(3, selectizeInput("select_field10_value", "choose value from this field", choices = field_choices))
                      )
      ) # end of accordion panel
    ) # end of accordion
  })
  
  
}




shinyApp(ui, server)
