# =========================================================
# CONTRACT VALUE STRATIFIED SAMPLING – SHINY APP (AUDIT READY)
# =========================================================
options(shiny.launch.browser = TRUE)

library(shiny)
library(readxl)
library(dplyr)
library(writexl)
library(tools)

# -------------------------------
# UI
# -------------------------------
ui <- fluidPage(
  titlePanel("Contract Value Stratified Sampling – Audit Tool"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("officer", "Officer Name:", value = ""),
      fileInput(
        "file",
        "Upload Excel File (Sheet name: QLY)",
        accept = c(".xlsx", ".xls")
      ),
      actionButton("run", "Run Sampling"),
      br(), br(),
      downloadButton("download", "Download Excel Output")
    ),
    
    mainPanel(
      h4("Preview of Selected Samples (first 10 rows)"),
      tableOutput("preview"),
      br(),
      h4("Audit Log Preview (first 10 rows)"),
      tableOutput("audit_preview")
    )
  )
)

# -------------------------------
# SERVER
# -------------------------------
server <- function(input, output) {
  
  # Stratified sampling function
  stratified_sample <- function(df, seed = 12345) {
    set.seed(seed)
    result <- list()
    
    strata_list <- list(
      list(cond = df$`CONTRACT VALUE` <= 10000000, perc = 0.10, label = "CONTRACT <=1 Cr"),
      list(cond = df$`CONTRACT VALUE` > 10000000 & df$`CONTRACT VALUE` <= 20000000, perc = 0.50, label = "CONTRACT 1–2 Cr"),
      list(cond = df$`CONTRACT VALUE` > 20000000 & df$`CONTRACT VALUE` <= 50000000, perc = 0.50, label = "CONTRACT 2–5 Cr"),
      list(cond = df$`CONTRACT VALUE` > 50000000 & df$`CONTRACT VALUE` <= 150000000, perc = 1.0, label = "CONTRACT 5–15 Cr"),
      list(cond = df$`CONTRACT VALUE` > 150000000, perc = 1.0, label = "CONTRACT >15 Cr")
    )
    
    for (s in strata_list) {
      sub <- df[s$cond, ]
      if (nrow(sub) > 0) {
        n <- if (s$perc == 1) nrow(sub) else max(1, ceiling(nrow(sub) * s$perc))
        result[[length(result)+1]] <- if (s$perc < 1) {
          sub %>%
            slice_sample(n = n) %>%
            mutate(`Reason for Selection` = paste0(
              "Selected under ", s$label, ". ",
              s$perc*100, "% stratified random sampling applied. Sample size = ", n, " out of ", nrow(sub), "."
            ))
        } else {
          sub %>%
            mutate(`Reason for Selection` = paste0(
              "Selected under ", s$label, ". 100% check due to high financial value. All ", nrow(sub), " cases selected."
            ))
        }
      }
    }
    
    bind_rows(result)
  }
  
  # Main reactive processing
  results <- eventReactive(input$run, {
    req(input$file)
    officer_name <- input$officer
    
    qly <- read_excel(input$file$datapath, sheet = "QLY")
    
    # Convert CONTRACT VALUE to numeric
    qly$`CONTRACT VALUE` <- as.numeric(gsub(",", "", qly$`CONTRACT VALUE`))
    qly$DEPARTMENT <- toTitleCase(tolower(as.character(qly$DEPARTMENT)))
    
    departments <- unique(qly$DEPARTMENT)
    
    output_sheets <- list(QLY = qly)
    sample_list <- list()
    summary_list <- list()
    audit_entries <- list()
    
    for (dept in departments) {
      dept_data <- qly %>% filter(DEPARTMENT == dept) %>% arrange(desc(`CONTRACT VALUE`))
      output_sheets[[dept]] <- dept_data
      
      # Stratified sampling
      samp <- stratified_sample(dept_data)
      sample_list[[dept]] <- samp
      
      # Department summary
      dept_summary <- data.frame(
        DEPARTMENT = dept,
        Total_Vouchers = nrow(dept_data),
        Samples_Selected = nrow(samp),
        Maximum_CONTRACT = max(dept_data$`CONTRACT VALUE`, na.rm = TRUE),
        Total_CONTRACT_Value = sum(dept_data$`CONTRACT VALUE`, na.rm = TRUE)
      )
      summary_list[[dept]] <- dept_summary
      
      # Audit log
      strata <- c("<=1 Cr", "1-2 Cr", "2-5 Cr", "5-15 Cr", ">15 Cr")
      perc <- c(10, 50, 50, 100, 100)
      
      for (i in 1:5) {
        sub <- switch(i,
                      dept_data %>% filter(`CONTRACT VALUE` <= 10000000),
                      dept_data %>% filter(`CONTRACT VALUE` > 10000000 & `CONTRACT VALUE` <= 20000000),
                      dept_data %>% filter(`CONTRACT VALUE` > 20000000 & `CONTRACT VALUE` <= 50000000),
                      dept_data %>% filter(`CONTRACT VALUE` > 50000000 & `CONTRACT VALUE` <= 150000000),
                      dept_data %>% filter(`CONTRACT VALUE` > 150000000)
        )
        if (nrow(sub) > 0) {
          sample_count <- if (perc[i] == 100) nrow(sub) else max(1, ceiling(nrow(sub) * perc[i]/100))
          audit_entries[[length(audit_entries)+1]] <- data.frame(
            Run_Date = Sys.time(),
            Officer = officer_name,
            DEPARTMENT = dept,
            Stratum = strata[i],
            CONTRACT_Count = nrow(sub),
            Sampling_Percent = perc[i],
            Samples_Selected = sample_count
          )
        }
      }
    }
    
    output_sheets[["SAMPLE SELECTION"]] <- bind_rows(sample_list)
    output_sheets[["DEPARTMENT SUMMARY"]] <- bind_rows(summary_list)
    output_sheets[["AUDIT_LOG"]] <- bind_rows(audit_entries)
    
    output_sheets
  })
  
  # Preview tables
  output$preview <- renderTable({
    req(results())
    head(results()[["SAMPLE SELECTION"]], 10)
  })
  
  output$audit_preview <- renderTable({
    req(results())
    head(results()[["AUDIT_LOG"]], 10)
  })
  
  # Download handler
  output$download <- downloadHandler(
    filename = function() {
      paste0("Contract_Audit_Sampling_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")
    },
    content = function(file) {
      write_xlsx(results(), file)
    }
  )
}

# Launch Shiny app
shinyApp(ui = ui, server = server)
