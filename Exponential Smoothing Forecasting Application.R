# =========================================================
# APLIKASI PERAMALAN DENGAN EXPONENTIAL SMOOTHING
# =========================================================

options(warn = -1)

# Library
library(shiny)
library(shinydashboard)
library(forecast)
library(ggplot2)
library(shinycssloaders)
library(readxl)
library(writexl)

# =========================================================
# USER INTERFACE
# =========================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    titleWidth = 300,
    title = "Exponential Smoothing"
  ),
  
  dashboardSidebar(
    width = 320,
    
    sidebarMenu(
      menuItem("Home", tabName = "tab_home", icon = icon("home")),
      menuItem("Deskripsi Data", tabName = "tab_desc", icon = icon("table")),
      menuItem("Dekomposisi Data", tabName = "tab_decomp", icon = icon("scissors")),
      menuItem("Analisis Peramalan", tabName = "tab_forecast", icon = icon("line-chart"))
    ),
    
    tags$hr(),
    
    fileInput("file1", "Unggah Data (Excel)", accept = ".xlsx"),
    helpText("Pastikan data dengan nama kolom (Value)!"),
    
    selectInput(
      "method",
      "Pilih Metode:",
      choices = c(
        "Simple Exponential Smoothing" = "ses",
        "Holt's Method (Trend)" = "holt",
        "Holt-Winters Additive" = "hw_add",
        "Holt-Winters Multiplicative" = "hw_mult"
      )
    ),
    
    numericInput(
      "ts_frequency",
      "Periode Time Series Data:",
      value = 12,
      min = 1
    ),
    
    checkboxInput("auto_param", "Optimalisasi Otomatis (Auto)", value = FALSE),
    
    conditionalPanel(
      condition = "input.auto_param == false",
      
      sliderInput("alpha", "Alpha (Level):", min = 0.01, max = 1, value = 0.5),
      
      conditionalPanel(
        condition = "input.method == 'holt' || input.method == 'hw_add' || input.method == 'hw_mult'",
        sliderInput("beta", "Beta (Trend):", min = 0.01, max = 1, value = 0.05)
      ),
      
      conditionalPanel(
        condition = "input.method == 'hw_add' || input.method == 'hw_mult'",
        sliderInput("gamma", "Gamma (Seasonal):", min = 0.01, max = 1, value = 0.3)
      )
    ),
    
    numericInput("h_period", "Periode Peramalan:", value = 12, min = 1),
    
    br(),
    downloadButton(
      "downloadForecast",
      label = tagList(tags$b("Download Hasil Peramalan"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        #downloadForecast {
          font-size: 16px !important;
          font-weight: 700 !important;
          color: #111111 !important;
          padding: 10px 16px !important;
        }

        #downloadForecast b,
        #downloadForecast strong,
        #downloadForecast span {
          font-weight: 700 !important;
          color: #111111 !important;
        }

        #downloadForecast.disabled,
        #downloadForecast[disabled] {
          opacity: 1 !important;
          color: #111111 !important;
        }
      "))
    ),
    
    tabItems(
      
      # =====================================================
      # HOME
      # =====================================================
      tabItem(
        tabName = "tab_home",
        
        fluidRow(
          box(
            width = 12,
            status = "primary",
            solidHeader = FALSE,
            br(),
            h1("Exponential Smoothing Application",
               align = "center",
               style = "font-size: 38px; font-weight: 700; margin-bottom: 8px;"),
            h3("Aplikasi Peramalan Data Time Series",
               align = "center",
               style = "font-size: 18px; color: #666666; margin-top: 0px;"),
            br()
          )
        ),
        
        fluidRow(
          box(
            title = "Informasi Identitas",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            p("Nama : Najwa Rizky Anggita", style = "font-size: 16px;"),
            p("Departemen Statistika", style = "font-size: 16px;"),
            p("Fakultas Sains dan Matematika", style = "font-size: 16px;"),
            p("Universitas Diponegoro", style = "font-size: 16px;"),
            p("Tahun 2026", style = "font-size: 16px;")
          ),
          
          box(
            title = "Deskripsi Singkat Aplikasi",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            
            p("Aplikasi ini dikembangkan sebagai media analisis peramalan data time series dengan memanfaatkan beberapa model Exponential Smoothing sesuai karakteristik data.",
              style = "font-size: 16px; text-align: justify;"),
            
            p("Metode yang disediakan dalam aplikasi ini meliputi:",
              style = "font-size: 16px;"),
            tags$ul(
              tags$li("Simple Exponential Smoothing", style = "font-size: 16px;"),
              tags$li("Holt Method", style = "font-size: 16px;"),
              tags$li("Holt-Winters Additive", style = "font-size: 16px;"),
              tags$li("Holt-Winters Multiplicative", style = "font-size: 16px;")
            ),
            
            p("Selain itu, aplikasi ini dilengkapi dengan beberapa fasilitas pendukung, antara lain:",
              style = "font-size: 16px;"),
            tags$ul(
              tags$li("Input data time series dari file Excel", style = "font-size: 16px;"),
              tags$li("Pengaturan frekuensi data dan horizon peramalan", style = "font-size: 16px;"),
              tags$li("Visualisasi hasil dekomposisi dan peramalan", style = "font-size: 16px;"),
              tags$li("Informasi parameter model dan evaluasi akurasi", style = "font-size: 16px;"),
              tags$li("Fitur unduh hasil peramalan", style = "font-size: 16px;")
            )
          )
        )
      ),
      
      # =====================================================
      # DESKRIPSI DATA
      # =====================================================
      tabItem(
        tabName = "tab_desc",
        
        fluidRow(
          valueBoxOutput("min_box", width = 4),
          valueBoxOutput("max_box", width = 4),
          valueBoxOutput("mean_box", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Summary Data",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("summary_text")
          )
        )
      ),
      
      # =====================================================
      # DEKOMPOSISI DATA
      # =====================================================
      tabItem(
        tabName = "tab_decomp",
        
        fluidRow(
          box(
            title = "Dekomposisi Data",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            withSpinner(plotOutput("decompPlot", height = 400))
          )
        )
      ),
      
      # =====================================================
      # ANALISIS PERAMALAN
      # =====================================================
      tabItem(
        tabName = "tab_forecast",
        
        fluidRow(
          box(
            title = "Hasil Peramalan",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            withSpinner(plotOutput("forecastPlot", height = 400))
          )
        ),
        
        fluidRow(
          valueBoxOutput("rmse_box", width = 4),
          valueBoxOutput("mae_box", width = 4),
          valueBoxOutput("mape_box", width = 4)
        ),
        
        fluidRow(
          valueBoxOutput("alpha_box", width = 4),
          valueBoxOutput("beta_box", width = 4),
          valueBoxOutput("gamma_box", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Ringkasan Hasil Model Exponential Smoothing",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("model_summary")
          )
        ),
        
        fluidRow(
          box(
            title = "Tabel Hasil Peramalan",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            tableOutput("forecast_table")
          )
        )
      )
    )
  )
)

# =========================================================
# SERVER
# =========================================================
server <- function(input, output, session) {
  
  data_raw <- reactive({
    req(input$file1)
    
    df <- read_xlsx(input$file1$datapath)
    
    validate(
      need("Value" %in% names(df), "File Excel harus memiliki kolom bernama 'Value'.")
    )
    
    validate(
      need(is.numeric(df$Value), "Kolom 'Value' harus berupa data numerik.")
    )
    
    df
  })
  
  data_ts <- reactive({
    req(data_raw())
    ts(data_raw()$Value, frequency = input$ts_frequency)
  })
  
  model_res <- reactive({
    req(data_ts())
    
    if (input$method %in% c("hw_add", "hw_mult") && input$ts_frequency <= 1) {
      return(NULL)
    }
    
    if (input$method == "hw_mult" && any(data_raw()$Value <= 0, na.rm = TRUE)) {
      stop("Model Holt-Winters Multiplicative hanya dapat digunakan jika semua data bernilai positif.")
    }
    
    a <- if (input$auto_param) NULL else input$alpha
    b <- if (input$auto_param) NULL else input$beta
    g <- if (input$auto_param) NULL else input$gamma
    
    if (input$method == "ses") {
      ses(data_ts(), alpha = a, h = input$h_period)
    } else if (input$method == "holt") {
      holt(data_ts(), alpha = a, beta = b, h = input$h_period)
    } else if (input$method == "hw_add") {
      hw(
        data_ts(),
        seasonal = "additive",
        alpha = a,
        beta = b,
        gamma = g,
        h = input$h_period
      )
    } else if (input$method == "hw_mult") {
      hw(
        data_ts(),
        seasonal = "multiplicative",
        alpha = a,
        beta = b,
        gamma = g,
        h = input$h_period
      )
    }
  })
  
  acc_res <- reactive({
    fit <- model_res()
    if (is.null(fit)) return(NULL)
    accuracy(fit)
  })
  
  param_res <- reactive({
    fit <- model_res()
    req(fit)
    
    has_beta  <- input$method %in% c("holt", "hw_add", "hw_mult")
    has_gamma <- input$method %in% c("hw_add", "hw_mult")
    
    if (!input$auto_param) {
      return(list(
        alpha = input$alpha,
        beta  = if (has_beta) input$beta else NA_real_,
        gamma = if (has_gamma) input$gamma else NA_real_
      ))
    }
    
    par_model <- tryCatch(fit$model$par, error = function(e) NULL)
    
    get_par <- function(nm) {
      if (!is.null(par_model) && nm %in% names(par_model)) {
        return(as.numeric(par_model[[nm]]))
      }
      
      alt <- tryCatch(fit$model[[nm]], error = function(e) NULL)
      if (!is.null(alt) && length(alt) == 1 && is.numeric(alt)) {
        return(as.numeric(alt))
      }
      
      return(NA_real_)
    }
    
    list(
      alpha = get_par("alpha"),
      beta  = if (has_beta) get_par("beta") else NA_real_,
      gamma = if (has_gamma) get_par("gamma") else NA_real_
    )
  })
  
  forecast_table_data <- reactive({
    fit <- model_res()
    req(fit)
    
    hasil <- data.frame(
      Periode = paste0("Periode_", 1:input$h_period),
      Forecast = round(as.numeric(fit$mean), 4)
    )
    
    if (!is.null(fit$lower)) {
      lower_df <- as.data.frame(round(fit$lower, 4))
      upper_df <- as.data.frame(round(fit$upper, 4))
      
      names(lower_df) <- paste0("Lower_", gsub("%", "", names(lower_df)))
      names(upper_df) <- paste0("Upper_", gsub("%", "", names(upper_df)))
      
      hasil <- cbind(hasil, lower_df, upper_df)
    }
    
    hasil
  })
  
  output$summary_text <- renderPrint({
    req(data_ts())
    cat("Jumlah Observasi          :", length(data_ts()), "\n")
    cat("Frekuensi Time Series     :", frequency(data_ts()), "\n\n")
    print(summary(as.numeric(data_ts())))
  })
  
  output$min_box <- renderValueBox({
    req(data_raw())
    valueBox(
      value = round(min(data_raw()$Value, na.rm = TRUE), 4),
      subtitle = "Nilai Minimum",
      icon = icon("arrow-down"),
      color = "aqua"
    )
  })
  
  output$max_box <- renderValueBox({
    req(data_raw())
    valueBox(
      value = round(max(data_raw()$Value, na.rm = TRUE), 4),
      subtitle = "Nilai Maximum",
      icon = icon("arrow-up"),
      color = "red"
    )
  })
  
  output$mean_box <- renderValueBox({
    req(data_raw())
    valueBox(
      value = round(mean(data_raw()$Value, na.rm = TRUE), 4),
      subtitle = "Nilai Rata-rata",
      icon = icon("calculator"),
      color = "green"
    )
  })
  
  output$decompPlot <- renderPlot({
    req(data_ts())
    
    validate(
      need(frequency(data_ts()) > 1, "Dekomposisi membutuhkan frekuensi time series lebih dari 1."),
      need(length(data_ts()) >= 2 * frequency(data_ts()),
           "Data minimal harus memuat 2 siklus penuh untuk dekomposisi.")
    )
    
    autoplot(decompose(data_ts())) +
      theme_minimal() +
      labs(title = "Plot Dekomposisi Data", x = "Time", y = "Value")
  })
  
  output$forecastPlot <- renderPlot({
    fit <- model_res()
    
    validate(
      need(!is.null(fit), "Model Holt-Winters memerlukan frekuensi time series lebih dari 1.")
    )
    
    autoplot(fit) +
      autolayer(fitted(fit), series = "Fitted") +
      theme_minimal() +
      labs(x = "Time", y = "Data") +
      theme(legend.position = "bottom")
  })
  
  output$rmse_box <- renderValueBox({
    acc <- acc_res()
    
    if (is.null(acc)) {
      return(valueBox("NA", "RMSE", icon = icon("warning"), color = "red"))
    }
    
    valueBox(
      value = round(acc[1, "RMSE"], 4),
      subtitle = "RMSE",
      icon = icon("bar-chart"),
      color = "red"
    )
  })
  
  output$mae_box <- renderValueBox({
    acc <- acc_res()
    
    if (is.null(acc)) {
      return(valueBox("NA", "MAE", icon = icon("warning"), color = "yellow"))
    }
    
    valueBox(
      value = round(acc[1, "MAE"], 4),
      subtitle = "MAE",
      icon = icon("line-chart"),
      color = "yellow"
    )
  })
  
  output$mape_box <- renderValueBox({
    acc <- acc_res()
    
    if (is.null(acc)) {
      return(valueBox("NA", "MAPE", icon = icon("warning"), color = "green"))
    }
    
    valueBox(
      value = paste0(round(acc[1, "MAPE"], 4), "%"),
      subtitle = "MAPE",
      icon = icon("percent"),
      color = "green"
    )
  })
  
  output$alpha_box <- renderValueBox({
    prm <- param_res()
    valueBox(
      value = ifelse(is.na(prm$alpha), "-", sprintf("%.4f", prm$alpha)),
      subtitle = "Alpha",
      icon = icon("sliders"),
      color = "purple"
    )
  })
  
  output$beta_box <- renderValueBox({
    prm <- param_res()
    valueBox(
      value = ifelse(is.na(prm$beta), "-", sprintf("%.4f", prm$beta)),
      subtitle = "Beta",
      icon = icon("long-arrow-up"),
      color = "teal"
    )
  })
  
  output$gamma_box <- renderValueBox({
    prm <- param_res()
    valueBox(
      value = ifelse(is.na(prm$gamma), "-", sprintf("%.4f", prm$gamma)),
      subtitle = "Gamma",
      icon = icon("refresh"),
      color = "olive"
    )
  })
  
  output$model_summary <- renderPrint({
    fit <- model_res()
    
    validate(
      need(!is.null(fit), "Model Holt-Winters memerlukan frekuensi time series lebih dari 1.")
    )
    
    print(summary(fit))
  })
  
  output$forecast_table <- renderTable({
    forecast_table_data()
  })
  
  output$downloadForecast <- downloadHandler(
    filename = function() {
      paste0("hasil_peramalan_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      write_xlsx(
        list("Hasil_Peramalan" = forecast_table_data()),
        path = file
      )
    }
  )
}

shinyApp(ui, server)