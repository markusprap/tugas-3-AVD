# Load required libraries
library(shiny)
library(plotly)
library(DT)
library(dplyr)
library(ggplot2)

# Load dataset cuaca
data_cuaca <- read.csv("waether.csv", stringsAsFactors = FALSE)

# Identifikasi kolom numerik untuk visualisasi
kolom_numerik <- names(data_cuaca)[sapply(data_cuaca, is.numeric)]

ui <- fluidPage(
  # Aplikasi styling
  theme = bslib::bs_theme(bootswatch = "flatly"),
  
  # Header aplikasi
  titlePanel(
    div(
      style = "text-align: center; padding: 20px;",
      h1("Aplikasi Visualisasi Data Cuaca Interaktif", 
         style = "color: #2C3E50; font-weight: bold;"),
    )
  ),
  
  # Sidebar untuk kontrol input
  sidebarLayout(
    sidebarPanel(
      width = 3,
      style = "background-color: #ECF0F1; padding: 20px; border-radius: 10px;",
      
      # ===== INPUT 1: Pilih Variabel =====
      h4("Pilih Variabel", style = "color: #2C3E50;"),
      selectInput(
        inputId = "variabel_x",
        label = "Variabel Sumbu X:",
        choices = kolom_numerik,
        selected = kolom_numerik[1]
      ),
      
      selectInput(
        inputId = "variabel_y",
        label = "Variabel Sumbu Y:",
        choices = kolom_numerik,
        selected = kolom_numerik[2]
      ),
      
      hr(style = "border-top: 2px solid #BDC3C7;"),
      
      # ===== INPUT 2: Pilih Jenis Plot =====
      h4("Pilih Jenis Visualisasi", style = "color: #2C3E50;"),
      radioButtons(
        inputId = "jenis_plot",
        label = NULL,
        choices = list(
          "Scatter Plot Interaktif" = "scatter",
          "Line Plot Interaktif" = "line",
          "Bar Plot Interaktif" = "bar",
          "Tabel Data" = "table"
        ),
        selected = "scatter"
      ),
      
      hr(style = "border-top: 2px solid #BDC3C7;"),
      
      # Informasi dataset
      h4("Informasi Dataset", style = "color: #2C3E50;"),
      p(paste("Total Baris:", nrow(data_cuaca)), style = "color: #34495E;"),
      p(paste("Total Kolom:", ncol(data_cuaca)), style = "color: #34495E;"),
      p("Dataset: waether.csv", style = "color: #34495E; font-style: italic;")
    ),
    
    # Main panel untuk output visualisasi
    mainPanel(
      width = 9,
      
      # Output plot atau tabel
      conditionalPanel(
        condition = "input.jenis_plot != 'table'",
        div(
          style = "background-color: white; padding: 20px; border-radius: 10px; box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
          plotlyOutput("plot_output", height = "600px")
        )
      ),
      
      conditionalPanel(
        condition = "input.jenis_plot == 'table'",
        div(
          style = "background-color: white; padding: 20px; border-radius: 10px; box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
          DTOutput("table_output")
        )
      ),
      
      br(),
      
      # Statistik deskriptif
      div(
        style = "background-color: #E8F6F3; padding: 15px; border-radius: 10px; margin-top: 20px;",
        h4("Statistik Deskriptif", style = "color: #16A085;"),
        verbatimTextOutput("statistik_output")
      )
    )
  ),
  
  # Footer
  hr(),
  div(
    style = "text-align: center; padding: 20px; color: #7F8C8D;",
    p(HTML("&copy; Markus Prap Kurniawan - 048397016")),
    p("Mata Kuliah: Analisis dan Visualisasi Data (STSI4204)")
  )
)

# Server logic

server <- function(input, output, session) {
  
  # Reactive expression untuk data yang akan divisualisasikan
  data_reactive <- reactive({
    data_cuaca %>%
      select(x = input$variabel_x, y = input$variabel_y) %>%
      filter(!is.na(x) & !is.na(y))  # Hapus missing values
  })
  
  # ===== OUTPUT 1: PLOT INTERAKTIF =====
  output$plot_output <- renderPlotly({
    
    df <- data_reactive()
    
    # Tentukan jenis plot berdasarkan input
    if (input$jenis_plot == "scatter") {
      # SCATTER PLOT INTERAKTIF
      plot_ly(
        data = df,
        x = ~x,
        y = ~y,
        type = "scatter",
        mode = "markers",
        marker = list(
          size = 10,
          color = ~y,
          colorscale = "Viridis",
          showscale = TRUE,
          colorbar = list(title = input$variabel_y)
        ),
        text = ~paste(
          "<b>", input$variabel_x, ":</b>", round(x, 2), "<br>",
          "<b>", input$variabel_y, ":</b>", round(y, 2)
        ),
        hoverinfo = "text"
      ) %>%
        layout(
          title = list(
            text = paste("Scatter Plot:", input$variabel_x, "vs", input$variabel_y),
            font = list(size = 18, color = "#2C3E50")
          ),
          xaxis = list(title = input$variabel_x, gridcolor = "#ECF0F1"),
          yaxis = list(title = input$variabel_y, gridcolor = "#ECF0F1"),
          plot_bgcolor = "#FAFAFA",
          paper_bgcolor = "white",
          hovermode = "closest"
        )
      
    } else if (input$jenis_plot == "line") {
      # LINE PLOT INTERAKTIF
      plot_ly(
        data = df,
        x = ~seq_along(x),  # Index sebagai sumbu X
        y = ~y,
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "#3498DB", width = 3),
        marker = list(size = 8, color = "#E74C3C"),
        text = ~paste(
          "<b>Index:</b>", seq_along(x), "<br>",
          "<b>", input$variabel_y, ":</b>", round(y, 2)
        ),
        hoverinfo = "text"
      ) %>%
        layout(
          title = list(
            text = paste("Line Plot:", input$variabel_y, "Over Time"),
            font = list(size = 18, color = "#2C3E50")
          ),
          xaxis = list(title = "Index / Waktu", gridcolor = "#ECF0F1"),
          yaxis = list(title = input$variabel_y, gridcolor = "#ECF0F1"),
          plot_bgcolor = "#FAFAFA",
          paper_bgcolor = "white",
          hovermode = "x"
        )
      
    } else if (input$jenis_plot == "bar") {
      # BAR PLOT INTERAKTIF
      # Kelompokkan data untuk bar plot (ambil rata-rata per 10 data points)
      df_grouped <- df %>%
        mutate(group = ceiling(row_number() / 10)) %>%
        group_by(group) %>%
        summarise(
          mean_x = mean(x, na.rm = TRUE),
          mean_y = mean(y, na.rm = TRUE),
          count = n()
        )
      
      plot_ly(
        data = df_grouped,
        x = ~group,
        y = ~mean_y,
        type = "bar",
        marker = list(
          color = ~mean_y,
          colorscale = "Portland",
          showscale = TRUE,
          colorbar = list(title = "Rata-rata")
        ),
        text = ~paste(
          "<b>Kelompok:</b>", group, "<br>",
          "<b>Rata-rata ", input$variabel_y, ":</b>", round(mean_y, 2), "<br>",
          "<b>Jumlah Data:</b>", count
        ),
        hoverinfo = "text"
      ) %>%
        layout(
          title = list(
            text = paste("Bar Plot: Rata-rata", input$variabel_y, "per Kelompok"),
            font = list(size = 18, color = "#2C3E50")
          ),
          xaxis = list(title = "Kelompok Data (per 10 baris)", gridcolor = "#ECF0F1"),
          yaxis = list(title = paste("Rata-rata", input$variabel_y), gridcolor = "#ECF0F1"),
          plot_bgcolor = "#FAFAFA",
          paper_bgcolor = "white"
        )
    }
  })
  
  # ===== OUTPUT 2: TABEL DATA =====
  output$table_output <- renderDT({
    datatable(
      data_cuaca,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        scrollY = "500px",
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel', 'pdf'),
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#3498DB', 'color': '#fff'});",
          "}"
        )
      ),
      class = 'cell-border stripe hover',
      rownames = FALSE,
      filter = 'top'
    ) %>%
      formatRound(columns = kolom_numerik, digits = 2)
  })
  
  # ===== OUTPUT 3: STATISTIK DESKRIPTIF =====
  output$statistik_output <- renderPrint({
    df <- data_reactive()
    
    cat("========================================\n")
    cat("STATISTIK DESKRIPTIF\n")
    cat("========================================\n\n")
    
    cat("Variabel X:", input$variabel_x, "\n")
    cat("  Min     :", round(min(df$x, na.rm = TRUE), 2), "\n")
    cat("  Max     :", round(max(df$x, na.rm = TRUE), 2), "\n")
    cat("  Mean    :", round(mean(df$x, na.rm = TRUE), 2), "\n")
    cat("  Median  :", round(median(df$x, na.rm = TRUE), 2), "\n")
    cat("  Std Dev :", round(sd(df$x, na.rm = TRUE), 2), "\n\n")
    
    cat("Variabel Y:", input$variabel_y, "\n")
    cat("  Min     :", round(min(df$y, na.rm = TRUE), 2), "\n")
    cat("  Max     :", round(max(df$y, na.rm = TRUE), 2), "\n")
    cat("  Mean    :", round(mean(df$y, na.rm = TRUE), 2), "\n")
    cat("  Median  :", round(median(df$y, na.rm = TRUE), 2), "\n")
    cat("  Std Dev :", round(sd(df$y, na.rm = TRUE), 2), "\n\n")
    
    cat("Total Data Points:", nrow(df), "\n")
    cat("========================================\n")
  })
}

# Run the application
shinyApp(ui = ui, server = server)
