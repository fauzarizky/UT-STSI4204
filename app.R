library(shiny)
library(ggplot2)
library(plotly)
library(DT)

data_cuaca <- read.csv("weather.csv", skip = 1)

ui <- fluidPage(
  titlePanel("Aplikasi Visualisasi Data Cuaca"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("sumbu_x", "Pilih Data Sumbu X:", choices = names(data_cuaca)),
      selectInput("sumbu_y", "Pilih Data Sumbu Y:", choices = names(data_cuaca)),
      selectInput("tipe_plot", "Pilih Jenis Tampilan:", choices = c("Scatter Plot", "Line Plot", "Bar Plot", "Tabel Data"))
    ),
    
    mainPanel(
      uiOutput("area_output")
    )
  )
)

server <- function(input, output) {
  
  output$area_output <- renderUI({
    if (input$tipe_plot == "Tabel Data") {
      DTOutput("tabelku")
    } else {
      plotlyOutput("plotku")
    }
  })
  
  output$plotku <- renderPlotly({
    gambar <- ggplot(data_cuaca, aes_string(x = input$sumbu_x, y = input$sumbu_y)) +
      theme_minimal()
    
    if (input$tipe_plot == "Scatter Plot") {
      gambar <- gambar + geom_point(color = "steelblue")
      
    } else if (input$tipe_plot == "Line Plot") {
      gambar <- gambar + geom_line(group = 1, color = "darkgreen")
      
    } else if (input$tipe_plot == "Bar Plot") {
      gambar <- gambar + geom_col(fill = "orange")
    }
    
    ggplotly(gambar)
  })
  
  output$tabelku <- renderDT({
    datatable(data_cuaca, options = list(pageLength = 10, scrollX = TRUE))
  })
}

shinyApp(ui = ui, server = server)