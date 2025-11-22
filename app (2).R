library(shinydashboard)
library(DT) #install.packages("DT")
library(ggplot2)
library(plotly)

ui <- dashboardPage(
  dashboardHeader(title = "Basic dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Show Data", tabName = "showdata", icon = icon("list")),
      menuItem("Data Science Analysis", tabName = "datascience", icon = icon("sliders"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "showdata",
              h2("ini adalah menu 1"),
              br(),
              br(),
              box(status = "info", width = 12,
                  DT::DTOutput("showdataku")
              )
      ),
      tabItem(tabName = "datascience",
              h2("Ini adalah menu 2"),
              br(),
              tabBox( width = 12,
                      tabPanel("HAL 1",
                               h5("ini adalah hal 1"),
                               selectInput("pilihvariabelku", "Pilih variabel", choices = names(airquality), multiple = TRUE, selected = "Sepal.Length"),
                               br(),
                               verbatimTextOutput("deskripsiku")
                      ),
                      tabPanel("HAL 2",
                               h5("ini adalah hal 2"),
                               br(),
                               selectInput("pilihvariabel", "Pilih variabel", choices = names(airquality)),
                               br(),
                               fluidRow(
                                 box(plotlyOutput("plot1", height = 250)),
                                 box(
                                   title = "Controls",
                                   sliderInput("slider", "Number of observations:", 1, 150, 100)
                                 )
                               )
                      )
              )
      )
    )
  )
)

server <- function(input, output) {
  #Ini adalah output plot 
  output$plot1 <- renderPlotly({
    histdata <- airquality[ , input$pilihvariabel]
    dataku <- histdata[seq_len(input$slider)]
    dataku<- as.data.frame(dataku)
    dataku<- data.frame(x=dataku)
    
    plotku<-ggplot(data = dataku, aes(dataku)) +
      geom_histogram(fill = "brown", color = "navy") +
      labs(title = "Distribution of Values data Iris",
           x = "Value",
           y = "Frequency") +
      theme_minimal()
    
    ggplotly(plotku)
  })
  
  #ini adalah output show data
  output$showdataku <- DT::renderDT({
    airquality
  })
  
  #Output deskripsi data
  output$deskripsiku <- renderPrint({
    summary(airquality[, input$pilihvariabelku])
  })
  
  
}

shinyApp(ui, server)