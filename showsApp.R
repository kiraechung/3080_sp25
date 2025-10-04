library(tidyverse)
library(scales)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput("tour", "Tour", 
                         c("Speak Now","Red",
                           "1989","reputation", "Eras")), 
    ),
    mainPanel(
      textOutput("text"),
      tabsetPanel(tabPanel("Plot", plotOutput(outputId="plot")),
                  tabPanel('Tables', tableOutput("table2"),
                           tableOutput("table1")))
    )
  )
)

server <- function(input, output) {
  output$plot <- renderPlot({
    data<-read.csv("tourrevenue.csv")
    data2<-data %>% 
      filter(tour %in% input$tour) %>% 
      group_by(Country) %>% 
      summarize(totalshow=n())
    world <- ne_countries(scale = "medium", returnclass = "sf")
    tour.world <- merge(world,data2, by.x="admin", by.y="Country", all.x=TRUE)
    ggplot(data = tour.world) + 
      geom_sf(aes(fill=totalshow), color="black") +
      scale_fill_gradient(trans = log_trans(base = 10), 
                          high="#006396", low="#eefbfb",na.value = "white",
                          name="Log of Number of Shows")+
      labs(title="Taylor Swift's Global Reach Expands Every Tour")+
      theme_void()
  })
  output$table1 <- renderTable({
    data<-read.csv("tourrevenue.csv")
    data2<-data %>% 
      filter(tour %in% input$tour) %>% 
      group_by(Country) %>% 
      summarize(totalshow=n()) %>% 
      arrange(desc(totalshow))
    colnames(data2)<-c("Country", "Number of Shows")
    data2
  })
  output$table2 <- renderTable({
    data<-read.csv("tourrevenue.csv")
    data2<-data %>% 
      filter(tour %in% input$tour) %>% 
      summarize(totalshow=n(),totalcountry=n_distinct(Country))
    colnames(data2)<-c("Total Number of Shows","Total Number of Countries")
    data2
  })
  
  output$text <- renderText({
    "This plot explores the growth of Taylor Swift's fanbase and global reach by displaying a chloropleth of her tours from Speak Now to the Eras Tour. Flipping through the tours shows how her audience has grown as she's toured more and more countries to meet increased and diverse demand."
  })
}

shinyApp(ui = ui, server = server)