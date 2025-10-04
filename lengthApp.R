library("tidyverse")
library("taylor")
library("tidytext")

ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      fluidPage(
        fluidRow(
          column(6,radioButtons("album1", "Album 1", 
                         c("Taylor Swift","Fearless","Speak Now","Red",
                           "1989","reputation","Lover","folklore","evermore",
                           "Midnights","POETS"))), 
          column(6, radioButtons("album2", "Album 2", 
                   c("Taylor Swift","Fearless","Speak Now","Red",
                     "1989","reputation","Lover","folklore","evermore",
                     "Midnights","POETS"))), 
          column(12, 
                 sliderInput("bins","Number of Bins",
                             min=3, max=15, value=10)),
          column(12,
                 radioButtons("variable","Measure", 
                              c("Duration","Words")))
    ))),
    mainPanel(
      textOutput("text"),
      plotOutput("plot")
    )
  )
)

server <- function(input, output) {
  output$plot <- renderPlot({
    taylorsongs<-read.csv("taylorsongs.csv")
    taylorsongs<-taylorsongs %>% 
      left_join(taylor_album_songs[,c("track_name","lyrics")], by="track_name")
    taylorwords<-taylorsongs %>% #total words per song, not unique words
      select(album_name, track_name, lyrics) %>% 
      unnest("lyrics") %>% 
      select(album_name, track_name, lyric) %>% 
      unnest_tokens(output=word, input=lyric, token="words") %>% 
      group_by(track_name, album_name) %>% 
      summarize(Words=n()) %>% 
      select(track_name, Words)
    taylorsongs<-merge(taylorsongs, taylorwords, by="track_name")
    taylorsongs<-taylorsongs %>% 
      mutate(Duration=duration_ms/1000) %>% 
      select(album_name, Duration, Words)
    
    
    xdf<-data.frame(variable=input$variable) %>% 
      mutate(xlabel=ifelse(variable=="Duration",
                           "Duration (seconds)",
                           "Word Count"))
    
    albums<-taylorsongs %>% 
      filter(album_name %in% c(input$album1, input$album2))
    
    ggplot(data=albums, aes(x=get(input$variable))) + 
      geom_histogram(bins=input$bins,alpha=0.5, position="identity", aes(fill=album_name))+
      labs(title="Comparing the Length of Taylor Swift Songs",
           x=xdf[1,2],
           y="Count of Songs",
           fill="Album")+
      scale_fill_manual(labels=c(input$album1,
                                 input$album2), 
                        breaks=c(input$album1,
                                 input$album2), 
                        values=c("darkred", "lightblue"))+
      theme_bw()+
      theme(panel.grid.major.x = element_blank(),
            panel.grid.minor.x = element_blank())
  })
  output$text <- renderText({
    "This ShinyApp can be used to explore the differences in the lengths of Taylor Swift's songs. You can choose to compare length measured in either duration in seconds or word count."
  })
}

shinyApp(ui = ui, server = server)