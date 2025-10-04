library(tidyverse)
library(gganimate)
library(png)
library(gifski)

sales<-read.csv("albumsales.csv")
sales$Album<-factor(sales$Album, 
                    levels=c("Taylor Swift","Fearless","Speak Now",
                             "Red","1989","reputation","Lover","folklore",
                             "evermore","Midnights","POETS"))

albumcolors<- c("Taylor Swift"="#449e48", "Fearless"="#efc180",
                "Speak Now"="#a7a", "Red"="#8e1600", "1989"="#a5c5e8",
                "reputation"="#181818", "Lover"="#ff69b4", "folklore"="#767676",
                "evermore"="#c5ac90", "Midnights"="#242e47",
                "POETS"="#b2b9b1")

p<-ggplot(sales, aes(x=Album, y=FirstWeekSales)) + 
  geom_bar(stat='identity', aes(fill=Album)) +
  scale_fill_manual(aesthetics = c("fill"), 
                    drop=F, 
                    values = albumcolors)+
  theme_bw() +
  theme(axis.text.x = element_text(angle = -35, vjust =0.5, hjust=0),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        legend.position = "none")+
  geom_label(aes(label=FirstWeekSales))+
  labs(title="Taylor Swift's Album's Are Increasingly Popular",
       x="Album",
       y="First Week Sales")+
  transition_states(
    Album,
    transition_length = 100,
    state_length = 40,
    wrap=FALSE)+
  shadow_mark() +
  enter_grow()+
  view_follow() # argument fixed_x = TRUE

animate(p,fps = 60,duration=22, end_pause =50)

