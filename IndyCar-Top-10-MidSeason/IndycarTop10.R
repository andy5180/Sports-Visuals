# Andy Flores
# Indycar Graphic

library(tidyverse)


#getting data by hand b/c nowhere has it in a nice format like this
tracks <- c("STP", "PHX",	"ARL", "BAR", "LB", "GPI", "IND", "DET", "STL", "R-AM", "MOH", "NAS", "POR")
Alex_Palou <- c(1, 24, 2, 1, 1, 5, 7, 1, 17, 5, 5, 1, 1)
Kyle_Kirkwood <- c(4, 2, 1, 5, 4, 9, 16, 2, 6, 10, 3, 10, 5)
David_Malukas <- c(13, 3, 6, 4, 7, 2, 2, 18, 7, 2, 8, 3, 12)
Christian_Lundgaard <- c(3, 13, 7, 2, 20, 1, 17, 5, 10, 1, 2, 16, 9)
Pato_Oward <- c(5, 4, 5, 17, 5, 18, 4, 4, 11, 12, 1, 7, 11)
Felix_Rosenqvist <- c(12, 12, 19, 13, 2, 23, 1, 6, 14, 8, 13, 5, 2)
Josef_Newgarden <- c(7, 1, 15, 10, 14, 4, 28, 10, 1, 22, 9, 2, 8)
Scotty_Mac <- c(2, 8, 11, 16, 6, 16, 3, 19, 5, 7, 16, 4, 7)
Marcus_Ericsson <- c(6, 17, 4, 9, 25, 22, 13, 8, 2, 13, 21, 6, 6)
Rinus_Veekay <- c(9, 22, 14, 14, 13, 15, 6, 12, 4, 18, 4, 12, 4)

#giving each track its track type
track_type <- fct_recode(tracks, 
                         "Street" = "STP",
                         "Oval" = "PHX",
                         "Street" = "ARL", 
                         "Road" = "BAR",
                         "Street" = "LB",
                         "Road" = "GPI",
                         "Oval" = "IND",
                         "Street" = "DET",
                         "Oval" = "STL", 
                         "Road" = "R-AM", 
                         "Road" = "MOH", 
                         "Oval" = "NAS", 
                         "Road" = "POR")

curr_top10 <- tibble( Track = tracks, 
                      Track_Type = track_type, 
                      `Alex Palou` = Alex_Palou, 
                      `Kyle Kirkwood` = Kyle_Kirkwood, 
                      `David Malukas` = David_Malukas, 
                      `Christian Lundgaard` = Christian_Lundgaard, 
                      `Pato O'ward` = Pato_Oward, 
                      `Felix Rosenqvist` = Felix_Rosenqvist, 
                      `Josef Newgarden` = Josef_Newgarden, 
                      `Scotty Mac` = Scotty_Mac, 
                      `Marcus Ericsson` = Marcus_Ericsson, 
                      `Rinus VeeKay` = Rinus_Veekay)

curr_top10_long <- curr_top10 %>% pivot_longer(cols = -c(Track, Track_Type), names_to = "Driver", values_to = "Finish")

# making it so that each driver has 3 rows for each track type
# (each row is avg finish for that type)
averages_top10 <- curr_top10_long %>% 
  group_by(Driver, Track_Type) %>% 
  summarise(Average_Finish = mean(Finish), .groups =  "drop")

#reordering it so it reflects the top 10
averages_top10 <- averages_top10 %>% mutate(
    Driver = factor(
      Driver,
      levels = c(
        "Alex Palou",
        "Kyle Kirkwood",
        "David Malukas",
        "Christian Lundgaard",
        "Pato O'ward",
        "Felix Rosenqvist",
        "Josef Newgarden",
        "Scotty Mac",
        "Marcus Ericsson",
        "Rinus VeeKay"
      )
    )
  )


#making plot
ggplot(averages_top10, aes(y = Driver, x = Average_Finish, fill = Track_Type)) + 
  geom_col(position = "dodge") + 
  theme_minimal() + 
  labs(title = "How the Top 10 Perform Across Track Types",
       subtitle = "Average finishing position through Round 13",
       x = "Average Finish",
       fill = "Track Type") + 
  scale_fill_manual(values = c("Road" = "#2A6F97", "Oval" = "#FFB37E", "Street" = "#A9D6E5"))

averages_top10


