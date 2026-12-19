library(nflverse)
library(tidyverse)


# Data gotten from pro-football-refrence :)
advanced_def_stats_2025 <- read_csv("C:/Users/andyf/Downloads/nfl_2025_advanced_def.csv",
                               skip = 1
)
# Advanced defensive stat columns I want 
ads_cols <- c("Player", "Prss")


# Filtering through basic pfr defensive stats 
nfl_d_cols <- c("player_display_name", "position", "recent_team", "def_sacks", "player_id")

nfl_scks_df <- load_player_stats(summary_level = "reg")
nfl_scks_df <- nfl_scks_df %>% select(all_of(nfl_d_cols)) %>%
  filter( def_sacks >= 7.5) 
# Drop "Jr., III, IV" 
nfl_scks_df$player_display_name <- str_remove(nfl_scks_df$player_display_name, 
                                              "\\s+(?:[Jj][Rr]\\.?|III|IV)$")
 

prss_df <- advanced_def_stats_2025 %>% select(ads_cols) %>% rename(player_display_name = Player)

prss_n_scks <- left_join(nfl_scks_df, prss_df, by = "player_display_name") 
prss_n_scks <- prss_n_scks[-31, ] # 1 case of repeat name (Byron Young)


ggplot(prss_n_scks, aes(x = def_sacks, y = Prss)) + geom_point() + 
  labs(title = "Sacks & Preassures for the 2025 season", subtitle = "Minium 7.5 Sacks",
       x = "Sacks", y = "Preassures") + geom_nfl_headshots(aes(player_gsis = player_id))

