# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01a_dataload: Data loading, cleaning, basic set up


# QUESTION/MOTVIATION: Notable players are continuing into older ages (Messi, Ronaldo, )... how can we describe age trends of players over time? In particular, is there really an ability of older players to stick around? 
# Simplistic: Over time, the change in average age of players; maximum age of players; some other percentile

# ============================================================
# Data from: https://www.worldcups.ai/data 
# Downloaded June 15th, 2026; included Men's World Cup up to 2022; does NOT include 2026
# ============================================================
  # Entity tables:
    # Players
    # 13 variables
    # 10,401 observations
    # One observation per player. Includes name, birth date, and a link to their Wikipedia page. Does not include team, as a small number of players represent different countries in different tournaments.

  # Registration tables:
    # Squads
    # 14 variables
    # 13,843 observations
    # One observation per player per team per tournament. Includes the name, position, and shirt number of each player (shirt numbers from 1954 onward).


library(readr)
library(tidyverse)


# Players: needed for birth dates
players <- read_csv("data_worldcupsai/players_curated.csv")
# Squads: player × team × tournament
squads <- read_csv("data_worldcupsai/squads_curated.csv")
# Tournament: Men's vs Women's; year and start date (to calculate age versus date of birth)
tournaments <- read_csv("data_worldcupsai/tournaments_curated.csv")


### Men's World Cup 
# squad 14,579 to 10,973 when filter(men);
  # if there are inconsistencies in name in players vs squads, I am using name data from squads
dfsquads <- left_join(tournaments %>% 
                      # limit the Men's World Cup
                      filter(men) %>% 
                      select(tournament_id, 
                             year, start_date, end_date, 
                             host_country, count_teams),
                    squads,
                    by = join_by(tournament_id)) %>% 
  left_join(players %>% 
              select(player_id, birth_date, wikipedia_link_player),
            by = join_by(player_id))
            

# One birth_date error noticed (because it calculated a negative age): 
  # player_id 6e1016c6-7a65-5fbe-a05e-2f687fb6a984, Alex Scott of Scotland
  # had birthday of 1984-10-14 (vs 1958 FIFA World Cup start_date of 1958-06-08)
  # According to Wikipedia, https://en.wikipedia.org/wiki/Alex_Scott_(footballer_born_1937)
  # DOB is 1936-11-22; manually changing before calculating age for all

dfsquads <- dfsquads %>% 
  mutate(birth_date = case_when(
    player_id == "6e1016c6-7a65-5fbe-a05e-2f687fb6a984" ~ as.Date("1936-11-22"),
    TRUE ~ birth_date
  )) %>% 
  mutate(age_days = start_date - birth_date,
         age = lubridate::time_length(start_date - birth_date, "years"))


### Gut checking data
dfsquads %>% 
  count(is.na(age), is.na(birth_date))

# Small amounts of missing data are primarily old; 
  # Will not focus on older / pre-expansion data, so ignore
dfsquads %>% 
  filter(is.na(age)) %>% 
  count(year)

# All other seem possible; oldest and youngest confirmed with Google
dfsquads %>% 
  select(year, team_name, family_name, given_name, birth_date, age) %>% 
  slice_max(order_by = age, n = 5)

dfsquads %>% 
  select(year, team_name, family_name, given_name, birth_date, age) %>% 
  slice_min(order_by = age, n = 5)

dfsquads %>% 
  ggplot(aes(x=age)) + 
  geom_histogram()


### Saving joined data
write_csv(dfsquads, "data_prepared/dfsquads_1930_2022_a.csv")
write_rds(dfsquads, "data_prepared/dfsquads_1930_2022_a.rds")

# ============================================================
# END
# ============================================================

