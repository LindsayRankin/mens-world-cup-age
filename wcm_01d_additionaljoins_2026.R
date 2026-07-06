# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01d_additionaljoins_2026: 

# Updating data with some additional joins based on some additional question/curiosities


library(tidyverse)
library(readr)

# ============================================================
# Load other Fjelstul data
# ============================================================

# Team region, confederation
teams <- read_csv("data_worldcupsai/teams_curated.csv") %>% 
  filter(men) %>% 
  select(team_id, team_name, region_name, confederation_name, confederation_code)

# Team performance
qualified_teams <- read_csv("data_worldcupsai/qualified_teams_curated.csv") %>% 
  filter(str_detect(tournament_name, " Men's"))

# Individual awards 
award_winners <- read_csv("data_worldcupsai/award_winners_curated.csv") %>% 
  filter(str_detect(tournament_name, " Men's")) %>% 
  select(tournament_id:player_id, team_id:team_code,
         family_name, given_name) 

# ============================================================
# Squad data from Fjelstul, 2026 webscrapping, with messy matching
# ============================================================

dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_1930_2026_b.rds") 

# ============================================================
# Join
# ============================================================


######## Teams to get regions / conferences, pre-2026  
### Check anti_joins for any problems
# anti_join(dfsquads_1930_2026, teams) %>% filter(year != "2026")
# anti_join(dfsquads_1930_2026, teams) %>% 
#   count(team_name) # need to manually enter any info wanted for new teams
# anti_join(teams, dfsquads_1930_2026)

dfsquads_1930_2026_addtl <- dfsquads_1930_2026 %>% 
  left_join(teams, 
            by = join_by(team_id, team_name)) 


# Updating new 2026 teams; and updating DR Congo as it didn't get matched to Zaire
team_updates <- tibble(
  team_name = c("Cape Verde", "Curaçao", "Jordan", "Uzbekistan", "DR Congo"),
  region_name_new = c("Africa", "Caribbean", "Middle East", "Central Asia", "Africa"),
  confederation_name_new = c(
    "Confederation of African Football",
    "Confederation of North, Central America and Caribbean Association Football",
    "Asian Football Confederation",
    "Asian Football Confederation",
    "Confederation of African Football"
  ),
  confederation_code_new = c("CAF", "CONCACAF", "AFC", "AFC", "CAF")
)

dfsquads_1930_2026_addtl <- dfsquads_1930_2026_addtl %>%
  left_join(team_updates, by = "team_name") %>%
  mutate(
    region_name = coalesce(region_name_new, region_name),
    confederation_name = coalesce(confederation_name_new, confederation_name),
    confederation_code = coalesce(confederation_code_new, confederation_code)
  ) %>%
  select(-ends_with("_new"))


######## Qualified Teams gives performance results, pre-2026
### Check anti_joins for any problems
# anti_join(dfsquads_1930_2026_addtl, qualified_teams) %>% filter(year != "2026")
# anti_join(qualified_teams, dfsquads_1930_2026_addtl) 

dfsquads_1930_2026_addtl <- dfsquads_1930_2026_addtl %>% 
  left_join(qualified_teams %>% 
              rename(team_count_matches = count_matches, # clarity that it's not player
                     team_progress = progress), # clarity that it's not player
            by = join_by(tournament_id, tournament_name, team_id, team_name,
                         team_code))

######## Awards are individual honors in a tournament 

### In a World Cup can have multiple players win awards (no problem, "shared"), 
# BUT can have same player also win multiple awards in a single tournament 
  # boots (most goals) and balls (best players) can often overlap; 
  # also best young player can be good enough for a boot or ball
# award_winners %>% 
#   group_by(tournament_id, tournament_name) %>% 
#   count(player_id) %>% 
#   arrange(desc(n)) %>% 
#   ungroup() %>% 
#   count(n)

award_winners_wide <-award_winners %>%
  select(-shared, -award_id) %>% # These won't match
  mutate(won_award = TRUE) %>%
  pivot_wider(
    names_from = award_name,
    values_from = won_award,
    values_fill = FALSE,
    values_fn = any
  ) %>% 
  relocate(`Golden Ball`, `Silver Ball`, `Bronze Ball`,
           `Golden Boot`, `Silver Boot`, `Bronze Boot`, 
           `Golden Glove`,
           `Best Young Player`, .after = given_name) %>% 
  mutate(award_count = rowSums(across(c(`Golden Ball`, `Silver Ball`, `Bronze Ball`,
                      `Golden Boot`, `Silver Boot`, `Bronze Boot`, 
                      `Golden Glove`,
                      `Best Young Player`))))

# # Checking that we represent every award just with some multiple awards per player
# nrow(award_winners) == sum(award_winners_wide$award_count)


### Check anti_joins for any problems
# award_name performance, pre-2026  
# There are 3 non-matches... why
  # (nonmatch_awards <- anti_join(award_winners_wide, dfsquads_1930_2026_addtl)) 
# Realized these were double entered into award with both versions of player_id
#   # the anti_joins are just the duplications!
# award_winners %>% 
#   select(-player_id) %>% 
#   group_by_all() %>% 
#   filter(n() > 1) %>% 
#   ungroup()
  #       # Messy investigations that got me to that conclusion... 
  #       # Award uses the Croatia player_id which is different than when with Yugoslavia
  #       award_winners_wide %>% 
  #         filter(given_name == "Robert", family_name == "Prosinečki") %>% 
  #         relocate(player_id) 
  #       # In 1990, he has a player_id: 9e01eb0f-2745-5595-9caf-8a179645cb66
  #       dfsquads_1930_2026_addtl %>% 
  #         filter(given_name == "Robert", family_name == "Prosinečki") %>% 
  #         relocate(player_id) 
  #       # That is the player_id with Germany, had a different player_id with West Germany
  #       dfsquads_1930_2026_addtl %>% 
  #         filter(given_name == "Lothar", family_name == "Matthäus") %>% 
  #         relocate(player_id)
  #       # Similar issue 
  #       dfsquads_1930_2026_addtl %>% 
  #         filter(given_name == "Davor", family_name == "Šuker")

# left_join awards to squads and these duplicates in awards will be CORRECTLY dropped
dfsquads_1930_2026_addtl <- dfsquads_1930_2026_addtl %>% 
  left_join(award_winners_wide,
            by = join_by(tournament_id, tournament_name, team_id, team_name, team_code, player_id, family_name,
             given_name)) %>% 
  mutate(award_count = ifelse(is.na(award_count), 0, award_count),
         across(
           c(`Golden Ball`, `Silver Ball`, `Bronze Ball`,
             `Golden Boot`, `Silver Boot`, `Bronze Boot`,
             `Golden Glove`, `Best Young Player`),
           ~ tidyr::replace_na(.x, FALSE)
           )
         )

# .csv files for documentation/sharing
write_csv(dfsquads_1930_2026_addtl, "data_prepared/dfsquads_1930_2026_d.csv")

# .rds files for ease of use in R 
write_rds(dfsquads_1930_2026_addtl, "data/dfsquads_1930_2026_d.rds")


# ============================================================
# END
# ============================================================
