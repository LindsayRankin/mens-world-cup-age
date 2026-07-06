# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01f_fifarankjoin: 

# NOTE/CAUTION! Just using an easily accessible file in comments on Kaggle, did not verify this data in any other way; just an idea/exploration, and did not want to put the time into scrapping to just explore this

library(readr)

# ============================================================================
# FIFA World Ranking -> World Cup squad data (dfsquad) join
# ============================================================================
# Attach each team's FIFA Men's World Ranking (rank + points) as of the
# start_date (or closest to it) of the World Cup they're playing in
  # FIFA rankings start in 1992 


# ============================================================================
# FIFA World Ranking 
# ============================================================================

# This data set fifa_ranking.csv is not verified, pulled from a comment
# https://www.kaggle.com/datasets/cashncarry/fifaworldranking/discussion/715112
# For some reason, removed country_code, so need to reattach that using fifa_ranking-2026-01-19.csv

fifa_country_code <- read_csv("data_kaggle_fifa/fifa_ranking-2026-01-19.csv") %>% 
  transmute(
    team_name  = country_full %>%
      str_remove_all("[\\p{So}\\p{Cn}]") %>%   # strip emoji flags
      str_trim(),
    team_code = country_abrv,
    confederation_code = confederation
  ) %>% 
  distinct()

fifa <- read_csv("data_kaggle_fifa/fifa_ranking.csv") %>% 
  transmute(
    team_name  = country_name %>%
      str_remove_all("[\\p{So}\\p{Cn}]") %>%   # strip emoji flags
      str_trim(),
    rank = rank,
    rank_date     = as_date(rank_date)
  )

# anti_join(fifa_country_code, fifa, by = join_by(team_name))
# anti_join(fifa, fifa_country_code, by = join_by(team_name))

fifa <- fifa %>% 
  left_join(fifa_country_code, 
            by = join_by(team_name))

# ============================================================================
# World Cup squad data (dfsquad) join
# ============================================================================

dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_1930_2026_e.rds") 

team_tournaments <- dfsquads_1930_2026 %>%
  filter(year >= 1982) %>% 
   distinct(#year, 
     team_name, team_code) %>% 
  arrange(team_name)

fifa_teams <- fifa %>% 
  distinct(team_name, team_code) %>% 
  arrange(team_name)

# Many more mismatches on team_code than team_name, 
      # anti_join(team_tournaments, fifa_teams, by = join_by(team_code)) %>% 
      #   distinct(team_name, team_code)
  # so plan to join on team_name, but need to check for mismatches 
 # Change FIFA to Fjelstul
  # Things in first data set not in second
  # (Many teams in FIFA rankings are never in World Cup, so no need for other direction)

anti_join(team_tournaments, fifa_teams, by = join_by(team_name)) %>% 
  distinct(team_name, team_code) %>% 
  arrange(team_name)

# Soviet Union was not in FIFA and did not get FIFA rankings; but also data is 1992
# West Germany changed to Germany in 1990, before this 1992 data
country_Fjelstul <- function(x) {
  x %>%
    str_trim() %>%
    recode(
      "Cabo Verde"                   = "Cape Verde",
      "China PR"                     = "China",
      "Czechia"                      = "Czech Republic",
      "Congo DR"                     = "DR Congo",
      "IR Iran"                      = "Iran",
      "Côte d'Ivoire"                = "Ivory Coast",
      "Korea DPR"                    = "North Korea",
      "Korea Republic"               = "South Korea",
      "Türkiye"                      = "Turkey",
      "USA"                          = "United States",
      .default = x
    )
}

fifa <- fifa %>% 
  mutate(team_name = country_Fjelstul(team_name)) 

# # # Two expected non-matches, no FIFA rankings 1992 or later:
# # Soviet Union SUN      
# # West Germany DEU 
# anti_join(team_tournaments, fifa, by = join_by(team_name)) 


# Because of the huge numbers of "many-to-many" because of so many dates of FIFA rankings, we don't want to join FIFA to full squads data set (just size issue, possible processing time)
# So first just a year/team data frame with WC and we attach every FIFA ranking before/up until that WC start date
# Then we find the closest one to the WC start date and keep that as the FIFA ranking pre-WC 
fifa_at_wc_start <- dfsquads_1930_2026 %>%
  filter(year >= 1992) %>% 
  distinct(year, start_date,
           team_name, team_code) %>% 
  left_join(fifa %>% select(team_name, rank, rank_date), 
            by = "team_name", relationship = "many-to-many") %>%
  filter(rank_date <= start_date) %>%
  group_by(year, team_code) %>%
  slice_max(rank_date, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(fifa_rank = rank, 
         fifa_rank_date = rank_date)

# Now that we have fifa rank at start of WC for each team, 
  # we can join it to full squad
dfsquads_1930_2026_fifa <- dfsquads_1930_2026 %>% 
  left_join(fifa_at_wc_start,
            by = join_by(year, start_date, team_name, team_code))

# # All teams have FIFA rank after 1992
# dfsquads_1930_2026_fifa %>%
#   filter(year >= 1992) %>%
#   count(is.na(fifa_rank))


# ----------------------------------------------------------------------------
# The pre-1992 gap (1982, 1986, 1990)
# ----------------------------------------------------------------------------
# TODO 
# Could consider Elo ratings, but looking first at 1994 and beyond, any hints of even a relationship? 



# ============================================================
# WRITE FILES
# ============================================================

# .csv files for documentation/sharing
write_csv(dfsquads_1930_2026_fifa, "data_prepared/dfsquads_1930_2026_f.csv")

# .rds files for ease of use in R 
write_rds(dfsquads_1930_2026_fifa, "data_prepared/dfsquads_1930_2026_f.rds")


# ============================================================
# END
# ============================================================



