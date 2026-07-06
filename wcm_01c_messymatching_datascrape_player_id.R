# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01c_datascrape_player_id_matching: 


# This file is documenting the somewhat messy processes of trying to investigate fuzzy matches
# Webscrapped squad 2026 vs Fjelstul player file
# Filter for players with no wikipedia links match 
# Limit to squad 2026 with exact birth_date matches in Fjelstul player file
# Scored names on fuzzy matches

# TODO 
# Not currently implemented in prior code file, but as noted thereL
# could improve fuzzy_name_score to try to score better on given vs family name mistakes, 
# that is compare given_name vs family_name_fjelstul and family_name vs given_name_fjelstul


######### Load 
squad_matched <- readRDS("data_prepared/squad_matched_to_review.rds")
fuzzy_review <- readRDS("data_prepared/fuzzy_matches_review.rds")



######### Messy checking matches details
# # Expected matches: 
# https://inside.fifa.com/organisation/media-releases/world-cup-2026-48-squads-confirmed 
# "357 players returning after at least one previous FIFA World Cup™ squad inclusion" 
# "891 players are set to experience the competition for the first time"

# Checking perfect matches on Wikipedia link, birth_date 230
squad_matched %>% 
  count(flag_full_match)

# Of those with flag_full_match, 10 had NA on name check
  # flag_full_match was intnded to check for perfect names... 
squad_matched %>% 
  filter(flag_full_match) %>% 
  count(flag_name_mismatch, flag_date_mismatch)
# 10 from Spain and Brazil with no given_name; 
# These are correct matches
# code just wasn't debugged to be robust enough to correctly flag / not flag these when given_name is NA
# checking <- squad_matched %>% filter(is.na(flag_name_mismatch))
# view(checking)

# 10 among flag_full_match FALSE got a player_id
# So we have really matched 240
# Just name discrepancies, seems correct to match them
# South Korea given vs family name ordering; spelling; other messy details
squad_matched %>% 
  count(flag_full_match, is.na(player_id))

# OVERALL, 1008 unmatched and 240 matched
squad_matched %>% 
  count(is.na(player_id))
# But FIFA says only 891 players making debut vs 357 returning; 117 not correctly matched
squad_matched %>% filter(is.na(player_id)) %>% nrow() - 891
#  117 not correctly matched

# Some we don't expect to find a match
squad_matched %>% 
  filter(is.na(player_id)) %>% # 1008
  count(flag_first_country_appear, flag_firstlikely_youth, flag_date_mismatch, flag_name_mismatch)

# But further investigating those who maybe have a match
squad_matched %>% 
  filter(is.na(player_id), !flag_first_country_appear, !flag_firstlikely_youth) %>% 
  ggplot(aes(fuzzy_name_score)) +
  geom_histogram()


# Examples: squad2026 vs Fjelstul
# new Wikipedia has one extra s at the end of the last name vs old one
# "https://en.wikipedia.org/wiki/Bilal_El_Khannouss" == "https://en.wikipedia.org/wiki/Bilal_El_Khannous"


# So created fuzzy_review, those with no Wikipedia match,
  # but an exact birth_date match and fuzzy_name_score >0
  # Will NOT capture anything with close names but incorrect birth_date
fuzzy_review %>% 
  nrow()

fuzzy_review %>% 
  arrange(desc(fuzzy_name_score)) %>% 
  view()

# Visual checking: 
  # Wikipedia links often differ just in accents
  # And a lot of times this is in links having "%" in them, likely just a scrapping/formatting issue
  # Sometimes variation in capitalization

# Above .90 look like they are always the same
# Only two cases in the <.90 but >.80, manually confirmed via link redirect and Google; 
# below < .80 (at .78) this the first is incorrect (Netherlands twin) and most others look incorrect

# Thus, decision to link those with >.80
  # n = 110
fuzzy_review %>% 
  count(fuzzy_name_score > .8)


# TODO We have 6 players in 2026 who have played before and are not matched
  # Manually checking South Korea might be a good place to start
  # But good enough for my current purposes

# ============================================================
# END
# ============================================================
