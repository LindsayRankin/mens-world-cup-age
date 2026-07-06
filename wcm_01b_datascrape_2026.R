# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01b_datascrape_2026: 

# Webscrapping for Men's World Cup 2026 squads
# Rough code created with Claude Sonnet 4.6 on 2026-06-15, modified as needed
# Scrapped Friday June 19, 2026 (note constant Wikipedia updates may cause issues in scrapping)

# While not fully necessary for most current goals, I wanted to try to match this to player_id used by Fjelstudl (both for possible future ideas but also just the practice of working through how it can be done)
  # Note: Player names, Fjelstudl documentation: https://www.worldcups.ai/docs#player-names 
  # "the database uses Wikipedia links as the primary identifier for players, standardized so that each player has exactly one link across all tournaments" 

# ============================================================
# 2026 FIFA World Cup Squad Scraper
# ============================================================

library(rvest)
library(stringr)
library(lubridate)
library(purrr)
library(stringdist)
library(readr)
library(tidyverse)

# ============================================================
# STEP 1: Locate existing Fjelstul data
# Adjust paths to wherever you saved the CSVs from worldcups.ai
# Used in current code just to attach team_id 
# May be used in the future to try to match to player_id, but not currently used
# ============================================================


teams_hist   <- read_csv("data_worldcupsai/teams_curated.csv")        # team metadata
players_hist <- read_csv("data_worldcupsai/players_curated.csv") %>%   # historical players with player_id
  filter(birth_date > "1982-12-30") 
  # to speed up fuzzy matching and prevent mismatch
    # we know 2026 oldest is Craig Gordon, born Dec 31, 1982
    # also all NA birth_date correspond to very old WC participation, remove


# ============================================================
# STEP 2: Scrape the 2026 Wikipedia squads page
# ============================================================

url  <- "https://en.wikipedia.org/wiki/2026_FIFA_World_Cup_squads"
page <- read_html(url)

# --- 2a. Extract team names from h2/h3 headings ---
# Wikipedia puts each country name in an h2 or h3 above its squad table.
# We'll walk the page nodes to pair headings with tables.

nodes <- page |> html_elements("h2, h3, table.wikitable")

team_name  <- NA_character_
results    <- list()
team_index <- 0

for (node in nodes) {
  tag <- html_name(node)
  
  if (tag %in% c("h2", "h3")) {
    text <- html_text2(node)
    # Skip navigation / meta headings
    if (!grepl("Contents|References|See also|External|Navigation|Footnotes", text)) {
      team_name <- str_trim(text)
    }
    
  } else if (tag == "table" && !is.na(team_name)) {
    tbl <- tryCatch(html_table(node, fill = TRUE), error = function(e) NULL)
    if (is.null(tbl)) next
    
    # Must have a player-name-like column
    col_names <- names(tbl)
    if (!any(grepl("Player|player", col_names))) next
    
    # Rename columns robustly
    tbl_clean <- tbl |>
      rename_with(~ case_when(
        grepl("No\\.", .)               ~ "shirt_number",
        grepl("Pos", .)                 ~ "squad_position_name",
        grepl("Player", .)              ~ "player_name",
        grepl("Date of birth", .)       ~ "dob_raw",
        grepl("Caps", .)                ~ "caps",
        grepl("Goals", .)               ~ "goals",
        grepl("Club", .)                ~ "club",
        TRUE                            ~ .
      )) |>
      select(any_of(c("shirt_number", "squad_position_name",
                      "player_name", "dob_raw", "caps", "goals", "club")))
    
    if (!"player_name" %in% names(tbl_clean)) next
    if (nrow(tbl_clean) < 5) next   # skip tiny/header tables
    
    team_index <- team_index + 1
    tbl_clean$team_name <- team_name
    results[[team_index]] <- tbl_clean
    team_name <- NA_character_   # reset; next table needs a new heading
  }
}

# Manual edit, the last table of players is in results[[48]], 
# 49-51 after that are other summaries
results <- results[-c(49:51)]

squad_raw <- bind_rows(results)

# ============================================================
# STEP 3: Extract Wikipedia player links from raw HTML
# ============================================================
# Many iterations of troubleshooting / incorrect updates with Claude
# Claude note on final code that worked: 
    # "Now I can see the exact structure. The player name is in a <th> tag, not a <td> — that's why all our td-based approaches failed.
    # The row class nat-fs-player is the key — it identifies actual player rows, and within those the player name is always in a <th> not a <td>. This cleanly excludes coaches, clubs, and everything else in one selector. The URLdecode() also handles encoded characters like Mat%C4%9Bj Kov%C3%A1%C5%99 → Matěj Kovář so the names match cleanly.
  # Player names are in <th> tags (not <td>) inside rows with class "nat-fs-player""

player_links_raw <- page |>
  html_elements("tr.nat-fs-player th a") |>
  map_dfr(function(a) {
    href <- html_attr(a, "href")
    text <- str_trim(html_text2(a))
    
    if (is.na(href) || nchar(text) < 2) return(NULL)
    
    tibble(
      player_name_raw       = text,
      wikipedia_link_player = paste0("https://en.wikipedia.org", 
                                     URLdecode(href))
    )
  }) |>
  distinct(player_name_raw, .keep_all = TRUE)



# ============================================================
# STEP 4: Parse dates and clean player names
# ============================================================

# Default is just the ending name is family_name
  # Exceptions: Define particles/prefixes that begin the family_name
    # Manually/iteratively created while searching for names with more than 2 words
family_name_particles <- " [dD]e | da | van | El | St\\. | Lo | dos | Mac "
  # coding issues with some, so to avoid collateral damage just one-off fix below for family_name for: "Derrick Etienne Jr." "Jacob Widell Zetterström"

squad_clean <- squad_raw |>
  mutate(
    # Strip "(captain)" and similar suffixes from player names
    player_name_clean = str_trim(str_remove(player_name, "\\s*\\(.*\\)")),
    
    # Extract birth date from "Month Day, YYYY (aged XX)" format
    dob_str   = str_extract(dob_raw, "[A-Z][a-z]+ \\d{1,2}, \\d{4}"),
    birth_date = mdy(dob_str),
    
    # Split into family_name and given_name
    # Wikipedia uses "Given Family" order for most players
    # Updates requested based on noticed patterns... 
      # Handles: family_name_particles added above for common (i.e., "de ") 
        # Some one-offs found when looking through >2 word names 
        # Just for Tunisia family names often start with Ben, but don't want to capture other Ben names
        # South Korea name order but with exception
      # Flags >2-word names for iterative checking (used to build exceptions)
    
    # flags >2-word names
    player_name_GT2 = str_count(str_trim(player_name_clean), "\\S+") > 2,
    
    family_name = case_when(
      
      # Just a one off fixes, too much other collateral damage to do in another way
      player_name_clean == "Derrick Etienne Jr." ~ "Etienne Jr.",
      player_name_clean == "Jacob Widell Zetterström" ~ "Widell Zetterström",  # just happened to notice
      
      # Particle match: everything from the matched particle onward is family_name
      str_detect(player_name_clean, family_name_particles) ~
        str_trim(str_extract(player_name_clean,
                             paste0("(", family_name_particles, ")\\S.*$"))),
      
      # Tunisia: "Ben" particle — everything from "Ben" onward is family_name
      team_name == "Tunisia" & str_detect(player_name_clean, " Ben ") ~
        str_extract(player_name_clean, "\\bBen \\S.*$"),
      
      # South Korean exception: 
      player_name_clean == "Jens Castrop" ~ "Castrop",
      # South Korea: first word is family_name
      team_name == "South Korea" ~
        word(player_name_clean, 1),
      
      # Default for all others: just last word is family_name
      TRUE ~ word(player_name_clean, -1)
    ),
    
    given_name = case_when(

      # Just a one off fixes, too much other collateral damage to do in another way
      player_name_clean == "Derrick Etienne Jr." ~ "Derrick",
      player_name_clean == "Jacob Widell Zetterström" ~ "Jacob", # just happened to notice
      
      # Particle match: everything before the matched particle is given_name
      str_detect(player_name_clean, family_name_particles) ~
        str_extract(player_name_clean,
                    paste0("^.*?(?=", family_name_particles, ")")),
      
      # Tunisia: "Ben" particle — everything before "Ben" is given_name
      team_name == "Tunisia" & str_detect(player_name_clean, " Ben ") ~
        str_extract(player_name_clean, "^.*?(?= Ben )"),
      
      # South Korean exception: 
      player_name_clean == "Jens Castrop" ~ "Jens",
      # South Korea: everything after the first word is given_name
      team_name == "South Korea" ~
        word(player_name_clean, 2, -1),
      
      # Default for all others: everything except the last word is given_name
      TRUE ~ word(player_name_clean, 1, -2)
    ),
    
    
    # Map position abbreviation
    squad_position_code = case_when(
      squad_position_name == "1GK" ~ "GK",
      squad_position_name == "2DF" ~ "DF",
      squad_position_name == "3MF" ~ "MF",
      squad_position_name == "4FW" ~ "FW",
      TRUE                        ~ NA_character_
    ),
    # then to match data, change these to names
    squad_position_name = case_when(
      squad_position_code == "GK" ~ "goal keeper",
      squad_position_code == "DF" ~ "defender",
      squad_position_code == "MF" ~ "midfielder",
      squad_position_code == "FW" ~ "forward",
      TRUE                        ~ NA_character_
    ),
    
    # Shirt number — may be blank for some teams
    shirt_number = suppressWarnings(as.integer(str_trim(shirt_number)))
  ) 

# Join player Wikipedia links
squad_clean <- squad_clean |>
  left_join(player_links_raw,
            by = c("player_name_clean" = "player_name_raw"),
            relationship = "many-to-one") |>
  select(team_name, shirt_number, squad_position_name, squad_position_code,
         player_name_clean, given_name, family_name,
         birth_date, wikipedia_link_player, player_name_GT2)

# ============================================================
# STEP 5: Join team metadata (team_id, team_code)
# from Fjelstul teams.csv
# ============================================================

# Preview which team names may not match
# anti_join(squad_clean, teams_hist, by = "team_name") %>% count(team_name)
  # Only non-matches are new teams / DR Congo country name change 
    # 1 Cape Verde 
    # 2 Curaçao    
    # 3 DR Congo    # Previously in 1974 as Zaire,team_code == "COD"
    # 4 Jordan      
    # 5 Uzbekistan  

squad_clean <- squad_clean |>
  left_join(
    teams_hist |> select(team_id, team_name, team_code),
    by = c("team_name" = "team_name")
  ) %>% 
  # manually adding in codes for new teams... 
    # could probably have found a FIFA file, but just 5, easy enough to Google
  mutate(team_code = case_when(
    team_name == "Cape Verde" ~ "CPV",
    team_name == "Curaçao" ~ "CUW",
    team_name == "DR Congo" ~ "COD",
    team_name == "Jordan" ~ "JOR",
    team_name == "Uzbekistan" ~ "UZB",
    TRUE ~ team_code
  ))


# ============================================================
# STEP 6: Match to existing player_id from Fjelstul players.csv
# Primary match key is wikipedia_link_player (as per Fjelstul methodology)
# ============================================================

# TODO
# Could further update fuzzy_name_score to try to score better on given vs family name mistakes, 
  # that is compare given_name vs family_name_fjelstul and family_name vs given_name_fjelstul

# Prepare Fjelstul players — men only, select relevant columns
players_match <- players_hist |>
  filter(male) |>
  select(player_id, 
         family_name_fjelstul = family_name, 
         given_name_fjelstul  = given_name, 
         birth_date_fjelstul  = birth_date,
         wikipedia_link_player)

# Join on wikipedia_link_player
squad_matched <- squad_clean |>
  left_join(players_match, 
            by = "wikipedia_link_player",
            relationship = "many-to-one") |>
  mutate(
    # --- Flags ---
    
    # Full match: wiki link + both names + birth_date all agree
    flag_full_match = !is.na(player_id) &
      str_to_lower(family_name) == str_to_lower(family_name_fjelstul) &
      (str_to_lower(given_name)  == str_to_lower(given_name_fjelstul) |
         # 10 in Brazil and Spain with no given name
         is.na(given_name) & is.na(given_name_fjelstul)) &
      birth_date == birth_date_fjelstul,
    
    # Wiki link matched but a name differs (worth spot-checking)
    flag_name_mismatch = !is.na(player_id) & (
      str_to_lower(family_name) != str_to_lower(family_name_fjelstul) |
        # When no given_name, but not matching
        (is.na(given_name) & !is.na(given_name_fjelstul)) | 
        (!is.na(given_name) & is.na(given_name_fjelstul)) |
        str_to_lower(given_name)  != str_to_lower(given_name_fjelstul)
    ),
    
    # Wiki link matched but birth_date differs (data quality issue)
    flag_date_mismatch = !is.na(player_id) &
      birth_date != birth_date_fjelstul,
    
    # Structural no-match: new teams or very young players (under 21)
    # New teams have no historical Fjelstul presence
    flag_first_country_appear = 
      team_name %in% c("Cape Verde", "Curaçao", "DR Congo", "Jordan", "Uzbekistan"),
    # Under-21 flag catches debut players unlikely to be in historical data
    flag_firstlikely_youth =
      lubridate::time_length(as.Date("2026-06-11") - birth_date, "years") < 21,
    
    # Unexplained no-match: no wiki match AND not an expected no-match
    # These are the most important to investigate — possible returning players 
    # whose Wikipedia URL may have changed since Fjelstul built the database
    flag_unexplained_no_match = is.na(player_id) & !flag_first_country_appear & !flag_firstlikely_youth,
    
    # Fuzzy name match score against Fjelstul players with same birth_date.
    # Useful for cases where the Wikipedia URL changed (redirects, page moves)
    # but the player is clearly the same person. Could be computed as:
    
    fuzzy_name_score = pmap_dbl(
      list(family_name, given_name, birth_date, flag_unexplained_no_match),
      function(fn, gn, bd, needs_fuzzy) {
        
        # Only compute for unexplained no-match cases
        if (!needs_fuzzy) return(NA_real_)
        
        candidates <- players_match |> filter(birth_date_fjelstul == bd)
        if (nrow(candidates) == 0) return(NA_real_)
        
        scores <- 1 - stringdist(
          paste(tolower(gn), tolower(fn)),
          paste(tolower(candidates$given_name_fjelstul),
                tolower(candidates$family_name_fjelstul)),
          method = "jw"
        )
        max(scores, na.rm = TRUE)
      }
    )
    
    # Greater fuzzy_name_score an unexplained_no_match case is a strong 
    # signal the URLs diverged. Manually investigate
  ) %>% 
  relocate(family_name, given_name, .before = given_name_fjelstul) %>% 
  relocate(birth_date, .before = birth_date_fjelstul)

# For messy investigating details, and logic / working through follow-up, see other code file!
  # wcm_01c_datascrape_player_id_matching
# Export for inspection and use in that file
# write_csv(squad_matched, "data/squad_matched_to_review.csv")
write_rds(squad_matched, "data_prepared/squad_matched_to_review.rds")


# ============================================================
# Follow-up: Inspect high-confidence fuzzy matches
# For unexplained_no_match cases with fuzzy_name_score > 0.90
# ============================================================

# Pull the unexplained no-match cases with high fuzzy scores
fuzzy_candidates <- squad_matched |>
  filter(flag_unexplained_no_match & fuzzy_name_score > 0.0) |>
  select(team_name, family_name, given_name, birth_date, 
         wikipedia_link_player, fuzzy_name_score)

# For each, find the Fjelstul row that produced the high score
fuzzy_review <- fuzzy_candidates |>
  pmap_dfr(function(team_name, family_name, given_name, birth_date, 
                    wikipedia_link_player, fuzzy_name_score) {
    
    # Same matching logic as above — find candidates by birth_date
    candidates <- players_match |> 
      filter(birth_date_fjelstul == birth_date)
    
    if (nrow(candidates) == 0) return(NULL)
    
    # Compute scores for all candidates with this birth_date
    candidates <- candidates |>
      mutate(
        score = 1 - stringdist(
          paste(tolower(given_name), tolower(family_name)),
          paste(tolower(given_name_fjelstul), tolower(family_name_fjelstul)),
          method = "jw" 
        )
      ) |>
      arrange(desc(score)) |>
      slice(1)  # keep only the best match
    
    # Return side-by-side for inspection
    tibble(
      # My squad_clean values
      team_name_2026          = team_name,
      fuzzy_name_score        = fuzzy_name_score,
      family_name_2026        = family_name,
      given_name_2026         = given_name,
      family_name_fjelstul    = candidates$family_name_fjelstul,
      given_name_fjelstul     = candidates$given_name_fjelstul,
      wikipedia_link_2026     = wikipedia_link_player,
      wikipedia_link_fjelstul = candidates$wikipedia_link_player,
      # based on fuzzy_name_score computation, birth_date will always match
      birth_date_2026         = birth_date,
      birth_date_fjelstul     = candidates$birth_date_fjelstul,
      player_id_fjelstul      = candidates$player_id

    )
  })


# Export for inspection
# write_csv(fuzzy_review, "data/fuzzy_matches_review.csv")
write_rds(fuzzy_review, "data_prepared/fuzzy_matches_review.rds")

# For messy investigating details, and logic / working through Follow-up, see other code file!
  # wcm_01c_datascrape_player_id_matching

# Decision: Link those with fuzzy_match_score > .80

# ============================================================
# Patch squad_matched with confirmed fuzzy matches (score > 0.80)
# ============================================================

# Build the confirmed fuzzy match lookup from fuzzy_review
confirmed_fuzzy <- fuzzy_review |>
  filter(fuzzy_name_score > 0.80) |>
  select(wikipedia_link_2026, player_id_fjelstul) %>% 
  mutate(flag_fuzzy_match = TRUE)

# Patch player_id into squad_matched for confirmed fuzzy matches
squad_matched_fuzzy <- squad_matched |>
  left_join(confirmed_fuzzy, 
            by = c("wikipedia_link_player" = "wikipedia_link_2026")) |>
  mutate(
    # Where we had no player_id but fuzzy found a match, use the fuzzy one
    player_id = coalesce(player_id, player_id_fjelstul),
  ) |>
  select(-player_id_fjelstul)


# FIFA reports 891 vs 557
# Checking; currently failed to match 6, close enough for current purposes
# TODO could follow up on this in the future
squad_matched_fuzzy %>% 
  count(flag_fuzzy_match, !is.na(player_id))

squad_matched_fuzzy %>% 
  count(!is.na(player_id))


# ============================================================
# STEP 7: Assign player_id
# Matched players keep their Fjelstul player_id
# Unmatched players get a new P-XXXXX_newLER id
# ============================================================

set.seed(2026)  # for reproducibility of new IDs

# How many new IDs do we need?
n_new <- sum(is.na(squad_matched$player_id))

# Draw from range that doesn't collide with existing Fjelstul IDs
existing_nums <- players_hist |>
  pull(player_id) |>
  str_extract("(?<=P-)\\d+") |>
  as.integer() |>
  na.omit()

new_nums <- sample(
  setdiff(10000:99999, existing_nums),
  size = n_new,
  replace = FALSE
)

# Assign sequentially to unmatched rows
squad_matched_fuzzy <- squad_matched_fuzzy |>
  mutate(
    new_id_pool = NA_character_,
    new_id_pool = {
      pool <- paste0("P-", str_pad(new_nums, 5, pad = "0"), "_newLER")
      idx  <- which(is.na(player_id))
      new_id_pool[idx] <- pool
      new_id_pool
    },
    player_id = coalesce(player_id, new_id_pool)
  ) |>
  select(-new_id_pool)

# ============================================================
# STEP 8: Build the final squad_2026 tibble
# Matching Fjelstul column structure
# ============================================================

squad_2026 <- squad_matched_fuzzy |>
  # adding in info for this year
  mutate(year = 2026,
         start_date = as.Date("2026-06-11"),
         end_date = as.Date("2026-07-19"),
         host_country = "Canada, Mexico, United States", 
         count_teams = 48,
         tournament_name = "2026 FIFA Men's World Cup"
         ) %>% 
  # if they disagree, I am using this years spelling/accents/capitalizations
    # could change that here if needed via a mutate
  select(
    year, start_date, end_date, host_country, 
    count_teams, tournament_name,
    team_id,
    team_name,
    team_code,
    player_id,
    family_name,
    given_name,
    shirt_number,
    squad_position_name,
    squad_position_code,
    birth_date,
    wikipedia_link_player,
    # keep for records in case something goes wrong later
    flag_fuzzy_match
  ) %>% 
  mutate(age_days = start_date - birth_date,
         age = lubridate::time_length(start_date - birth_date, "years"))

# ============================================================
# STEP 9: Export output
# ============================================================

# If not already loaded, load historical data 
squads_1930_2022 <- readRDS("data_prepared/dfsquads_1930_2022_a.rds")

# Combine
squads_1930_2026 <- bind_rows(squads_1930_2022, squad_2026)

# .csv files for documentation/sharing
# New scrapped data
write_csv(squad_2026, "data_prepared/dfsquad_2026_b.csv")
# Full combined data
write_csv(squads_1930_2026, "data_prepared/squads_1930_2026_b.csv")

# .rds files for ease of use in R 
write_rds(squad_2026, "data_prepared/dfsquad_2026_b.rds")
write_rds(squads_1930_2026, "data_prepared/dfsquads_1930_2026_b.rds")


# ============================================================
# END
# ============================================================
