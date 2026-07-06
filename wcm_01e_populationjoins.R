# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01e_populationjoins: 

# Updating data with some additional joins based on some additional question/curiosities
  # Country population
  # Note that 2024 population is used for 2026 as closest/easily available data

# Initial code outline with Claude Sonnet 4.6 set to High
  # Manually added in UK countries (need them separate for FIFA)
  # Some missing values on defunct countries


library(tidyverse)
library(WDI)

# Load existing squad data
dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_1930_2026_d.rds")


# ── DOWNLOAD WDI POPULATION DATA (1960–2026) ────────────────────────

pop_wdi <- WDI(
  indicator = c(population = "SP.POP.TOTL"),
  start     = 1960,
  end       = 2026,
  extra     = TRUE
) |>
  as_tibble() |>
  select(iso3c, year, population) |>
  filter(!is.na(iso3c), !is.na(population))

# Some overall totals to remove
pop_wdi <- pop_wdi %>% 
  filter(iso3c != "")



# ── DEFINE KNOWN NON-MATCHES TO SET ASIDE ───────────────────────────
# These are codes we know WDI won't cover — 
# British nations handled separately later
# We also expect some defunct states that predate WDI coverage, we'll wait on those...

expected_na_codes  <- c("ENG", "SCO", "WAL", "NIR")


# ── STEP 5: DIAGNOSE — FIND UNEXPECTED NON-MATCHES ──────────────────────────
# These are codes that are NOT in our expected_na list but also don't appear
# in WDI. These need to be either added to code_remap or expected_na_codes.

unexpected_nonmatches <- dfsquads_1930_2026 |>
  filter(!team_code %in% expected_na_codes) |>
  distinct(team_code, team_name) |>
  anti_join(pop_wdi, by = c("team_code" = "iso3c")) |>
  arrange(team_name)

cat("=== UNEXPECTED NON-MATCHES ===\n")
cat("These need entries added to code_remap or expected_na_codes:\n\n")
print(unexpected_nonmatches)

# Also show a summary of ALL codes being set aside as expected NAs
cat("\n=== CODES SET ASIDE AS EXPECTED NAs ===\n")
dfsquads_1930_2026 |>
  filter(team_code %in% expected_na_codes) |>
  distinct(team_code, team_name) |>
  arrange(team_code) |>
  print()

# ── Defunct countries: Manually add in small number of values ── 
# Small number of missing, could search for files, but...
  # easier to just Google and manually fill in...
pop_defunct <- dfsquads_1930_2026 %>% 
  filter(team_code %in% (unexpected_nonmatches %>% pull(team_code)),
         year >1970) %>% 
  distinct(year, team_code, team_name) %>% 
  arrange(year, team_code) %>% 
  mutate(population = c(16900000, #1974 DDR       East Germany      
                        21200000, #1974 YUG       Yugoslavia
                        15370000, #1982 CSK       Czechoslovakia
                        270000000, #1982 SUN       Soviet Union  
                        22600000, #1982 YUG       Yugoslavia 
                        281700000, #1986 SUN       Soviet Union   
                        15680000, #1990 CSK       Czechoslovakia 
                        288600000, #1990 SUN       Soviet Union 
                        23800000, #1990 YUG       Yugoslavia 
                        11000000, #1998 YUG       Yugoslavia
                        10700000  #2006 SCG       Serbia and Montenegro* *
                                        # *(called Yugoslavia in some contexts)
                        )) %>% 
  mutate(pop_2024 = population, #Could leave as NA or fill in as value
         defunct_country = 1)

# ── UK as separate countries in FIFA ── 
# Data for each country from 1971-2024 collected from:  
# https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/timeseries/

pop_uk <- bind_rows(
  # england <-
  read_csv("data_population/england.csv", 
           col_names = c("year", "population"), skip = 8) %>% 
    mutate(team_name = "England", 
           team_code = "ENG"),
  # northernireland <-
  read_csv("data_population/northernireland.csv", 
           col_names = c("year", "population"), skip = 8) %>% 
    mutate(team_name = "Northern Ireland", 
           team_code = "NIR"),
  # scotland <-
  read_csv("data_population/scotland.csv", 
           col_names = c("year", "population"), skip = 8) %>% 
    mutate(team_name = "Scotland", 
           team_code = "SCO"),
  #wales <-
  read_csv("data_population/wales.csv", 
           col_names = c("year", "population"), skip = 8) %>% 
    mutate(team_name = "Wales", 
           team_code = "WAL")
) # end bind_rows for 4 UK countries


# Most recent as a constant population regardless of year 
pop_uk_2024 <- pop_uk %>% 
  filter(year == 2024) %>% 
  select(-year) %>% 
  rename(pop_2024 = population)

pop_uk <- pop_uk %>% 
  left_join(pop_uk_2024,
            by = join_by(team_name, team_code)) %>% 
  ### I will change 2024 to 2026 as as closest estimate 
  mutate(year = case_when(
    year == 2024 ~ 2026,
    TRUE ~ year))


# ── Rest of POPULATION from WDI ──────────────────────────────────────────────────
# Only run this after unexpected non-matches figured out

# Most recent as a constant population regardless of year 
pop_wdi_2024 <- pop_wdi %>% 
  filter(year == 2024) %>% 
  select(-year) %>% 
  rename(pop_2024 = population)

pop_wdi <- pop_wdi %>% 
  left_join(pop_wdi_2024,
            by = join_by(iso3c)) %>% 
  ### I will change 2024 to 2026 as as closest estimate for those populations
  mutate(year = case_when(
    year == 2024 ~ 2026,
    TRUE ~ year))

# ── Bind all pop data ── 

pop_wdi_defunct_uk <- bind_rows(pop_wdi %>% 
                                  rename(team_code = iso3c), 
                                pop_defunct, 
                                pop_uk) %>% 
  select(-team_name)


# ── JOIN all Population to Squad ── 

dfsquads_1930_2026_pop <- dfsquads_1930_2026 %>% 
  left_join(pop_wdi_defunct_uk,
            by = join_by(year, team_code))


# ── FINAL JOIN QUALITY CHECK ─────────────────────────────────────────

cat("\n=== JOIN SUMMARY ===\n")
dfsquads_1930_2026_pop |>
  group_by(year < 1971) %>% 
  summarise(
    rows         = n(),
    with_pop     = sum(!is.na(population)),
    missing_pop  = sum(is.na(population)),
    pct_matched  = round(with_pop / rows * 100, 1),
    .groups = "drop"
  ) |>
  print()

# ============================================================
# WRITE FILES
# ============================================================

# .csv files for documentation/sharing
write_csv(dfsquads_1930_2026_pop, "data_prepared/dfsquads_1930_2026_e.csv")

# .rds files for ease of use in R 
write_rds(dfsquads_1930_2026_pop, "data_prepared/dfsquads_1930_2026_e.rds")


# ============================================================
# END
# ============================================================
