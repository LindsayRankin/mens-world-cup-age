# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_02_dataexploration: 

# Exploration is the place for messy code!

# Explorations documenting my thought processes and findings - not yet trying to tell a coherent story

# See later files for cleaner presentation; see ReadMe for more info 


library(tidyverse)
library(ggthemes)
library(ggrepel)
library(broom)

########## Data load, contains all years
  # Updating this to most recent data/squads_1930_2026_final and then _pop as new info added 

dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_final_1930_2026.rds") %>% 
  # For graphing purposes, I like them in this order and capitalized
  mutate(squad_position_name = 
           factor(squad_position_name,
                  levels = c("goal keeper", "defender", 
                             "midfielder", "forward"), 
                  labels = c("Goal keeper", "Defender", 
                             "Midfielder", "Forward"),
                  ordered = TRUE))

########## Data filtering for primary analysis
# Limit to expansion era of 1982 onwards
year_start <- 1982

dfsquads <- dfsquads_1930_2026 %>% 
  filter(year >= year_start) 


########## Sample sizes
# Increasing number of teams
# Increase also in players per team
# Together, overall increase in players per tournament
  # 1970 min of 349

dfsquads %>% 
  group_by(year, team_name) %>% 
  summarize(players_per_team = n(),
            .groups = "drop") %>% 
  group_by(year) %>% 
  summarize(`Total teams` = n()) %>% 
  ggplot(aes(x = year, y = `Total teams`)) + 
  geom_line(linewidth = 1) +
  geom_point()  

dfsquads %>% 
  group_by(year) %>% 
  summarize(`Total players` = n()) %>% 
  ggplot(aes(x = year, y = `Total players`)) + 
  geom_line(linewidth = 1) +
  geom_point()  


########## Player and Teams Counts
### Putting on to one graph
# Create both summaries
plot_sample_df <- dfsquads %>%
  group_by(year) %>%
  summarise(
    total_teams = n_distinct(team_name),
    total_players = n(),
    .groups = "drop"
  )

# Scaling factor
  # Minus 250 just to shift the overlap
scale_factor <- (max(plot_sample_df$total_players)-250) / max(plot_sample_df$total_teams)

ggplot(plot_sample_df, aes(x = year)) +
  geom_line(aes(y = total_players, color = "Players"), linewidth = 1) +
  geom_point(aes(y = total_players, color = "Players")) +

  geom_line(aes(y = total_teams * scale_factor, color = "Teams"), alpha=.5,
            linewidth = 1) +
  geom_point(aes(y = total_teams * scale_factor, color = "Teams"), alpha=.5) +

  scale_y_continuous(
    name = "Total players",
    sec.axis = sec_axis(
      ~ . / scale_factor,
      name = "Total teams"
    )
  ) +
  scale_color_manual(
    values = c("Players" = "steelblue", "Teams" = "firebrick")
  ) +
  scale_x_continuous(
    breaks = sort(unique(dfsquads_1930_2026$year)), # Only use actual years in data
    guide = guide_axis(angle = 45),
    expand = expansion(mult = c(0.02, 0.10)) # extra space on the right
  ) +
  labs(title = "Men's World Cup Expansion Era (1982-2026)",
       subtitle = "Player and Team counts",
       x = "Year") +
  theme_minimal()

#

plot_sample_df %>%
  pivot_longer(-year, names_to = "metric", values_to = "value") %>%
  ggplot(aes(year, value)) +
  geom_line(linewidth = 1) +
  geom_point() +
  facet_wrap(~metric, scales = "free_y", ncol = 1) +
  theme_minimal()


########## Age
# Changes in age
# Easiest to just get a general sense... but zoom out is tough
dfsquads %>% 
  filter(year >=year_start) %>% 
  mutate(year = as.factor(year)) %>% 
  ggplot(aes(x = year, y = age)) + 
  geom_boxplot()

# Summaries 
# summarydf <- dfsquads %>% 
#   group_by(year) %>% 
#   summarize(mean_age = mean(age, na.rm=TRUE),
#             sd_age = sd(age, na.rm=TRUE),
#             min_age = min(age, na.rm=TRUE), 
#             max_age = max(age, na.rm=TRUE)) 
# Used primarily for graphing, so choosing display vs tidy name formats
summarydf <- dfsquads %>%
  group_by(year) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE)
  ) 

# # Too hard to see all at once
# summarydf %>% 
#   mutate(
#     upper_sd = mean_age + sd_age,
#     lower_sd = mean_age - sd_age
#   ) %>% 
#   ggplot(aes(x = year)) + 
#   # Average age
#   geom_line(aes(y = mean_age, color = "Mean"), linewidth = 1) +
#   geom_point(aes(y = mean_age)) +
#   # SD as ribbons
#   geom_ribbon(
#     aes(ymin = mean_age - sd_age,
#         ymax = mean_age + sd_age),
#     fill = "blue",
#     alpha = 0.2
#   ) + 
#   # Min and Max
#   geom_line(aes(y = min_age, color = "Min")) +
#   geom_line(aes(y = max_age, color = "Max")) + 
#   scale_color_manual(
#     name = NULL,
#     values = c(
#       "Mean" = "black",
#       "Min" = "green",
#       "Max" = "green"
#     )
#   )
# Hard code color outside aes to recognized value
#   geom_line(aes(y = min_age), color = "green") 
# Vs map color with name inside aesthetic
#   geom_line(aes(y = min_age, color = "Min"))

# # Just different way to format the same thing
# summarydf %>%
#   mutate(
#     `Mean` = mean_age,
#     `+1 SD` = mean_age + sd_age,
#     `-1 SD` = mean_age - sd_age,
#     `Min` = min_age,
#     `Max` = max_age
#   ) %>%
#   select(year, Mean, `+1 SD`, `-1 SD`, Min, Max) %>%
#   tidyr::pivot_longer(
#     -year,
#     names_to = "Statistic",
#     values_to = "Age"
#   ) %>% 
#   ggplot(
#     aes(year, Age, color = Statistic)) +
#   geom_line()


#----------------------------------- 
# Overall age, main graph 
#----------------------------------- 

# More 40+ in 2026 than all other years, confirming FIFA article
labels_oldest <- bind_rows(
  # Oldest player ever
  dfsquads_1930_2026 %>%
    slice_max(age, n = 1),
  # Oldest player in 2026
  dfsquads_1930_2026 %>%
    filter(year == 2026) %>%
    slice_max(age, n = 1)
)

dfsquads_1930_2026 %>% 
  ggplot(aes(x = year, y = age)) +
  geom_jitter(aes(color = age > 40),
              height = 0, width = .8, alpha=.2) +
  scale_color_manual(
    values = c(
      "FALSE" = "grey70",
      "TRUE"  = "red"
    ),
    # name = "Age > 40"
    guide = "none"
  ) + 
  geom_text_repel(
    data = labels_oldest,
    aes(label = paste0(given_name, ", ", year," (Age ", round(age, 1), ")")),
    size = 2,
    # The label to data connector
    segment.color = "grey",
    segment.size = 0.5,
    segment.alpha = 1,
    min.segment.length = 0
  ) +
  geom_hline(
    yintercept = 40,
    color = "red",
    linewidth = .5,
    linetype = "dashed"
  ) +
  scale_x_continuous(
    breaks = sort(unique(dfsquads_1930_2026$year)), # Only use actual years in data
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.10)) # extra space on the right
  ) +
  labs(title = "Men's World Cup Player Ages",
       subtitle = "Players 40+ Years Old (red)",
       x = "Year", y = "Age") + 
  theme_minimal()


# If I want to show every other WC year if graphs are not fitting well
    # wc_years <- sort(unique(dfsquads_1930_2026$year))
    # 
    # scale_x_continuous(
    #   breaks = wc_years[seq(1, length(wc_years), by = 2)],
    #   guide = guide_axis(angle = 45),
    #   expand = expansion(mult = c(0.02, 0.10))
    # )

# Or manually assign
  # scale_x_continuous(
  #   breaks = c(1930, 1950, 1970, 1990, 2010, 2026),
  #   guide = guide_axis(angle = 45),
  #   expand = expansion(mult = c(0.02, 0.10))
  # )

# Age significantly increases over time 
# Nice to show meaningful coefficiens, center year at start
dfsquads <- dfsquads %>% mutate(`Years Since...` = year - year_start)
lm(age ~ `Years Since...`, data = dfsquads) %>% 
  tidy()

dfsquads %>% 
  ggplot(aes(x = year, y = age)) +
  geom_jitter(height = 0, width = 1.2, alpha=.1) +
  geom_smooth(method = "loess") 


# min_age does not have a clear pattern, has a narrow range

summarydf %>% 
  ggplot(aes(x = year, y = Min)) + 
  geom_line(linewidth = 1) +
  geom_point() + 
  labs(title = "Minimum Age at Men's World Cup 1970-2026",
       x = "Year", y = "Minimum Age") + 
  theme_minimal()




# dfsquads %>% 
#   filter(year >= 1970) %>% 
#   ggplot(aes(x = year, y = age)) +
#   geom_jitter(height = 0, width = 1.2, alpha=.1) +
#   geom_smooth(method = "loess") +
#   geom_line(data = summarydf, aes(x = year, y = min_age)) + 
#   geom_line(data = summarydf, aes(x = year, y = max_age))


# Other indications of any 'aging' of squads indicates increasingly old
summarydf %>%
  select(-Min, -Max, -SD, -IQR) %>% 
  pivot_longer(
    -year,
  ) %>% 
  # to control order/placement of plots
  mutate(name = factor(name, 
                       levels = c("Mean", "Median"  #"Min",
                                  #"Max", 
                                  # "SD", "IQR"
                                  ))) %>% 
  ggplot(aes(year, value)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ name # , scales = "free_y"
             ) + # nrow=
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()
  
# ALSO increasing variability in age (SD, IQR)
summarydf %>%
  select(-Min, -Max, -Mean, - Median) %>% 
  pivot_longer(
    -year,
  ) %>% 
  # to control order/placement of plots
  mutate(name = factor(name, 
                       levels = c(#"Mean", "Median",  #"Min",
                                  #"Max", 
                                  "SD", "IQR"))) %>% 
  ggplot(aes(year, value)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ name, scales = "free_y") + # nrow=
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()  
  

#----------------------------------- 
# Position - Goalies vs Outfielders
#----------------------------------- 

### Is it just goalies? 
dfsquads %>% 
  ggplot(aes(x = year, y = age, color = squad_position_name)) +
  geom_jitter(
    height = 0, width = .8, alpha=.2) +
  geom_smooth(method = "loess", se=FALSE) +
  scale_color_manual(
    values = c(
      "Goal keeper" = "red",
      "Defender" = "purple", 
      "Midfielder" = "blue", 
      "Forward" ="darkgreen"
    ),
    name = "Position"
  ) +
  # scale_color_paletteer_d("wesanderson::AsteroidCity2") +
  # scale_color_paletteer_d("fishualize::Acanthurus_sohal") +
  # scale_color_paletteer_d("fishualize::Etheostoma_spectabile") +
  # scale_colour_paletteer_d("MetBrewer::Egypt") +
  # scale_color_paletteer_d("MexBrewer::Revolucion") +
  # scale_color_paletteer_d("wesanderson::Darjeeling1") +
  scale_color_brewer(palette = "Set1", 
                     name = "Position") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads_1930_2026$year)), # Only use actual years in data
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.10)) # extra space on the right
  ) +
  labs(title = "Men's World Cup Player Ages",
       subtitle = "By position",
       x = "Year", y = "Age") + 
  theme_minimal()


# # Or facet wrap this? 
# dfsquads %>% 
#   ggplot(aes(x = year, y = age)) +
#   geom_jitter(
#     height = 0, width = .8, alpha=.2) +
#   geom_smooth(method = "loess") +
#   # scale_color_manual(
#   #   values = c(
#   #     "Goal keeper" = "red",
#   #     "Defender" = "darkgreen", 
#   #     "Midfielder" = "darkgreen", 
#   #     "Forward" ="darkgreen"
#   #   ),
#   #   name = "Position"
#   # ) + 
#   scale_x_continuous(
#     breaks = sort(unique(dfsquads_1930_2026$year)), # Only use actual years in data
#     guide = guide_axis(angle = 45), 
#     expand = expansion(mult = c(0.02, 0.10)) # extra space on the right
#   ) +
#   labs(title = "Men's World Cup Player Ages",
#        subtitle = "By position",
#        x = "Year", y = "Age") + 
#   facet_wrap(.~squad_position_name) + 
#   theme_minimal()



# Regression of each position by year 
dfsquads <- dfsquads %>% mutate(`Years Since...` = year - year_start,
                                Position = squad_position_name)
lm(age ~ `Years Since...`*Position, data = dfsquads) %>% 
  tidy()


model_yearsbyposition <- lm(age ~ `Years Since...` * Position, data = dfsquads)
emmeans::emtrends(model_yearsbyposition, ~ Position, var = "Years Since...")



# # 1982 vs 2026 change over 44 years in years and days
# # cleaner code below...
# dfsquads %>%
#   filter(year %in% c(1982, 2026)) %>%
#   group_by(year, squad_position_name) %>%
#   summarise(
#     Mean = mean(age, na.rm = TRUE),
#     Median = median(age, na.rm = TRUE),
#     `95th` = quantile(age, 0.95, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   pivot_wider(
#     names_from = year,
#     values_from = c(Mean, Median, `95th`)
#   ) %>%
#   mutate( 
#     `Mean change (years)` = Mean_2026 - Mean_1982,
#     `Mean change (days)` = Mean_2026 - Mean_1982,
#     `Median change (years)` = Median_2026 - Median_1982,
#     `Median change (days)` = Median_2026 - Median_1982,
#     `95th change (years)` = `95th_2026` - `95th_1982`,
#     `95th change (days)` = `95th_2026` - `95th_1982`
#   ) %>%
#   mutate(across(contains("(days)"), ~ round((.x
#                                              *365.25 # change in days
#   ), 2))) %>% 
#   mutate(across(contains("(years)"), ~ round(.x
#                                              , 2))) %>% 
#   select(squad_position_name, contains("change")) %>% 
#   rename(Position = squad_position_name)

# 1982 vs 2026 change over 44 years in years and days
stats_to_plot <- c("Mean", "Median", "95th")

dfsquads %>%
  filter(year %in% c(1982, 2026)) %>%
  group_by(year, squad_position_name) %>%
  summarise(
    Mean   = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    `95th` = quantile(age, 0.95, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = all_of(stats_to_plot),
    names_to = "stat",
    values_to = "value"
  ) %>%
  mutate(
    stat = factor(stat, levels = stats_to_plot)
  ) %>%
  group_by(squad_position_name, stat) %>%
  summarise(
    `change (years)` = round(diff(value), 2),
    `change (days)`  = round(diff(value) * 365.25, 2),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = stat,
    values_from = c(`change (years)`, `change (days)`),
    names_glue = "{stat} {.value}"
  ) %>%
  select(
    squad_position_name,
    unlist(lapply(
      stats_to_plot,
      \(x) c(
        paste0(x, " change (years)"),
        paste0(x, " change (days)")
      )
    ))
  ) %>%
  rename(Position = squad_position_name)





#----------------------------------- 
# Conferences, Team Performance
#----------------------------------- 
# Some new joins
### Could it be driven by certain conferences? 
# Many players identified as talents when young are developed in Europe; diasporas and dual nationals have choices of which teams to join 

# What about better vs worse teams? 
dfsquads %>% 
  filter(year != 2026) %>% 
  count(team_progress)

# # 1982 was the weird exception that had first group stage and second group stage 
# dfsquads %>% 
#   filter(year != 2026) %>% 
#   count(team_progress, year)


dfsquads <- dfsquads %>% 
  mutate(team_progress_groups = case_when(
         team_progress %in% c("group stage", "first group stage", "second group stage") ~ "group stage",
         team_progress %in% c("round of 16") ~ "round of 16",
         team_progress %in% c("quarter-finals", "third-place match", "final") ~ "quarter-finals and beyond")) %>% 
  mutate(team_progress_groups = factor(team_progress_groups, 
                                       level = c("group stage", "round of 16", "quarter-finals and beyond"), 
                                       ordered = TRUE)) 



# Try different grouping variables
grouping_var <- "team_progress_groups" # No differences
grouping_var <- "confederation_code" # See below to break this down
grouping_var <- "confederation_name" # Same as prior but names vs abbrev
grouping_var <- "region_name"

dfsquads %>%
  filter(year != "2026") %>% 
  group_by(year, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(year, Mean, color=!!sym(grouping_var))) +
  #geom_line() +
  geom_point() +
  geom_smooth(se=FALSE) +
  # facet_wrap(~ name # , scales = "free_y"
  # ) + # nrow=
  scale_color_brewer(palette = "Paired", 
                     name = "Team Success") + 
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()

# Increasing age in most conferences... but 
# Not increasing age among European and African teams since 1980
grouping_var <- "confederation_code"
dfsquads %>%
 # filter(year != "2026") %>% 
  group_by(year, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate(split = case_when(
    confederation_code %in% c("UEFA", "CAF") ~ "UEFA and CAF",
    TRUE ~ "Other Confederations"
  ) %>% 
    factor(level = c("UEFA and CAF", "Other Confederations"), 
           ordered = TRUE) # graphing order
  ) %>% 
  ggplot(aes(year, Mean, color=!!sym(grouping_var))) +
  #geom_line() +
  geom_point() +
  geom_smooth(se=FALSE) +
  # facet_wrap(~ name # , scales = "free_y"
  # ) + # nrow=
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  facet_wrap(split~.,nrow=1) + 
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()









  
grouping_var <- "team_name"
dfsquads %>%
  #filter(year != "2026") %>% 
  filter(confederation_code %in% c("UEFA", "CAF")) %>% 
  group_by(year, confederation_code, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(year, Mean, color=!!sym(grouping_var))) +
  #geom_line() +
  geom_point() +
  geom_smooth(se=FALSE) +
  # facet_wrap(~ name # , scales = "free_y"
  # ) + # nrow=
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  facet_wrap(confederation_code~.,nrow=1) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()


### Who are some of the younger teams? 
grouping_var <- "team_name"
dfsquads %>%
  #filter(year != "2026") %>% 
  #filter(confederation_code %in% c("UEFA", "CAF")) %>% 
  group_by(year, confederation_code, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  #group_by(year, confederation_code) %>% 
  slice_min(order_by = Mean, n=5)


# Manually exploring, break up of Yugoslavia 
grouping_var <- "team_name"
dfsquads %>%
  #filter(year != "2026") %>% 
  filter(team_name %in% c(
                          "Bosnia and Herzegovina", "Croatia", "Serbia", "Serbia and Montenegro", "Yugoslavia"
                          )) %>% 
  group_by(year, confederation_code, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(year, Mean, color=!!sym(grouping_var))) +
  #geom_line() +
  geom_point() +
  geom_smooth(se=FALSE) +
  # facet_wrap(~ name # , scales = "free_y"
  # ) + # nrow=
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  facet_wrap(confederation_code~.,nrow=1) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()



#----------------------------------- 
# Awards
#----------------------------------- 
 # Explored this, but ultimately it is too much like outliers in focusing on few extreme individuals... also realized how much it depends on the overall team staying in the tournament long enough for a player to matter
# Boots started in 1930
# Balls started in 1978
# Golden Glove started in 1994
# Best Young Player started in 1958; max age 22?


dfsquads_1930_2026 %>%
  filter(year >= 1980) %>% 
  filter(year != "2026") %>% 
  filter(award_count > 0) %>% 
  #filter(`Golden Glove` | `Golden Boot` | `Silver Boot` | `Bronze Boot`) %>% 
  pivot_longer(cols = c(`Golden Glove`, 
                        #`Golden Boot`, #`Silver Boot`,`Bronze Boot`,
                        `Golden Ball`, `Silver Ball`,`Bronze Ball`
                        )) %>% 
  mutate(name = factor(name, 
                       levels = c("Golden Glove", "Golden Boot", "Silver Boot", "Bronze Boot",
                                  "Golden Ball", "Silver Ball", "Bronze Ball"),
                       ordered = TRUE)) %>% 
  filter(value == TRUE) %>% 
  group_by(year, name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(year, Mean, color=name)) +
  #geom_line() +
  geom_point(alpha=.5) +
  geom_smooth(se=FALSE) +
  # facet_wrap(~ name # , scales = "free_y"
  # ) + # nrow=
  scale_x_continuous(
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()


#----------------------------------- 
# Population
#----------------------------------- 
#### Considering countries by population

# One outlier is China qualified in 2002
dfsquads %>%
  group_by(year, team_name) %>% 
  summarize(pop_2024 = mean(pop_2024, na.rm = TRUE), #same values by group
            .groups = "drop") %>% 
  ggplot(aes(x=log(pop_2024))) + 
  geom_histogram()


### Population of country vs age of squad
dfsquads %>% 
  group_by(year, confederation_code, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  # Just outliers?
  # filter(log(pop) > 14 & log(pop) < 20) %>% 
  ggplot(aes(x=log(pop), y=mean_age, 
             # color = confederation_code
             )) + 
  geom_point(alpha = .3) + 
  geom_smooth(se=FALSE) + 
  geom_smooth(data = . %>% 
                filter(log(pop) > 14 & log(pop) < 20), 
              color = "red", se=FALSE)

# Who are the young teams? Could label them
dfsquads %>% 
  group_by(year, confederation_code, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  filter(mean_age < 25)
# Who are the small countries on left of graph? 
dfsquads %>% 
  group_by(year, confederation_code, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  slice_min(order_by = pop, n = 4)
# Oldest teams?
  # 3 of the top 5 oldest teams are this year
dfsquads %>% 
  group_by(year, confederation_code, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  slice_min(order_by = desc(mean_age), n = 5)


# Because squad size does vary a bit over time, one per team
dfsquads %>% 
  filter(team_name != "China") %>% 
  group_by(year, confederation_code, team_name) %>%
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>%
  ggplot(aes(x=year, y = log(pop_2024) # keep constant
  )) + 
  geom_point(alpha = .3) + 
  geom_smooth(se=FALSE)






#----------------------------------- 
#### FIFA rankings
#----------------------------------- 

dfsquads %>%
  filter(year >= 1992) %>% 
  group_by(year, team_name) %>%
  summarize(
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x=fifa_rank)) + 
  geom_histogram()

# Very slight tendency for better ranked teams to be a bit older, but primarily when zooming in to the Top 5 or Top 10
dfsquads %>%
  filter(year >= 1992) %>% 
  #filter(fifa_rank <= 10) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x = 
               #log(fifa_rank), 
               fifa_rank, 
             y = Mean)) + 
  geom_point(alpha = .2) +
  geom_smooth() +
  theme_minimal()

# Over a year difference there, but does feel a bit like cherry picking to cut at 10
dfsquads %>%
  filter(year >= 1992) %>% 
  filter(fifa_rank <= 10) %>% 
  group_by(year, team_name, fifa_rank) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    .groups = "drop") %>% 
  group_by(fifa_rank) %>%
  summarize(
    Mean = mean(Mean, na.rm = TRUE),
    Median = median(Median, na.rm = TRUE),
    .groups = "drop") %>% 
  filter(fifa_rank %in% c(1, 10))







# Chop FIFA rank into groups?  
dfsquads %>%
  filter(year >= 1992) %>% 
  group_by(year, team_name) %>%
  summarize(
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% pull(fifa_rank) %>% quantile(probs = c(0,.25,.5,.75, 1))  
  

# But does age change over time differently for top teams? 
# No real pattern 
dfsquads %>%
  filter(year >= 1992) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate(fifa_rank_group = case_when(
    fifa_rank <=5 ~ "Top 5",
    fifa_rank <= 10 ~ "Top 10",
    fifa_rank <= 20 ~ "Top 20",
    fifa_rank <= 30 ~ "Top 30",
    TRUE ~ "Rest"
  )) %>% 
  mutate(fifa_rank_group = factor(fifa_rank_group, 
                                  levels = c("Top 5", "Top 10", "Top 20", "Top 30", "Rest"),
                                  ordered = TRUE)) %>% 
  ggplot(aes(x = year, y = Mean, color = fifa_rank_group)) + 
  geom_point() +
  geom_smooth() +
  theme_minimal()






