# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_03_dataanalysisviz: 

# Slightly more curated, cleaned up visualizations and tables, based on messy explorations in code_02_dataexploration

# Used as basis for blog post; see ReadMe for more info


library(tidyverse)
library(ggthemes)
library(ggrepel)
library(broom)

#----------------------------------- 
########## Setting colors
#----------------------------------- 
paletteer_d("RColorBrewer::Set1")
paletteer_d("RColorBrewer::Spectral")

palette_red <- "#E41A1CFF"
palette_blue <- "#377EB8FF"
palette_green <- "#4DAF4AFF"

#----------------------------------- 
########## Data load, contains all years
#----------------------------------- 
# Updating this to most recent data/squads_1930_2026_final and then _pop as new info added 

dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_final_1930_2026.rds") %>% 
  # For graphing purposes, I like them in this order
  mutate(squad_position_name = 
           factor(squad_position_name,
                  levels = c("goal keeper", "defender", 
                             "midfielder", "forward"), 
                  labels = c("Goal keeper", "Defender", 
                             "Midfielder", "Forward"),
                  ordered = TRUE))

#----------------------------------- 
########## Data filtering for primary analysis
#----------------------------------- 
# Expansion era of 1982 onwards
year_start <- 1982

dfsquads <- dfsquads_1930_2026 %>% 
  filter(year >= year_start) 


#----------------------------------- 
# Main overall age graph
#----------------------------------- 
########## FIFA noting more 40+ in 2026 than all other years
  # Messy notes: 
    # Fernando Muslera, Uruguay turns 40 after World Cup start date, but before his teams game... FIFA article counts him as over 40
   # 1970 Soviet Union Lev Yashin was an unused squad member
dfsquads_1930_2026 %>%
  filter(age >=40) %>% 
  group_by(year >= 2026) %>% 
  arrange(year, desc(age)) %>% 
  ungroup() %>% 
  rename(Position = squad_position_name) %>% 
  select(year, team_name, given_name, family_name, Position, age) 



# Couple of labels
labels_oldest <- bind_rows(
  # Oldest player ever
  dfsquads_1930_2026 %>%
    slice_max(age, n = 1),
  # Oldest player in 2026
  dfsquads_1930_2026 %>%
    filter(year == 2026) %>%
    slice_max(age, n = 1)
)

# Overall main player age graph
dfsquads_1930_2026 %>% 
  ggplot(aes(x = year, y = age)) +
  geom_jitter(aes(color = age > 40),
              height = 0, width = .8, alpha=.3) +
  scale_color_manual(
    values = c(
      "FALSE" = "grey",
      "TRUE"  = palette_red
    ),
    # name = "Age > 40"
    guide = "none"
  ) + 
  geom_text_repel(
    data = labels_oldest,
    aes(label = paste0(given_name, ", ", team_name, " ", year," (Age ", round(age, 1), ")")),
    size = 2,
    # The label to data connector
    segment.color = "grey",
    segment.size = 0.5,
    segment.alpha = 1,
    min.segment.length = 0
  ) +
  geom_hline(
    yintercept = 40,
    color = palette_red,
    linewidth = .5,
    linetype = "dashed"
  ) +
  geom_smooth(se=FALSE, color = "darkgrey") + 
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads_1930_2026$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1930-2026) Player Ages",
       subtitle = "Players 40+ Years Old (red)",
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal()


# Overall main team age graph, average age by team
  # Just somewhat easier to see with less individual points
dfsquads_1930_2026 %>% 
  group_by(year, team_name) %>% 
  summarize(age = mean(age, na.rm=TRUE),
            .groups = "drop") %>% 
  ggplot(aes(x = year, y = age)) +
  geom_jitter(aes(color = age >= 30),
              height = 0, width = .8, alpha=.2) +
  geom_smooth(se=FALSE, color = "darkgrey") +
  scale_color_manual(
    values = c(
      "FALSE" = palette_blue,
      "TRUE"  = palette_red),
    # name = "Age > 40"
    guide = "none"
  ) + 
  geom_hline(
    yintercept = 30,
    color = palette_red,
    linewidth = .5,
    linetype = "dashed"
  ) +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads_1930_2026$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1982-2026) Team Mean Ages",
       subtitle = "Teams 30+ Years Old (red)",
       x = "Year", y = "Mean Team Age (Years)") + 
  theme_minimal()


# Oldest teams?
# 3 of the top 5 oldest teams are in 2026
dfsquads_1930_2026 %>% 
  group_by(year, team_name) %>% 
  summarize(mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  arrange(desc(mean_age)) %>% 
  filter(mean_age >= 30)





#----------------------------------- 
############ Sample sizes 
#----------------------------------- 
# Table display of sample sizes 
dfsquads %>% 
  group_by(year, team_code) %>% 
  summarize(`Players per Team` = n()) %>% 
  group_by(year) %>% 
  summarize(`Total Teams` = n(),
            `Total Players` = sum(`Players per Team`)) %>% 
  rename(Year = year) # %>% filter(Year %in% c(1982, 2026))
            
#----------------------------------- 
########## Age over time
#----------------------------------- 
# What stat/summary to focus on? 
### summarydf used for visuals, 
  # so choosing names for display rather than tidy name formats
summarydf <- dfsquads %>%
  group_by(year) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    SD   = sd(age, na.rm = TRUE),
    IQR = IQR(age, na.rm = TRUE),
    Min  = min(age, na.rm = TRUE),
    Max  = max(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    # exploration to justify choice of 95th
    `90th` = quantile(age, probs = .90, na.rm = TRUE),
    `85th` = quantile(age, probs = .85, na.rm = TRUE),
    `80th` = quantile(age, probs = .80, na.rm = TRUE),
    `75th` = quantile(age, probs = .75, na.rm = TRUE),
    # any movement on the lower end?
    `25th` = quantile(age, probs = .25, na.rm = TRUE),
    `20th` = quantile(age, probs = .20, na.rm = TRUE),
    `15th` = quantile(age, probs = .15, na.rm = TRUE),
    `10th` = quantile(age, probs = .10, na.rm = TRUE),
    `05th` = quantile(age, probs = .05, na.rm = TRUE)
  ) 


##### Which statistics to plot...
# Order here does determine placement in graph

# An aside on my choice of percentile of 95th... 
  # Max will jump around based on a single outlier, but higher percentiles will be more stable
  # I picked 95, but want to demonstrate that is not cherry-picking
stats_to_plot <- c("75th", "80th", "85th", "90th", "95th", "Max")

# What about lower ends of age?
stats_to_plot <- c("Min", "05th", "10th", "15th", "20th", "25th")

# Variation increases (not surprising if upper is increasing and lower is holding stable)
stats_to_plot <- c("SD", "IQR")

# Indications of any 'aging' of squads indicates increasingly old
stats_to_plot <- c("Mean", "Median", "95th")

  ### Plotting selected stats_to_plot
summarydf %>%
  pivot_longer(
    -year,
  ) %>% 
  filter(name %in% stats_to_plot) %>% 
  # to control order/placement of plots
  mutate(name = factor(name, 
                       levels = stats_to_plot
                       )) %>% 
  ggplot(aes(year, value)) +
  geom_line(color=palette_blue) +
  geom_smooth(method = "lm", se=FALSE, color = palette_red) +
  geom_point(color=palette_blue) +
  facet_wrap(~ name , scales = "free_y"
  ) + # nrow=
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(summarydf$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages", 
       x = "Tournament Year", y = "Age") + 
  theme_minimal()

# But let's keep the magnitude in mind
stats_to_plot <- c("Mean", "Median", "75th", "80th", "85th", "90th", "95th", "Max")
summarydf %>%
  filter(year %in% c(1982, 2026)) %>% 
  select(year, all_of(stats_to_plot)) %>% 
  rename(Year = year) %>% 
  mutate(Year = as.character(Year)) %>% 
  {
    bind_rows(
      .,
      summarise(
        .,
        Year = "Change",
        across(-Year, ~ diff(.x)) %>% round(1)
      )
    )
  }

##### END: Which statistics to plot...



### Coefficient
# Nice to show meaningful coefficients, center year at start
dfsquads <- dfsquads %>% mutate(`Years Since 1982` = year - year_start)
model_year <- lm(age ~ `Years Since 1982`, data = dfsquads) 
model_year %>% tidy() %>% select(term, estimate)

# Every World Cup (4 years), average age increases by  
(model_year$coefficients[2]*4) %>% round(2) # years
((model_year$coefficients[2]*4)*365.25) %>% round(2)   # translated to days
  


#----------------------------------- 
########## Position: Goalies vs Outfielders
#----------------------------------- 
########## Is it just goalies? 

# Repeat and modify "Overall big age graph"
dfsquads %>% 
  ggplot(aes(x = year, y = age,
             color=squad_position_name)) +
  geom_jitter(height = 0, width = .8, alpha=.2) +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Position") +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages",
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal()

# Zooming in to the mean
dfsquads %>% 
  group_by(year, squad_position_name) %>% 
  summarize(Mean = mean(age, na.rm = TRUE)) %>% 
  ggplot(aes(x = year, y = Mean,
             color=squad_position_name)) +
  # geom_jitter(height = 0, width = .8, alpha=.2) +
  geom_point() +
  geom_smooth(se=FALSE) +
  #geom_line() +
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages",
       x = "Year", y = "Mean Player Age (Years)") + 
  theme_minimal()

# Goal keepers are older, and increasing more... but all positions are increasing
  # midfielders the least
# Regression of each position by year 
model_yearsbyposition <- lm(age ~ `Years Since 1982` * Position, 
                            data = dfsquads %>% 
                              mutate(Position = squad_position_name))
emmeans::emtrends(model_yearsbyposition,
                  ~ Position, 
                  var = "Years Since 1982") %>%
  # visual clean up
  as.data.frame() %>%
  select(Position,
         `Years Since 1982.trend`,
         lower.CL,
         upper.CL) %>%
  # Change to per WC every 4 year
  mutate(across(where(is.numeric), ~ round(.x*4*365.25, 2))) %>% 
  rename(`Age change (days) per WC`= `Years Since 1982.trend`,
         `CI Lower` = lower.CL, `CI Upper` = upper.CL)


# 1982 vs 2026 change over 44 years in days
  # To keep in order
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
    `change (days)`  = round((diff(value) * 365.25), 0),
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
# Age by Confederation? 
#----------------------------------- 
########## It does differ by confederation: Not a continuous upward trajectory for European or African teams, driven by all the other confederations 

grouping_var <- "confederation_code"
dfsquads %>%
  # filter(year != "2026") %>% 
  filter(confederation_code != "OFC") %>% # Just 3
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
  scale_color_brewer(palette = "Set1", 
                     name = "Position") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  facet_wrap(split~.,nrow=1) + 
  labs(title = "Men's World Cup, Player Ages (1982-2026)", 
       caption = "Excluding OFC, n = 3", 
       x = "Year", y = "Mean Player Age (Years)") + 
  theme_minimal() + 
  theme(plot.caption = element_text(size = 7))

#----------------------------------- #----------------------------------- 
########## What DOESN'T seem to matter 
#----------------------------------- #----------------------------------- 

#----------------------------------- 
########## Population 
#----------------------------------- 
# As the WC has expanded, perhaps smaller countries are qualifying? And fielding older teams? 
# Beyond some outliers, no real evidence of this 

# Couple of labels
labels_outliers <- bind_rows(
  dfsquads %>% 
    group_by(year, team_name) %>% 
    summarize(pop = mean(population, na.rm = TRUE), 
              pop_2024 = mean(pop_2024, na.rm = TRUE),
              mean_age = mean(age, na.rm = TRUE),
              .groups = "drop") %>%
    filter(pop_2024 < 1000000 | pop_2024 > 1000000000)
)

# Population vs Mean Team Age
dfsquads %>% 
  group_by(year, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  # Just outliers?
  # filter(log(pop) > 6 & log(pop) < 9) %>% 
  ggplot(aes(x=pop_2024, y=mean_age, 
             # color = confederation_code
  )) + 
  geom_point(alpha = .3) + 
  geom_smooth(se=FALSE, color = palette_blue) + 
  geom_smooth(data = . %>%
                filter(pop_2024 > 1000000 & pop_2024 < 1000000000),
              se=FALSE, color = palette_red, 
              linetype = "dashed") +
  geom_text_repel(
    data = labels_outliers,
    aes(label = paste0(team_name, ", ", year)),
    size = 2,
    # The label to data connector
    segment.color = "grey",
    #segment.size = 0.5,
    segment.alpha = 1,
    min.segment.length = 0
  ) +
  scale_x_log10(labels = scales::label_comma()) +
  labs(title = "Men's World Cup (1982-2026), Mean Team Age vs Country Population", 
       caption = "Red dashed line excludes n = 4 outliers",
       x = "Country Population (2024, log 10 scaled)", y = "Mean Team Age (Years)") + 
  theme_minimal() + 
  theme(plot.caption = element_text(size = 6))

#----------------------------------- 
########## FIFA rankings 
#----------------------------------- 
# Very slight tendency for better ranked teams to be a bit older, but primarily when zooming in to the Top 5 or Top 10

dfsquads %>%
  filter(year >= 1992) %>% 
  #filter(fifa_rank <= 10) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    #`95th` = quantile(age, probs = .95, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x = fifa_rank, 
             y = Mean)) + 
  geom_point(alpha = .2) +
  geom_smooth(se = FALSE, color = palette_blue) +
  scale_x_continuous(
    limits = c(1,NA), 
    breaks = c(1, 10, 20, 30, 40, 50, 60, 80, 100),
    expand = expansion(mult = 0.02)
    #expand = expansion(mult = c(0, 0)),
    # breaks = seq(1, 105, by = 20)
    # breaks = c(1, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100),
  ) +
  labs(title = "Men's World Cup (1992-2026), Mean Team Age vs FIFA Rank", 
       # caption = "",
       x = "Team FIFA Rank (at Tournament Start)", y = "Mean Team Age (Years)") + 
  theme_minimal()

### Repeat, but limiting to top 10 
dfsquads %>%
  filter(year >= 1992) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    #`95th` = quantile(age, probs = .95, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  filter(fifa_rank <= 10) %>% 
  ggplot(aes(x = fifa_rank, 
             y = Mean)) + 
  geom_point(alpha = .2) +
  geom_smooth(se = FALSE, color = palette_blue) +
  scale_x_continuous(
    limits = c(1,NA), 
    breaks = 1:10,
    expand = expansion(mult = 0.02)
    #expand = expansion(mult = c(0, 0)),
    # breaks = seq(1, 105, by = 20)
    # breaks = c(1, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100),
  ) +
  labs(title = "Men's World Cup (1992-2026), Mean Team Age vs FIFA Rank", 
       # caption = "",
       x = "Team FIFA Rank (at Tournament Start)", y = "Mean Team Age (Years)") + 
  theme_minimal()

