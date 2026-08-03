# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_03_dataanalysisviz: 

# Primarily focusing on means (and linear regression), and upper percentiles to visualize changes over time

# Slightly more curated, cleaned up visualizations and tables, based on messy explorations in code_02_dataexploration

# But before more sophisisticated analyses persued in code_04_

# Used as partial basis for blog post; see ReadMe for more info


library(tidyverse)
library(ggthemes)
library(ggrepel)
library(broom)

#----------------------------------- 
########## Setting colors
#----------------------------------- 
# paletteer::paletteer_d("RColorBrewer::Set1")
# paletteer::paletteer_d("RColorBrewer::Spectral")

palette_red <- "#E41A1CFF"
palette_blue <- "#377EB8FF"
palette_green <- "#4DAF4AFF"
palette_purple <- "#984EA3FF"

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

# dfsquads_1930_2026 %>%
#   filter(age >=40, year == 2026) %>% 
#   arrange(desc(age)) %>% 
#   mutate(Name = paste0(ifelse(is.na(given_name), 
#                               "", # no given_name Vozinha
#                               given_name), 
#                        " ", family_name),
#          Age = round(age, 1)) %>% # use fmt_number
#   select(Name,
#          Team = team_name,
#          Position = squad_position_name,
#          Age) %>% 
#   gt() %>%   
#   fmt_number(
#     columns = Age,
#     decimals = 1
#   ) %>% 
#   tab_header(title = "2026 World Cup Players Over 40 Years Old")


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
########## Sample size graphs - teams and players
#----------------------------------- 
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
    name = "Total Players",
    breaks = c(526, 705, 736, 831, 1248),
    sec.axis = sec_axis(
      ~ . / scale_factor,
      name = "Total Teams",
      breaks = c(24, 32, 48)
    )
  ) +
  scale_color_manual(
    values = c("Players" = palette_blue, "Teams" = palette_red),
    name = ""
  ) +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45),
    expand = expansion(mult = c(0.02, 0.02)) # extra space, equal each side
  ) +
  labs(title = "Men's World Cup Expansion Era (1982-2026)",
       subtitle = "Player and Team Counts",
       x = "Year") +
  theme_minimal() +
  theme(legend.position = "top",
        legend.direction = "horizontal",
        # color axes to match lines
        axis.title.y = element_text(color = palette_blue),
        axis.text.y = element_text(color = palette_blue),
        axis.title.y.right = element_text(color = palette_red),
        axis.text.y.right = element_text(color = palette_red),
        # horizontal line breaks
        panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
        panel.grid.minor.y = element_blank(),
        # remove vertical line breaks
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
        )

#

plot_sample_df %>%
  pivot_longer(-year, names_to = "metric", values_to = "value") %>%
  ggplot(aes(year, value)) +
  geom_line(linewidth = 1) +
  geom_point() +
  facet_wrap(~metric, scales = "free_y", ncol = 1) +
  theme_minimal()






#----------------------------------- 
########## Age distribution at each time
#----------------------------------- 

dfsquads %>%
  ggplot(aes(x=age)) + 
  geom_histogram() + 
  facet_wrap(.~ year, scale = "free_y") + 
  theme_minimal()


age_hist_stats <- dfsquads %>% 
  group_by(year) %>% 
  summarize(Mean = mean(age, na.rm = TRUE),
            Median = median(age, na.rm = TRUE),
            Skew = e1071::skewness(age),
            `95th` = quantile(age, prob = .95, na.rm=TRUE),
            `99th` = quantile(age, prob = .99, na.rm=TRUE))

dfsquads %>%
  ggplot(aes(x=age)) + 
  geom_histogram() + 
  geom_vline(data = age_hist_stats, aes(xintercept=Mean), 
             color = palette_red) + 
  geom_vline(data = age_hist_stats, aes(xintercept=Median), 
             color = palette_green,
             linetype = "dashed") + 
  geom_vline(data = age_hist_stats, aes(xintercept= `95th` ), 
             color = palette_blue, alpha = .6) + 
  geom_vline(data = age_hist_stats, aes(xintercept= `99th` ), 
             color = palette_purple, alpha = .6) + 
  ggpp::geom_text_npc(
    data = age_hist_stats,
    aes(
      npcx = 0.98,
      npcy = 0.98,
      label = paste0("Skew = ", Skew %>% round(2), 
                     "       ") # hack rather than alignment
    ), 
    hjust = 1,
    vjust = 1,
    size = 2.5
  ) +
    facet_wrap(.~ year, scale = "free_y") + 
    labs(title = "Men's World Cup (1982-2026) Player Ages Distributions", 
         subtitle = "Means (red), Medians (green),\nPercentiles: 95th (blue), 99th (purple)",
         x = "Age") + 
    theme_minimal() + 
    theme(
      axis.title.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.y = element_blank(),
    )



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
    `99th` = quantile(age, probs = .99, na.rm = TRUE),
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
    `05th` = quantile(age, probs = .05, na.rm = TRUE),
    `01st` = quantile(age, probs = .01, na.rm = TRUE)
  ) 


##### Which statistics to plot...
# Order here does determine placement in graph

# An aside on my choice of percentile of 95th... 
  # Max will jump around based on a single outlier, but higher percentiles will be more stable
  # I picked 95, but want to demonstrate that is not cherry-picking
stats_to_plot <- c(# "75th", 
  "80th", "85th", "90th", "95th", "99th", "Max")

# What about lower ends of age?
stats_to_plot <- c("Min", "01st", "05th", "10th", "15th", "20th"
                   #, "25th"
                   )

# Variation increases (not surprising if upper is increasing and lower is holding stable)
stats_to_plot <- c("SD", "IQR")

# Indications of any 'aging' of squads indicates increasingly old
stats_to_plot <- c("Mean", "Median", "95th", "99th")



### Plotting selected stats_to_plot
  # scale of y is free (vs alternative below)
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


### Plotting selected stats_to_plot - Alternative range approach
  # although we want y to vary, we might want the range to be the same so we can see the magnitude of change across percentiles
  # BUT exclude things like Mean, Median, Min, Max?

# Range across all measures 
  # to aid in plotting on scales with comparable ranges
limits_df <- summarydf %>%
  pivot_longer(
    -year,
  ) %>% 
  filter(!name %in% c("SD", "IQR")) %>% 
  group_by(name) %>%
  summarise(
    ymin = min(value),
    ymax = max(value),
    .groups = "drop"
  ) %>%
  mutate(
    range = ymax - ymin,
    mid = (ymin + ymax) / 2
  ) 

# For each particular set of graphs, set these limits
limits_df_stats_to_plot <- bind_rows(
  # Exclude EXCEPTIONS Mean, Median, Min, Max, then bind those
  limits_df %>%
    filter(name %in% setdiff(stats_to_plot, c("Mean", "Median", "Min", "Max"))) %>% 
    mutate(
      ymin_graph = mid - max(range) / 2,
      ymax_graph = mid + max(range) / 2
    ),
  # bind the EXCEPTION 
  limits_df %>% 
    filter(name %in% c("Mean", "Median", "Min", "Max") &
             name %in% stats_to_plot) %>% 
    mutate(
      ymin_graph = mid - max(range) / 2,
      ymax_graph = mid + max(range) / 2
    )
  ) %>% 
  # all rows, now arrange
    mutate(name = factor(name, levels = stats_to_plot)) %>%
    arrange(name)


# Build one scale per facet
y_scales <- purrr::map2(
  limits_df_stats_to_plot$ymin_graph,
  limits_df_stats_to_plot$ymax_graph,
  ~ scale_y_continuous(limits = c(.x, .y))
)

# Replace Min or Max or Mean or Median with a free scale
# y_scales[[which(stats_to_plot %in% c("Mean", "Median", "Min", "Max"))]] <- scale_y_continuous()

summarydf %>%
  pivot_longer(
    -year,
  ) %>% 
  filter(name %in% stats_to_plot) %>%
  mutate(name = factor(name, levels = stats_to_plot)) %>%
  ggplot(aes(year, value)) +
  geom_line(color = palette_green) +
  geom_point(color = palette_green) +
  geom_smooth(method = "lm", se = FALSE, color = palette_red) +
  facet_wrap(~name, scales = "free_y", ncol = 3) +
  ggh4x::facetted_pos_scales(
    y = y_scales
  )

### END: Plotting selected stats_to_plot - Alternative range approach




# But let's keep the magnitude in mind
stats_to_plot <- c("Mean", "Median", "75th", "80th", "85th", "90th", "95th", "99th", "Max")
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


### Do this with mean and 95th and 99th percentiles? 
# What percentiles make sense given sizes over time? 
  # 99th percentiles are focusing on counts <1 and <2 in the 80's, too extreme
dfsquads %>% 
  group_by(year, squad_position_name) %>% 
  summarize(Count = n(),
            Count_95th = Count * .05,
            Count_99th = Count * .01)


stats_to_plot <- c("Mean", "95th"#, 
                   #"99th", "Max"
                   )
dfsquads %>% 
  group_by(year, squad_position_name) %>% 
  summarize(Mean = mean(age, na.rm = TRUE),
            `99th` = quantile(age, probs = .99, na.rm = TRUE),
            `95th` = quantile(age, probs = .95, na.rm = TRUE),
            Max = max(age, na.rm=TRUE),
            .groups = "drop"
            ) %>% 
  pivot_longer(
    -c(year, squad_position_name),
  ) %>% 
  mutate(name = factor(name, 
                       levels = stats_to_plot
  )) %>% 
  ggplot(aes(x = year, y = value,
             color=squad_position_name)) +
  geom_point() +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
  facet_wrap(.~name, scales = "free_y") + 
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, 0.02)) # extra space on the right
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages",
       x = "Year", y = "Mean Player Age (Years)") + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal")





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

# ### Blog version before removal
# # Goal keepers are older, and increasing more... but all positions are increasing
# # midfielders the least
# # Regression of each position by year 
# model_yearsbyposition <- lm(age ~ `Years Since 1982` * Position, 
#                             data = dfsquads %>% 
#                               mutate(Position = squad_position_name))
# emmeans::emtrends(model_yearsbyposition,
#                   ~ Position, 
#                   var = "Years Since 1982") %>%
#   # visual clean up
#   as.data.frame() %>%
#   select(Position,
#          `Years Since 1982.trend`,
#          lower.CL,
#          upper.CL) %>%
#   mutate(`Age change (days) 1982 to 2026` = round(`Years Since 1982.trend`*24*365.25, 0)) %>% 
#   # Change to per WC every 4 year
#   mutate(across(
#     where(is.numeric) & !all_of("Age change (days) 1982 to 2026"), 
#     ~ round(.x*4*365.25, 2))) %>% 
#   select(Position,
#          `Age change (days) per WC`= `Years Since 1982.trend`,
#          `CI Lower` = lower.CL, 
#          `CI Upper` = upper.CL,
#          `Age change (days) 1982 to 2026`) %>% 
#   gt() %>% 
#   fmt_number( # conflict of intention vs Quarto HTML dataframe render
#     columns = where(is.numeric),
#     decimals = 2
#   ) %>% 
#   fmt_number( # conflict of intention vs Quarto HTML dataframe render
#     columns = `Age change (days) 1982 to 2026`,
#     decimals = 0
#   ) %>%
#   tab_header(title="Regression Prediction Lines by Position")







# 1982 vs 2026 change over 44 years in days
  # To keep in order
  stats_to_plot <- c("Mean", "Median", "95th", "99th")

dfsquads %>%
  filter(year %in% c(1982, 2026)) %>%
  group_by(year, squad_position_name) %>%
  summarise(
    Mean   = mean(age, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    `99th` = quantile(age, 0.99, na.rm = TRUE),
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
########## It does differ by confederation: Not a continuous upward trajectory for European or African teams in average age, driven by all the other confederations 

# BUT they show an upward trajectory in the 95th percentile
  # Careful that n sizes per year per conference start to get small for extreme percentiles

grouping_var <- "confederation_code"
dfsquads %>%
  # filter(year != "2026") %>% 
  filter(confederation_code != "OFC") %>% # Just 3
  group_by(year, !!sym(grouping_var)) %>%
  summarize(Count = n(),
            .groups = "drop") %>% 
  arrange(Count)
    

dfsquads %>%
  # filter(year != "2026") %>% 
  filter(confederation_code != "OFC") %>% # Just 3
  group_by(year, !!sym(grouping_var)) %>%
  summarize(Count = n(),
            .groups = "drop") %>% 
  ggplot(aes(x=year, y=Count, color=confederation_code)) +
  geom_point() + geom_line() + 
  scale_color_brewer(palette = "Set1", 
                     name = "Confederation") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Team Count by Confederation (1982-2026)", 
       caption = "Excluding OFC, n = 3", 
       x = "Year", y = "Team Count") + 
  theme_minimal() +
  theme(legend.position = "top",
        legend.direction = "horizontal",
        # only break years for vertical lines
        panel.grid.minor.x = element_blank())


# Just mean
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


# Mean and 95th percentile
grouping_var <- "confederation_code"
dfsquads %>%
  filter(confederation_code != "OFC") %>% # Just 3
  group_by(year, !!sym(grouping_var)) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    `99th` = quantile(age, probs = .99, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate(split = case_when(
    confederation_code %in% c("UEFA", "CAF") ~ "UEFA and CAF",
    TRUE ~ "Other Confederations"
  ) %>% 
    factor(level = c("UEFA and CAF", "Other Confederations"), 
           ordered = TRUE) # graphing order
  ) %>% 
  pivot_longer(
    -c(year, !!sym(grouping_var), split),
  ) %>% 
  mutate(name = factor(name, 
                       levels = c("Mean", "95th", "99th")
  )) %>% 
  ggplot(aes(year, value, color=!!sym(grouping_var))) +
  geom_point() +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Confederation") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  facet_wrap(split ~ name, scales = "free_y", ncol=3) + 
  labs(title = "Men's World Cup, Player Ages by Confederation (1982-2026)", 
       caption = "Excluding OFC, n = 3", 
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() + 
  theme(plot.caption = element_text(size = 7))



#----------------------------------- #----------------------------------- 
########## What DOESN'T seem to matter 
#----------------------------------- #----------------------------------- 

#----------------------------------- 
########## WC appearances? 
#----------------------------------- 
# In this section, graphed means then tried 95th percentiles

wc_apperances <- dfsquads_1930_2026 %>% 
  distinct(year, team_code) %>% 
  arrange(team_code, year) %>% 
  group_by(team_code) %>% 
  mutate(first_apperance = ifelse(row_number() == 1, TRUE, FALSE),
         count_apperances = row_number(),
         total_apperances = n()) 

dfsquads <- dfsquads %>% 
  left_join(wc_apperances,
            by = join_by(year, team_code))


# Debuting teams are older only very recently - primarily just 2026
# 2022 the only debut was host Qatar
# 2018 saw the debut of only Iceland and Panama
dfsquads %>%
  group_by(year, team_name, team_code) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    count_apperances = mean(count_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x = year, y = Mean, 
             # `95th`, # Comment out Mean to try this
               color=first_apperance)) +
  #geom_line() +
  geom_jitter(height = 0, width = .5, 
              alpha = .5) +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Team's First Apperance") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Mean Player Age by Team (1982-2026)", 
       # caption = "", 
       x = "Year", y = "Mean Player Age (Years)") + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal",
        panel.grid.minor.x = element_blank())

# Both mean and 95th percentile





dfsquads %>%
  group_by(year, team_name, team_code) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    count_apperances = mean(count_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(year, y = Mean, 
             # `95th`, # Comment out Mean to try this
             color=count_apperances)) +
  #geom_line() +
  geom_jitter(height = 0, width = .5, 
              alpha = .5) +
  #geom_smooth(se=FALSE) +
  scale_color_distiller(palette = "YlOrRd") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Mean Player Age by Team (1982-2026)", 
       # caption = "", 
       x = "Year", y = "Mean Player Age (Years)") + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal")

# This year, any relationship of appearances and age? No
dfsquads %>%
  filter(year == 2026) %>% 
  group_by(team_name) %>% 
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    count_apperances = mean(count_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x=count_apperances, y= Mean
             # `95th`, # Comment out Mean to try this
             )) + 
  geom_point(alpha=.5) + 
  geom_smooth()


# No relationships of apperances and age over time 
dfsquads %>%
  group_by(year, team_name) %>% 
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    count_apperances = mean(count_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x=count_apperances, y=Mean
             # `95th`, # Comment out Mean to try this
             )) + 
  geom_point(alpha=.5) + 
  geom_smooth(se=FALSE, color = palette_red) + 
  facet_wrap(.~ year) +
  labs(title = "Men's World Cup, Mean Player Age by Team's Apperance", 
       x = "Team's Total Apperances to Date", y = "Mean Team Age (Years)"
  ) + 
  theme_minimal()


# No relationship of total appearances and age 
dfsquads %>%
  group_by(year, team_name, team_code) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(total_apperances, y = Mean
             # `95th`, # Comment out Mean to try this
             )) +
  geom_point(alpha = .5) +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Team's First Apperance") +
  scale_x_continuous(
    #breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup (1982-2026), Mean Player Age by Team's Total Apperance", 
       caption = "Note: Total Apperances by 2026, not at that point in time"
       #x = "Year", y = "Mean Player Age (Years)"
       ) + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal")


# Relationship of count apperances and age... but could just be driven by years/time 
dfsquads %>%
  group_by(year, team_name, team_code) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    Median = median(age, na.rm = TRUE),
    total_apperances = mean(total_apperances, na.rm = TRUE),
    count_apperances = mean(count_apperances, na.rm = TRUE),
    first_apperance = as.logical(max(first_apperance, na.rm = TRUE)),
    .groups = "drop"
  ) %>% 
  ggplot(aes(count_apperances, y = Mean
             # `95th`, # Comment out Mean to try this
             )) +
  geom_point(alpha = .5) +
  geom_smooth(se=FALSE) +
  scale_color_brewer(palette = "Set1", 
                     name = "Team's First Apperance") +
  scale_x_continuous(
    #breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup, Mean Player Age by Team (1982-2026)", 
       # caption = "", 
       #x = "Year", y = "Mean Player Age (Years)"
  ) + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal")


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
              `95th` = quantile(age, probs = .95, na.rm = TRUE),
              .groups = "drop") %>%
    filter(pop_2024 < 1000000 | pop_2024 > 1000000000)
)

# Population vs Mean Team Age
dfsquads %>% 
  group_by(year, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            mean_age = mean(age, na.rm = TRUE),
            `95th` = quantile(age, probs = .95, na.rm = TRUE),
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



# Mean and 95th percentile in same graph
# Couple of labels
labels_outliers <- bind_rows(
  dfsquads %>% 
    group_by(year, team_name) %>% 
    summarize(pop = mean(population, na.rm = TRUE), 
              pop_2024 = mean(pop_2024, na.rm = TRUE),
              Mean = mean(age, na.rm = TRUE),
              `95th` = quantile(age, probs = .95, na.rm = TRUE),
              .groups = "drop") %>%
    filter(pop_2024 < 1000000 | pop_2024 > 1000000000)
) %>% 
  select(year, team_name, pop_2024, Mean, `95th`) %>% 
  pivot_longer(
    -c(year, team_name, pop_2024),
  ) %>% 
  mutate(name = factor(name, 
                       levels = c("Mean", "95th")
  ))

dfsquads %>% 
  group_by(year, team_name) %>% 
  summarize(pop = mean(population, na.rm = TRUE), 
            pop_2024 = mean(pop_2024, na.rm = TRUE),
            Mean = mean(age, na.rm = TRUE),
            `95th` = quantile(age, probs = .95, na.rm = TRUE),
            sd_age = sd(age, na.rm=TRUE),
            .groups = "drop") %>% 
  select(year, team_name, pop_2024, Mean, `95th`) %>% 
  pivot_longer(
    -c(year, team_name, pop_2024),
  ) %>% 
  mutate(name = factor(name, 
                       levels = c("Mean", "95th")
  )) %>% 
  ggplot(aes(x=pop_2024, y=value)) + 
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
  facet_wrap(.~name, scales = "free_y") +
  scale_x_log10(labels = scales::label_log(), # label_comma()
                #guide = guide_axis(angle = 45)
                ) +
  labs(title = "Men's World Cup (1982-2026), Team Age vs Country Population", 
       caption = "Red dashed line excludes n = 4 outliers",
       x = "Country Population (2024, log 10 scaled)", y = "Team Age (Years)") + 
  theme_minimal() + 
  theme(plot.caption = element_text(size = 6))





#----------------------------------- 
########## FIFA rankings 
#----------------------------------- 
# Very slight tendency for better ranked teams to be a bit older, but primarily when zooming in to the Top 5 or Top 10


# Mean and 95th percentile, but by team too small for 95th
dfsquads %>%
  filter(year >= 1992) %>% 
  #filter(fifa_rank <= 10) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  pivot_longer(cols = all_of(c("Mean", "95th")), 
               names_to = "name", 
               values_to = "value") %>% 
  mutate(name = factor(name, 
                       levels = c("Mean", "95th")
  )) %>% 
  ggplot(aes(x = fifa_rank, 
             y = value
             )) + 
  geom_point(alpha = .2) +
  geom_smooth(se = FALSE, color = palette_red) +
  facet_wrap(.~name, scales = "free_y") + 
  scale_x_continuous(
    limits = c(1,NA), 
    breaks = c(1, 10, 20, 30, 40, 50, 60, 80, 100),
    expand = expansion(mult = 0.02)
    #expand = expansion(mult = c(0, 0)),
    # breaks = seq(1, 105, by = 20)
    # breaks = c(1, 5, 10, 15, 20, 25, 30, 40, 50, 75, 100),
  ) +
  labs(title = "Men's World Cup (1992-2026), Team Age vs FIFA Rank", 
       # caption = "",
       x = "Team FIFA Rank (at Tournament Start)", y = "Team Age (Years)") + 
  theme_minimal()



### Just mean
dfsquads %>%
  filter(year >= 1992) %>% 
  #filter(fifa_rank <= 10) %>% 
  group_by(year, team_name) %>%
  summarize(
    Mean = mean(age, na.rm = TRUE),
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  ggplot(aes(x = fifa_rank, 
             y = Mean
  )) + 
  geom_point(alpha = .2) +
  geom_smooth(se = FALSE, color = palette_red) +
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
    `95th` = quantile(age, probs = .95, na.rm = TRUE),
    fifa_rank = mean(fifa_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  filter(fifa_rank <= 10) %>% 
  ggplot(aes(x = fifa_rank, 
             y = Mean 
             #`95th`
             )) + 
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

