# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_05_dataanalysis_quantilereg_altexplanations: 

# Learning and applying analysis techniques, particularly quantile regression
# By design, this is not just code but notes/learning process as well

library(purrr)
library(quantreg)
library(tidyverse)

here::here()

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
  filter(year >= year_start) %>% 
  mutate(Years.Since.1982 = year - 1982, 
         # changed from `Years Since 1982`, too many issues with special packages
         team_year_cluster = paste0(year, "_", team_code)) 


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
########## Quantile regression
#----------------------------------- 
#-------------- #--------------
#  Other explorations
#-------------- #--------------

#--------------
# Ages differing by FIFA rankings
#--------------

dfsquads %>%
  filter(year >= 1992, fifa_rank > 80) %>% 
  count(year, team_code, team_name, fifa_rank)

# Is fifa rank related to year? We would expect so 
dfsquads %>%
  filter(year >= 1992) %>% 
  count(year, fifa_rank) %>% 
  ggplot(aes(x = year, y = fifa_rank, 
  )) + 
  geom_point(color = palette_green, 
             alpha = .2) +
  geom_smooth(method = "loess", se = FALSE, color = palette_blue)


# This isn't taking into account year
dfsquads %>%
  filter(year >= 1992) %>% 
  filter(fifa_rank < 100) %>% 
  ggplot(aes(x = fifa_rank, 
             y = age,
             color = year #%>% as.factor()
  )) + 
  geom_point(#color = palette_green, 
    alpha = .2) +
  geom_quantile(quantiles = c(.05, .5, .90, .95), color = palette_green)+
  scale_color_continuous(palette = "YlGnBu") +
  scale_x_continuous(
    limits = c(1,NA), 
    breaks = c(1, 10, 20, 30, 40, 50, 60, 80, 100),
    expand = expansion(mult = 0.02)
  ) +
  labs(title = "Men's World Cup (1992-2026), Player Age by FIFA Rank", 
       subtitle = "Quantile regression fit lines at 5th, 50th, 95th, and 99th percentile",
       # caption = "",
       x = "Team FIFA Rank (at Tournament Start)", y = "Player Age (Years)") + 
  theme_minimal()


# Again, I will use seq(.04, .99, by = .05), which will including .94 and .99
quantreg_fifarank <- 
  rq(age ~ fifa_rank + Years.Since.1982, 
     data = dfsquads %>% 
       filter(year >= 1992, fifa_rank < 100),
     tau = seq(.04,.99,by=.05))

# quantreg_fifarank %>% coef()

# Cluster by team here
set.seed(123)
sum_quantreg_fifarank <- summary(quantreg_fifarank,
                                 se = "boot",
                                 cluster = dfsquads %>% 
                                   filter(year >= 1992, fifa_rank < 100) %>% 
                                   pull(team_year_cluster),
                                 R = num_boot_sim)

#sum_quantreg_fifarank
# Only at the very upper quantile does the slope differ from mean, but doesn't differ from zero
plot(sum_quantreg_fifarank,
     parm = c("Years.Since.1982", "fifa_rank"))


### Testing slopes (without clustering or bootstrap SE)

anova(rq(age ~ fifa_rank + Years.Since.1982, 
         data = dfsquads %>% 
           filter(year >= 1992),
         tau = c(.50, .95)),
      joint = FALSE)

anova(rq(age ~ fifa_rank + Years.Since.1982, 
         data = dfsquads %>% 
           filter(year >= 1992, fifa_rank < 100),
         tau = c(.50, .95)),
      joint = FALSE)

anova(rq(age ~ fifa_rank + Years.Since.1982, 
         data = dfsquads %>% 
           filter(year >= 1992, fifa_rank < 80),
         tau = c(.50, .95)),
      joint = FALSE)






#--------------
#  Differences by apperances 
#--------------

# Consider differences for first apperances
# Then consider a 'core' group of teams, do we still see hints of quantile regression results?

df_squads_appearances <- dfsquads %>% 
  left_join(
    # data to join: calculating appearances
    wc_apperances <- dfsquads_1930_2026 %>% 
      distinct(year, team_code) %>% 
      arrange(team_code, year) %>% 
      group_by(team_code) %>% 
      mutate(first_appearance = ifelse(row_number() == 1, TRUE, FALSE),
             count_appearances = row_number(),
             total_appearances = n()),
    # joining by team code not name 
    by = join_by(year, team_code)
  )


# ## Complications of countries changing over time 
#   # COD and DEU
# dfsquads_1930_2026 %>% 
#   count(team_code, team_name) %>% 
#   count(team_code) %>% 
#   arrange(desc(n))
# 
# dfsquads_1930_2026 %>% 
#  # filter(team_code == "COD") %>% 
#   filter(team_code == "DEU") %>% 
#   #filter(year >= 1982) %>% 
#   count(year, team_code, team_name)

# dfsquads_1930_2026 %>%
#   filter(team_code == "YUG" | team_code == "HRV") %>%
#   #filter(year >= 1982) %>%
#   count(year, team_code, team_name)

### First appearance, changes over time?
df_squads_appearances %>% 
  count(year, first_appearance) %>% 
  ggplot(aes(x = year, y = n, 
             color=first_appearance)) +
  geom_col(position = "dodge")

# First appearance
df_squads_appearances %>% 
  ggplot(aes(x = year, y = age, 
             color=first_appearance)) +
  geom_jitter(height = 0, width = .5, 
              alpha = .2) +
  geom_smooth(se=FALSE) +
  geom_quantile(quantile = c(.5, .95)) + 
  scale_color_brewer(palette = "Set1", 
                     name = "Team's First World Cup Apperance") +
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45)
  ) +
  labs(title = "Men's World Cup (1982-2026), Mean Team Age and First Apperance", 
       # caption = "", 
       x = "Year", y = "Team Age (Years)") + 
  theme_minimal() + 
  theme(legend.position = "top",
        legend.direction = "horizontal",
        panel.grid.minor.x = element_blank())



# Hmmm... 
quantreg_appear <- 
  rq(age ~ Years.Since.1982*first_appearance, 
     data = df_squads_appearances,
     tau = seq(.05,.95,by=.05))

quantreg_appear %>% coef()

# Cluster by team here... 
sum_quantreg_appear <- summary(quantreg_appear,
                               se = "boot",
                               cluster = df_squads_appearances$team_year_cluster,
                               R = num_boot_sim)

sum_quantreg_appear
# At the very upper end, tiny difference of 95th percentile as increasing less for first apperances
plot(sum_quantreg_appear)


### Testing slopes (without clustering or bootstrap SE)
anova(rq(age ~ Years.Since.1982*first_appearance, 
         data = df_squads_appearances,
         tau = c(.50, .95)),
      joint = FALSE)

anova(rq(age ~ Years.Since.1982*not_first_apperance, 
         data = df_squads_appearances %>% 
           mutate(not_first_apperance = !first_appearance),
         tau = c(.50, .95)),
      joint = FALSE)





### Core group of frequent appearances 
df_squads_appearances %>% 
  count(team_code, team_name, total_appearances) %>% 
  arrange(desc(total_appearances)) %>% 
  print(n = 20) # cut at 17 for 8 teams, 15 for 10 teams

df_squads_appearances <- df_squads_appearances %>% 
  mutate(core_team = total_appearances >= 15,
         non_core_team = total_appearances < 15)

anova(rq(age ~ Years.Since.1982*core_team, 
         data = df_squads_appearances,
         tau = c(.50, .95)),
      joint = FALSE)

# Reverse coding to check effect of year for reference group
anova(rq(age ~ Years.Since.1982*non_core_team, 
         data = df_squads_appearances,
         tau = c(.50, .95)),
      joint = FALSE)


#### Full main analysis, but limit to these teams         
dfsquads_coreteams <- df_squads_appearances %>% 
  filter(total_appearances >= 15)
  #filter(total_appearances < 15)

dfsquads_coreteams %>% 
  count(team_code, total_appearances) %>% 
  arrange(desc(total_appearances)) 

# Sample size 
dfsquads_coreteams %>% 
  group_by(year) %>% 
  summarise(
    total_players = n(),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = year, y = total_players)) +
  geom_line(linewidth = 1, alpha = .8) +
  geom_point(alpha = .8) 




# Not taking into account clustered SEs or using bootstrapped SEs
anova(rq(age ~ Years.Since.1982, 
         data = dfsquads_coreteams, 
         tau = c(.5, .95)), 
      test = "Wald")

tauval <- c(.05, .5, .95)
#, .99)
taulab <- c("05th", "50th", "95th")
#, "99th")

quantreg_tauval <- rq(age ~ Years.Since.1982, data = dfsquads_coreteams, tau = tauval)

# With only year as predictor, it will be repetitive in the data
# Match to year, grab distinct
pred_tauval <- data.frame(dfsquads_coreteams %>% select(year), 
                          quantreg_tauval$fitted.values) %>% 
  distinct() 

colnames(pred_tauval) <- c("year", taulab)

# Pivot longer for graphing
pred_tauval <- pred_tauval %>% 
  pivot_longer(
    -year, 
    names_to = "Percentile", 
    values_to = "age",
  ) %>% 
  arrange(year, Percentile)

# Labels for lines 
line_labels <- pred_tauval %>%
  group_by(Percentile) %>%
  slice_max(year, n = 1) %>%
  ungroup()

# Label of slopes; year and age determine placement on graph
# can get from coefficents, but more complicated; just compute from predicted
slope_labels <-
  pred_tauval %>%
  group_by(Percentile) %>%
  summarize(
    slope_per_wc = ((age[year == 2026] - age[year == 1982]) / 44) * 4,
    age = age[year == 2006],   # for graph placement
    .groups = "drop"
  ) %>%
  mutate(
    year = 2006,               # for graph placement
    label = sprintf("%+.3f/WC", slope_per_wc)
  )

# Place percentiles on top of: 
# Overall main player age graph
# Labels of slopes aren't matching color... but this graph is probably too busy
dfsquads_coreteams %>% 
  ggplot(aes(x = year, y = age, 
             color = Percentile # not in dfsquads, but matches labels to color
  )) +
  geom_jitter(color = "grey",# palette_green,
              shape = 21, fill = NA,
              height = 0, width = .8, alpha=.3) +
  geom_line(data = pred_tauval, 
            mapping = aes(x = year, y = age, color = Percentile)) + 
  scale_color_brewer(palette = "Set1") + 
  # Labels by lines instead of legend
  geom_text(
    data = line_labels,
    aes(label = Percentile),
    size = 3.5,
    hjust = -0.1,
    vjust = 0.5,
    show.legend = FALSE
  ) +
  # Slopes
  geom_label(
    data = slope_labels,
    aes(label = label),
    fill = scales::alpha("white", .75),
    #color = "black",
    size = 3.5,
    linewidth = 0, # label.size = 0,
    label.padding = unit(.08, "lines"),
    show.legend = FALSE
  ) +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
                                .12)) # extra room for labels
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages",
       subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
       caption = "Note: Slopes represent change in age per World Cup (every 4 years) for each percentile",
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")







#--------------
#  Differences by confederation 
#--------------
# confederation_code 


# -------
### Repeating position analysis but by confederation
# -------

dfsquads %>% 
  count(year, team_code, confederation_code) %>% 
  count(confederation_code)

dfsquads_conf <- dfsquads %>% 
  filter(confederation_code != "OFC") %>% 
  mutate(confederation_code = factor(confederation_code))




### Sample size concerns 
dfsquads_conf %>%
  group_by(year, confederation_code) %>%
  summarise(
    total_players = n(),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = year, y = total_players, color = confederation_code)) +
  geom_line(linewidth = 1, alpha = .5) +
  geom_point(alpha = .8) +
  scale_y_continuous(
    name = "Total Players",
    limits = c(0, 450),
    breaks = seq(0, 450, by=50),
  ) + 
  scale_color_brewer(palette = "Set1", 
                     name = "Confederation") + 
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), # Only use actual years in data
    guide = guide_axis(angle = 45),
    expand = expansion(mult = c(0.02, 0.02)) # extra space, equal each side
  ) +
  labs(title = "Men's World Cup Expansion Era (1982-2026)",
       subtitle = "Sample Sizes: Player Counts by Confederation",
       caption = "Note, excluding n = 3 OFC confederation",
       x = "Year") +
  theme_minimal() +
  theme(legend.position = "top",
        legend.direction = "horizontal",
        # horizontal line breaks
        panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
        panel.grid.minor.y = element_blank(),
        # remove vertical line breaks
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
  )




# Checking if any lines are non-linear 
dfsquads_conf %>% 
  ggplot(aes(x = year, y = age, 
             #color = Percentile # not in dfsquads_conf, but matches labels to color
  )) +
  geom_jitter(color = "grey",# palette_green,
              shape = 21, fill = NA,
              height = 0, width = .8, alpha=.3) +
  # geom_line(data = pred_tauval, 
  #           mapping = aes(x = year, y = age, color = Percentile)) +
  facet_wrap(.~confederation_code) + #, scales = "free_y") + 
  scale_color_brewer(palette = "Set1", 
                     name = "Confederation") +
  geom_quantile(method = "rqss", lambda = 0.1, quantiles = c(0.05, 0.5, 0.95)) + 
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads_conf$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
                                .15)) # extra room for labels
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages by Confederation",
       subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
       caption = "Note: Slopes represent change in age per World Cup (every 4 years) for each percentile", 
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")


### Differences in slope of age by year, by quantiles? Separately for conferences

quantreg_conf <- rq(age ~ Years.Since.1982*confederation_code, 
                    data = dfsquads_conf, 
                    tau = seq(.05,.95,by=.05))
coef(quantreg_conf) %>% round(3)


# tauval <- c(.05, .5, .95, .99)
# taulab <- c("05th", "50th", "95th", "99th")

tauval <- c(.5, .95)
taulab <- c("50th", "95th")

quantreg_confed_tauval <- rq(age ~ Years.Since.1982*confederation_code, 
                               data = dfsquads_conf, tau = tauval)



pred_tauval <- data.frame(dfsquads_conf %>% select(year, confederation_code), 
                          quantreg_confed_tauval$fitted.values) %>% 
  distinct() 

colnames(pred_tauval) <- c("year", "confederation_code", taulab)

pred_tauval <- pred_tauval %>% 
  pivot_longer(
    -c(year, confederation_code),
    names_to = "Percentile", 
    values_to = "age",
  ) %>% 
  arrange(year, Percentile)

# Labels for lines 
line_labels <- pred_tauval %>%
  group_by(Percentile, confederation_code) %>%
  slice_max(year, n = 1) %>%
  ungroup()

# Label of slopes; year and age determine placement on graph
# short cut to compute slope from end points rather than map through regression results
# coef(quantreg_confed_tauval)
slope_labels <- pred_tauval %>%
  group_by(Percentile, confederation_code) %>%
  summarize(
    slope_per_wc = ((age[year == 2026] - age[year == 1982]) / 44)*4,
    age = age[year == 2006], # just for graph placement
    .groups = "drop"
  ) %>% 
  mutate(year = 2006,  # just for graph placement
         label = sprintf("%+.3f/WC", slope_per_wc)
  ) %>% 
  # manually tweaking to not have overlap
  mutate(
    age = age +
      recode_values(
        Percentile,
        "99th" ~ 0.70,
        "95th" ~ -0.70,
        "50th" ~ 0,
        "05th" ~ 0
      )
  )

# With all data points, but facet wrap by confed
dfsquads_conf %>% 
  ggplot(aes(x = year, y = age, 
             color = Percentile # not in dfsquads_conf, but matches labels to color
  )) +
  geom_jitter(color = "grey",# palette_green,
              shape = 21, fill = NA,
              height = 0, width = .8, alpha=.3) +
  geom_line(data = pred_tauval, 
            mapping = aes(x = year, y = age, color = Percentile)) +
  facet_wrap(.~confederation_code) + #, scales = "free_y") + 
  scale_color_brewer(palette = "Set1", 
                     name = "Confederation") + 
  # Labels by lines instead of legend
  geom_text(
    data = line_labels,
    aes(label = Percentile),
    size = 3.5,
    hjust = -0.1,
    vjust = 0.5,
    show.legend = FALSE
  ) +
  geom_label(
    data = slope_labels,
    aes(label = label),
    fill = scales::alpha("white", .75),
    #color = "black",
    size = 3.5,
    linewidth = 0,
    label.padding = unit(.08, "lines"),
    show.legend = FALSE
  ) +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads_conf$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
                                .15)) # extra room for labels
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages by Confederation",
       subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
       caption = "Note: Slopes represent change in age per World Cup (every 4 years) for each percentile", 
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")


# Slopes by confed from regressions from all tauval
# Small note: Noticed this seems to use df from the full sample for calculating CI
# Not as ideal as using confed specific; but it would still be in the thousands so not practically important
set.seed(123)
slopes_byconfed_tauval <- emmeans::emtrends(
  quantreg_confed_tauval, ~ confederation_code | tau,
  var = "Years.Since.1982",
  se = "boot", 
  cluster = dfsquads_conf$team_year_cluster, 
  R = num_boot_sim)


# saveRDS(slopes_byconfed_tauval,
#         file = "slopes_byconfed_tauval.rds")

# Predicted values by confed from regressions for all tauval
# 2026 corresponds to Years.Since.1982 = 44
set.seed(123)
pred_byconfed_tauval <- emmeans::emmeans(
  quantreg_confed_tauval,
  specs   = ~ confederation_code | tau + Years.Since.1982,   # keep year as its own grouping var, not averaged over,
  at      = list(Years.Since.1982 = c(0, 44)), # 1982 and 2026
  se      = "boot",
  cluster = dfsquads_conf$team_year_cluster,
  R       = num_boot_sim
)


# slopes by confed at each tau into data frame df
slopes_byconfed_tauval_df <- summary(slopes_byconfed_tauval, infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  mutate(AgeChangePerWC = Years.Since.1982.trend * 4,
         SEPerWC    = SE * 4,
         lower.CL.PerWC = lower.CL *4,
         upper.CL.PerWC = upper.CL *4,
         Confederation = confederation_code) 


# predicted values by confed at each tau and for two different years into df
pred_byconfed_tauval_df <- summary(pred_byconfed_tauval, infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  filter(round(tau, 2) %in% c(.50, .95, .99)) %>% 
  rename(Confederation = confederation_code) %>% 
  mutate(year_label = case_when(
    Years.Since.1982 == 0 ~ "1982", 
    Years.Since.1982 == 44 ~ "2026"),
    tau_label = paste0("\u03c4 = ", sprintf("%.2f", tau))) %>% 
  select(tau_label, Confederation, year_label, emmean, SE, lower.CL, upper.CL) %>% 
  pivot_wider(
    id_cols     = c(tau_label, Confederation),
    names_from  = year_label,
    values_from = c(emmean, SE, lower.CL, upper.CL),
    names_glue  = "{.value}_{year_label}"
  )
# columns produced: emmean_1982, emmean_2026, SE_1982, SE_2026,
#                   lower.CL_1982, upper.CL_1982, lower.CL_2026, upper.CL_2026


combined_confed_table <- slopes_byconfed_tauval_df %>% 
  filter(round(tau, 2) %in% c(.50, .95, .99)) %>% 
  mutate(tau_label = paste0("\u03c4 = ", sprintf("%.2f", tau)) # "τ = 0.95"
  ) %>%   
  left_join(
    pred_byconfed_tauval_df,
    by = c("Confederation", "tau_label")
  ) %>% 
  select(tau_label, Confederation, AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC, p.value,
         emmean_1982, SE_1982, lower.CL_1982, upper.CL_1982,
         emmean_2026, SE_2026, lower.CL_2026, upper.CL_2026) %>% 
  arrange(tau_label, Confederation)


combined_confed_table %>% 
  gt(groupname_col = "tau_label", rowname_col = "Confederation") %>%
  fmt_number( 
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC),
    decimals = 3
  ) %>% 
  fmt_number( # for pred ages, just 1 decimal
    columns = c(emmean_1982, SE_1982, lower.CL_1982, upper.CL_1982,
                emmean_2026, SE_2026, lower.CL_2026, upper.CL_2026),
    decimals = 1 
  ) %>% 
  fmt(
    columns = p.value, 
    fns = function(x) {
      ifelse(x < .001, "<.001", sub("^0\\.", ".", sprintf("%.3f", x)))
    }
  ) %>% 
  cols_merge(columns = c(lower.CL.PerWC, upper.CL.PerWC), pattern = "[{1}, {2}]") %>% 
  cols_merge(columns = c(lower.CL_1982, upper.CL_1982),   pattern = "[{1}, {2}]") %>% 
  cols_merge(columns = c(lower.CL_2026, upper.CL_2026),   pattern = "[{1}, {2}]") %>% 
  cols_label(
    AgeChangePerWC = "Age Δ /WC",
    SEPerWC        = "SE",
    lower.CL.PerWC = "95% CI",
    p.value        = "p",
    emmean_1982    = "Age",
    SE_1982        = "SE",
    lower.CL_1982  = "95% CI",
    emmean_2026    = "Age",
    SE_2026        = "SE",
    lower.CL_2026  = "95% CI"
  ) %>% 
  tab_spanner(label = "Slope (per WC cycle)", columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, p.value)) %>% 
  tab_spanner(label = "Predicted Age, 1982",    columns = c(emmean_1982, SE_1982, lower.CL_1982)) %>% 
  tab_spanner(label = "Predicted Age, 2026",    columns = c(emmean_2026, SE_2026, lower.CL_2026)) %>% 
  cols_align(
    align   = "center",
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, p.value, 
                emmean_1982, SE_1982, lower.CL_1982, 
                emmean_2026, SE_2026, lower.CL_2026)
  ) %>% 
  tab_style(style = cell_text(align = "left"), locations = cells_stub()) %>% 
  tab_header(title    = "Longevity by Confederation",
             subtitle = paste0("Quantile regression slopes and predicted ages, with clustered bootstrapped SEs (", 
                               num_boot_sim, " resamples)")
  ) %>%
  tab_options(table.align = "left")



tau_pair <- c(.5, .95)

pairwise_wald_byconfed_95 <- map_dfr(levels(dfsquads_conf$confederation_code), function(pos) {
  df_pos   <- dfsquads_conf %>% filter(confederation_code == pos)
  fit_pair <- rq(age ~ Years.Since.1982, data = df_pos, tau = tau_pair)
  a        <- anova(fit_pair, test = "Wald", joint = FALSE)   # se = "nid", not bootstrapped/clustered — same accepted limitation as before
  tab      <- a$table
  tibble(
    Confederation = pos,
    F_value  = tab[, ncol(tab) - 1],
    p_value  = tab[, ncol(tab)]
  )
}) %>%
  mutate(p_adj = p.adjust(p_value, method = "holm"))  # correcting across the 4 Confederation tests

# TODO here
pairwise_wald_byconfed_95 %>% 
  gt(rowname_col = "Confederation") %>% 
  fmt_number(
    columns = F_value,
    decimals = 3
  ) %>% 
  fmt(
    columns = c(p_value, p_adj),
    fns = function(x) {
      ifelse(x < .001, 
             "<.001", 
             sub("^0\\.", ".", sprintf("%.3f", x)))
    }
  ) %>% 
  cols_label(
    F_value = "F",
    p_value = "p (raw)",
    p_adj   = "p (Holm-adjusted)"
  ) %>% 
  cols_align(align = "center", columns = c(F_value, p_value, p_adj)) %>% 
  tab_style(style = cell_text(align = "left"), locations = cells_stub()) %>% 
  tab_header(
    title    = "Pairwise Comparisons of Median vs 95th Percentile Slopes, for each Confederation",
    subtitle = "Wald tests, analytic (nid) SEs \u2014 not bootstrapped or cluster-adjusted"
  ) %>% 
  tab_options(table.align = "left")


















#----------------------------------- 
########## Population 
#----------------------------------- 


dfsquads %>% 
  ggplot(aes(x=pop_2024, y=age)) + 
  geom_point(alpha = .3) + 
  geom_smooth(se=FALSE, color = palette_green) + 
  geom_smooth(data = . %>%
                filter(pop_2024 > 1000000 & pop_2024 < 1000000000),
              se=FALSE, color = palette_red, 
              linetype = "dashed") +
  geom_quantile(quantiles = c(.1, .5, .95, .99), color = palette_blue) + 
  # geom_text_repel(
  #   data = labels_outliers,
  #   aes(label = paste0(team_name, ", ", year)),
  #   size = 2,
  #   color = palette_green,
  #   # The label to data connector
  #   segment.color = "grey",
  #   #segment.size = 0.5,
  #   segment.alpha = 1,
  #   min.segment.length = 0,
  #   nudge_y =.2
# ) +
scale_x_log10(labels = scales::label_log(), # label_comma()
              #guide = guide_axis(angle = 45)
) +
  labs(title = "Men's World Cup (1982-2026), Player Age vs Country Population", 
       caption = "Red dashed line excludes n = 4 outliers",
       x = "Country Population (2024, log 10 scaled)", y = "Player Age (Years)") + 
  theme_minimal() + 
  theme(plot.caption = element_text(size = 6))



# Also in trying to simply to just using constant 2024 pop, creates shared values by country over time and not accounting for that in clustering
quantreg_pop <- 
  rq(age ~ log(pop_2024), 
     data = dfsquads,
     tau = seq(.05,.95,by=.05))

quantreg_pop %>% coef()

# Cluster by team here... 
sum_quantreg_pop <- summary(quantreg_pop,
                            se = "boot",
                            cluster = dfsquads$team_year_cluster,
                            R = num_boot_sim)

sum_quantreg_pop
# No relationship of population to age quantiles 
plot(sum_quantreg_pop)




### Testing slopes (without clustering or bootstrap SE)
anova(rq(age ~ log(pop_2024), 
         data = dfsquads %>% 
           filter(pop_2024 != 1408975000), # China outliers
         tau = c(.50, .95)),
      joint = FALSE)