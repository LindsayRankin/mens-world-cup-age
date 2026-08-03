# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_04b_dataanalysis_quantilereg_vizhist: 

# To visualize quantile regression results as histograms
# In particular, learning and exploring some annimated histogram creation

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
        
      
      


# ____________
# Visual comparisons of location and shape change via histograms  
# ____________


# Using this as an example for this graph
# https://www.youtube.com/watch?v=Gtz8ca_4hVg&list=PL_QBeA7PaA_JnQmf1myS0sG89qebV9Ayo


library(ggridges)

tauval <- c(.5, .95, .99)
taulab <- c("< Median", "> Median", "95th percentile", "99th percentile")



# Overall (not by position)
ggplot(dfsquads, aes(x=age, y=forcats::fct_rev(factor(year)), # top to bottom
                     group=forcats::fct_rev(factor(year)),
                     fill = factor(after_stat(quantile)))) +
  stat_density_ridges(
    geom = "density_ridges_gradient", calc_ecdf = TRUE,
    quantile_lines = TRUE, quantiles = tauval
  ) + 
  scale_fill_brewer(palette = "Set1", 
                    name = "Age Percentiles",
                    breaks = 1:4, # ensure order stays correct
                    labels = taulab) + 
  labs(title = "Men's World Cup (1982-2026) Player Ages Distributions",
       x = "Player Age (Years)", y = "Year") + 
  theme_minimal() +
  theme(legend.position = "top")


# By position (each position at each year)
ggplot(dfsquads, aes(x=age, y=squad_position_name,
                     fill = factor(after_stat(quantile)))) +
  stat_density_ridges(
    geom = "density_ridges_gradient", calc_ecdf = TRUE,
    quantile_lines = TRUE, quantiles = tauval
  ) + 
  scale_fill_brewer(palette = "Set1", 
                    name = "Age Percentiles",
                    breaks = 1:4, # ensure order stays correct
                    labels = taulab) + 
  facet_wrap(.~ year) + 
  labs(title = "Men's World Cup (1982-2026) Player Ages Distributions by Position",
       x = "Player Age (Years)", y = "Year") + 
  theme_minimal() +
  theme(legend.position = "top")

# Positions by year
ggplot(dfsquads, aes(x=age, y=forcats::fct_rev(factor(year)), # top to bottom
                     group=forcats::fct_rev(factor(year)),
                     fill = factor(after_stat(quantile)))) +
  stat_density_ridges(
    geom = "density_ridges_gradient", calc_ecdf = TRUE,
    quantile_lines = TRUE, quantiles = tauval
  ) + 
  scale_fill_brewer(palette = "Set1", 
                    name = "Age Percentiles",
                    breaks = 1:4, # ensure order stays correct
                    labels = taulab) + 
  facet_wrap(.~ squad_position_name) + 
  labs(title = "Men's World Cup (1982-2026) Player Ages Distributions by Position",
       x = "Player Age (Years)", y = "Year") + 
  theme_minimal() +
  theme(legend.position = "top")


# ____________
# Animation version
# ____________
# First time trying annimation, using ChatGPT initally to get some versions to compare

# Will want to lock all axes to the same
# max(dfsquads$age)
# [1] 45.40999
# > min(dfsquads$age)
# [1] 17.10062
# > max(dfsquads$age) - min(dfsquads$age)
# [1] 28.30938


# ___
### Option 1 (ChatGPT): gganimate + density curves INITIAL BASIC
# ___
# Basic Option 1, go futher below after Option 5 for refinements
# want to keep the basic version as I explore options in animation 
library(ggridges)
library(gganimate)

# updating transformr, install.packages(c("gifski", "png"))
# If difficulties rendering, might need to save plot force it to use gifski
# animate(plot_anim, renderer = gifski_renderer())


# Dynamically will work selecting a particular position or doing full data
# position_choice <- "Forward"
position_choice <- c("Goal keeper", "Defender", "Midfielder", "Forward")


# Data for this position (or all)
df_plot <- dfsquads %>%
  filter(squad_position_name %in% position_choice)

# To draw quantile lines
quantiles <-
  df_plot %>%
  group_by(year) %>%
  summarize(
    Median = quantile(age,.5),
    P95 = quantile(age,.95),
    #P99 = quantile(age,.99) #May or may not want this
  ) %>%
  pivot_longer(
    -year,
    names_to="Percentile",
    values_to="age"
  )

quantiles_start <-
  df_plot %>%
  filter(year == 1982) %>%
  summarize(
    Median = quantile(age,.5),
    P95 = quantile(age,.95),
    #P99 = quantile(age,.99) #May or may not want this
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to="Percentile",
    values_to="age"
  )

df_plot %>% 
  ggplot(aes(age)) +
  geom_density(
    fill = palette_green,
    alpha = .8,
    linewidth = 1
  ) +
  geom_vline(
    data = quantiles,
    aes(xintercept = age,
        color = Percentile),
    linewidth = 1
  ) +
  geom_vline(
    data = quantiles_start,
    aes(xintercept = age,
        color = Percentile),
    linewidth = 1
  ) +
  scale_color_brewer(
    palette = "Set1"
  ) +
  transition_states(
    year,
    transition_length = 2,
    state_length = 1
  ) +
  labs(
    title = ifelse(length(position_choice) > 1,
                   yes = paste0("{closest_state} Distribution of Player Ages"),
                   no = paste0("{closest_state} Distribution of Player Ages for ",
                               position_choice, "s")
    ),
    x = "Player Age (Years)", y = "" 
  ) +
  coord_cartesian(
    xlim = c(17, 46) #hard code for full range in dfsquads
  ) + 
  theme_minimal() +
  theme(axis.text.y = element_blank())


# ___
### Option 2: Animated histogram
# ___
# # very sensitive to binwidth though
#   # not as ideal with binwidth distraction
# 
# ggplot(df_plot,
#        aes(age)) +
#   geom_histogram(
#     aes(y = after_stat(density)),
#     bins = 30,
#     fill = "skyblue",
#     color = "white"
#   ) +
#   transition_states(year)



# ___
### Option 3: Histogram + density (my favorite overall)
# ___

ggplot(df_plot,
       aes(age)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 29,
    fill = "grey85",
    color = "white"
  ) +
  geom_density(
    linewidth = 1.2,
    color = "red"
  ) +
  transition_states(year)

# ___
### Option 5: ECDF animation
# ___
# stat_ecdf()
# ChatGPT claim "Statistically it's probably the most honest representation. Visually it's less engaging."

# ggplot(df_plot,
#        aes(age)) + 
#   stat_ecdf() +
#   transition_states(year)



# ___ # ___
### FURTHER REFINING Option 1 (ChatGPT): gganimate + density curves
# ___ # ___

library(tidyverse)
library(ggridges)
library(gganimate)


# ----
### Changeable values: Values set here will be come function parameters eventually to make it easy to change...
# Nudging placement of distance labels of lines 
y_dist_top <- .11
y_dist_bottom <- .06


# Start year(s) for comparison; select two complementary
start_comp <- 1982
start_comp_lab <- as.character(start_comp)
start_comp <- c(1982, 1986)
start_comp_lab <- "1982-1986"
start_comp <- c(1982, 1986, 1990)
start_comp_lab <- "1982-1990"


# Dynamically will work selecting a particular position or doing full data
position_choice <- c("Goal keeper", "Defender", "Midfielder", "Forward")
# or individuals ones
# position_choice <- position_choice[3]
# position_choice <- "Goal keeper"
# position_choice <- "Defender"
# position_choice <- "Midfielder"
# position_choice <- "Forward"

### END: Changeable values
# ----

anim_age_dist_fn <- function(
  # Which position(s) to graph  
  position_choice = c("Goal keeper", "Defender", "Midfielder", "Forward"), 
      # Or single selections: 
        # position_choice = "Goal keeper"
        # position_choice = "Defender"
        # position_choice = "Midfielder"
        # position_choice = "Forward"
  stats_to_graph = c("Median", "95th"),
    # Or: 
      # stats_to_graph = c("Median", "95th", "99th"),
  # Start year(s) for comparison; select two complementary values and labels
  start_comp = 1982,
  start_comp_lab = as.character(start_comp),
    # Or:
      # start_comp = c(1982, 1986),
      # start_comp_lab = "1982-1986",
      # start_comp = c(1982, 1986, 1990),
      # start_comp_lab = "1982-1990",
  # Nudging up/down placement of distance year labels of each horizontal distance line 
  y_dist_top = .11,
  y_dist_bottom = .06,
  # 95th and 99th will otherwise overlap, custom moving
  nudge_down_99th = .003
    ) {
  
  # Data for this position (or all)
  df_plot <- dfsquads %>%
    filter(squad_position_name %in% position_choice) 
  
  # Graphing details 
  percentile_specs <-
  tibble(
    Percentile = c("Median", "95th", "99th"),
    word_labs = c("Median", "95th Percentile", "99th Percentile"),
    label_start_stat = paste0(start_comp_lab, " ", word_labs), 
    hjust = c(1, 0, 0),
    y_label_start_stat = case_when(
      Percentile %in% c("Median", "95th") ~ Inf,
      Percentile == "99th" ~ (y_dist_bottom - (nudge_down_99th*.5)) #label below 95ths
    )
  ) %>% 
    filter(Percentile %in% stats_to_graph)
  
  ### Lines and Labels 
  # To draw quantile lines
  quantiles <-
    df_plot %>%
    group_by(year) %>%
    summarize(
      Median = quantile(age,.5),
      `95th` = quantile(age,.95),
      `99th` = quantile(age,.99) 
    ) %>%
    pivot_longer(
      -year,
      names_to="Percentile",
      values_to="age"
    ) %>% 
    filter(Percentile %in% stats_to_graph) %>% 
    mutate(Percentile = factor(Percentile, # order
                               levels = stats_to_graph))
  
  # Start year or 80's average or first three tournament average
    # for labels and dashed lines
  quantiles_start_labels <-
    df_plot %>%
    filter(year %in% start_comp) %>%
    summarize(
      Median = quantile(age,.5),
      `95th`  = quantile(age,.95),
      `99th` = quantile(age,.99) 
    ) %>%
    pivot_longer(
      cols = everything(),
      names_to="Percentile",
      values_to="age"
    ) %>% 
    filter(Percentile %in% stats_to_graph) %>% 
    mutate(Percentile = factor(Percentile, # order
                               levels = stats_to_graph)) %>% 
    left_join(percentile_specs,
              by = "Percentile")
  
  
  # To draw horizontal line of distance changes 
    # from dashed start year stat line to current year stat line
    # exclude whatever years are included in start comparison
  history_dist <-
    quantiles %>%
    filter(!year %in% start_comp) %>% 
    bind_rows(
      quantiles_start_labels %>%
        select(Percentile, age) %>% 
        mutate(year = 1)
    ) %>%
    arrange(Percentile, year) %>%
    group_by(Percentile) %>%
    mutate(
      x0 = first(age),
      y = case_when(
        # placement of each year going down to keep them all on the graph
          # 99th has to be custom/odd to not overlap with 95th
        Percentile == "Median" ~ seq(y_dist_top, y_dist_bottom, length.out = n()),
        Percentile == "95th"   ~ seq(y_dist_top, y_dist_bottom, length.out = n()),
        Percentile == "99th"   ~ seq(y_dist_bottom - (2*nudge_down_99th), # shift down start
                                     ((y_dist_bottom - (2*nudge_down_99th)) - (y_dist_top-y_dist_bottom)),
                                     length.out = n())
      )
    ) %>%
    ungroup() %>%
    filter(!year %in% c(1, 1982))
  
  
  ### Graph
    # year is implemented in transition_states, like a facet 
  anim_plot_fn <- 
    df_plot %>% 
    ggplot(aes(age)) + 
    # Density of current year, layer 1
    geom_density(
      fill = palette_green,
      alpha = .8,
      linewidth = 1
    ) +
    # Dashed line of current year quantile, layer 2
    geom_vline(
      data = quantiles,
      aes(xintercept = age,
          color = Percentile),
      linewidth = 1
    ) +
    ### Early years for comparison
    # Dashed line for early years
    geom_vline(
      data = quantiles_start_labels,
      aes(xintercept = age,
          color = Percentile),
      linewidth = 1,
      linetype = "dashed",
      alpha = .5
    ) +
    # Label of early years(s) stat
    geom_label(data = quantiles_start_labels,
               aes(x = age, y = y_label_start_stat,
                   label = label_start_stat, 
                   color = Percentile,
                   hjust = hjust
                   ),
               fill = "white",
               label.padding = unit(0, "lines"),
               linewidth = NA, # no box outline
               vjust = 1.7,
               size = 3.5) + 
    # Colors from "Set1"
    scale_color_manual(
      values = c(
        "Median" = palette_red,
        "95th" = palette_blue,
        "99th" = palette_purple
      )
    ) +
    ### Current years vs early year(s)
    # Drawing horizontal line to compare each stat to early years
    geom_segment(
      data = history_dist,
      aes(
        x = x0,
        xend = age,
        y = y,
        yend = y,
        color = Percentile
      ),
      linewidth = 1.2
    ) + 
    # Text of current year for comparing each stat to early years
    geom_label( 
      data = history_dist,
      aes(
        x = age + .1, # Just a bit of space
        y = y,
        label = year,
        color = Percentile
      ),
      fill = "white",
      label.padding = unit(0, "lines"),
      linewidth = NA, # no box outline around year
      hjust = 0,
      size = 3.5
    ) +
    # keep horizontal distance as it goes through years
    shadow_mark(
      past = TRUE,
      future = FALSE,
      alpha = .8,
      exclude_layer = c(1,2) #geom_* layers by count
    ) +
    transition_states(
      year,
      transition_length = 1,
      state_length = 5,
      wrap = FALSE # integrate into blog so reader can press play
    ) +
    labs(
      title = ifelse(length(position_choice) > 1,
                     yes = paste0("{closest_state} Distribution of Player Ages"),
                     no = paste0("{closest_state} Distribution of Player Ages for ",
                                 str_to_title(position_choice), "s")
      ),
      subtitle = "Changes by Year vs 1982 (dashed)",
      x = "Player Age (Years)", y = "" 
    ) +
    coord_cartesian(
      xlim = c(17, 46) # range in dfsquads
    ) + 
    theme_minimal() +
    theme(legend.position = "none",
          axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(), 
          panel.grid.minor.y = element_blank()
    ) 
  
  return(anim_plot_fn)
}

  


# View the animated one
anim_plot <- anim_age_dist_fn(position_choice = 
                                c("Goal keeper", "Defender", "Midfielder", "Forward"),
                              stats_to_graph = c("Median", "95th", "99th"))


anim_plot

rendered_anim <- animate(anim_age_dist_fn(position_choice = 
                                            c("Goal keeper", "Defender", "Midfielder", "Forward")),
                         renderer = magick_renderer())
  
# # To stop/freeze it at the last step
# animate(anim_plot, render = gifski_renderer(loop=FALSE))
# 

# To save last frame
rendered_anim <- animate(anim_plot, renderer = magick_renderer())
# rendered_anim
last_frame <- rendered_anim[length(rendered_anim)]
last_frame # view last_frame
magick::image_write(last_frame, path = paste0("age_dist_", 
                                      ifelse(length(position_choice) == 1,
                                        position_choice,
                                        "AllPositions"), 
                                      ".jpeg"), 
            format = "jpeg")


# To save animation 
anim_save(paste0(here::here(), "/age_dist_",
                 ifelse(length(position_choice == 1),
                        position_choice,
                        "AllPositions"), ".gif"),
          animation = last_animation())


# View last frame
plot(anim_plot, frame = 100) 


# # Different timing controls: 
# transition_length and state_length are relative weights, not units of time. Then fps converts everything into actual time.
# transition_length: relative to state_length how long the interpolation between years takes.
# state_length: relative to transition_length how long each year's distribution is shown before transitioning.
# fps: how quickly the frames are played.
# start_pause/end_pause: how long the first and last frames are held before the animation continues or loops.


# Dropping the idea of longer at beginning or end; we'll try to have play options in the website 
# It may be specific to my versions of packages or R, but
# There does seem to be a bug between what it pauses on and what {closest_state} will display, it INCORRECTLY shows title of 2026 while showing data of 1982
# if we use start_pause and end_pause
# To try to stay longer and start and end
# animate(
#   anim_plot,
#   fps = 5, # higher is faster, more frames per second
#   start_pause = 18,
#   end_pause = 24
# )
# 
# animate(
#   anim_plot,
#   fps = 4
# )

# # One work around idea to make beginning and end longer
# as animate(start_pause = , end_pause = ) seem to have bugs
# df_plot <- bind_rows(
#   df_plot %>%
#     filter(year %in% c(1982, 2026)) %>%
#     mutate(year = case_when(
#       year == 1982 ~ 1981.99,
#       year == 2026 ~ 2026.01
#     )),
#   df_plot)

# To soften jumps, maybe
#   enter_fade() + exit_fade() + 