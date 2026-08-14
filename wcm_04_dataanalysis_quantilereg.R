# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_04_dataanalysis_quantilereg: 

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
# In general: 
# http://www.econ.uiuc.edu/~roger/research/intro/rq.pdf 
# R package: 
# http://www.econ.uiuc.edu/~roger/research/rq/vig.pdf 
# Updated: 
# https://rkoenker.github.io/www/roger/research/vinaigrettes/QRMeth.pdf 
# Website with more references: 
# https://rkoenker.github.io/www/roger/research/rq/rq.html 

# Claude: Primary: pooled quantile regression at several taus (say 0.5, 0.9, 0.95, 0.99) on individual-level age ~ year, with standard errors clustered by team-year (not i.i.d.) to respect non-independence. Plot the slope against tau — this "quantile regression coefficient plot" is the direct visual answer to "is the tail moving faster than the center," complement to your existing mean-regression line. quantreg (R) with a cluster bootstrap for SEs.

# Would be better to to 500-1000, but when exploring it's slow, so start with 200
num_boot_sim <- 200




#--------------
# Example: https://r-statistics.co/Quantile-Regression-in-R-2.html 
#--------------
# "Median regression equals least-absolute-deviations. The tau=0.5 case is exactly LAD regression, a classical estimator that predates the modern quantile-regression toolkit. rq(..., tau = 0.5) is the modern, fast way to fit it."
# "Positive residuals are penalized harder for upper percentiles"
  # quantreg_95 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = .95)
  # summary(quantreg_95)


# Per Koenker 2026 http://www.econ.uiuc.edu/~roger/research/rq/vig.pdf 
# default method = "br", but with thousands of observations could consider method = "fn"
  # quantreg_95_methodfn <- rq(age ~ Years.Since.1982, data = dfsquads, tau = .95,
  #                            method = "fn")
  # summary(quantreg_95_methodfn)
# https://rkoenker.github.io/www/roger/research/rq/rq.html 
# This is just about computing power and speed

# standard errors, this matters for testing
  # default is "nid" 
  # ker is "Powell kernel version of the covariance matrix estimate" (Koenker) and maybe should have been the default
  # boot for bootstrapping
    # can also specifying clustering, in this case players within squads 
  # When doing anova testing, can't use boot... so what is ker option?


# Example site: "When slopes differ across taus, the predictor's effect is heterogeneous, it acts on low, middle, and high responders differently. When slopes are roughly constant across taus, the effect is homogeneous and OLS already tells the whole story"


# Some tests that quantile is better than linear regression 
# https://www.youtube.com/watch?v=Gtz8ca_4hVg&list=PL_QBeA7PaA_JnQmf1myS0sG89qebV9Ayo
lrmean <- lm(age ~ Years.Since.1982, data = dfsquads)
quantreg_50 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = .50)
# Comparing AIC of mean vs median regression, median is NOT actually any better
# But that's not the reason I want quantile in this case
AIC(lrmean,
    quantreg_50)
# Checking for heteroscedasticity 
performance::check_heteroscedasticity(lrmean)
# Outliers 
performance::check_outliers(lrmean)
# Normality
performance::check_normality(lrmean)
# plot(lrmean)




  

  # Process plots assume monotonic tau grids. Feed tau = seq(.05, .95, by = .05) or similar, not a random vector. The plot's x-axis is a density of quantile levels, not ordinal categories.

quantreg_seqby05 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = seq(.05, .95, by = .05))

coef(quantreg_seqby05) %>% round(3)

# Example site: "summary(fit) prints confidence intervals out of the box, but the method matters because heteroscedasticity breaks simple formulas. The se = argument of summary.rq() lets you choose, and the right default depends on your data."

# Example site: "Bootstrap SE with the default R=200 is noisy. Exploration is fine at R=200, but publication-grade numbers want R=500 to 1000 resamples. Costly for huge datasets, so down-sample predictors first if needed."
    # set.seed(123)
    # sum_quantreg_seqby05 <- summary(quantreg_seqby05, se = "boot", R = num_boot_sim)

# Clustered SE
set.seed(123)
sum_quantreg_seqby05_clusterSE <- summary(quantreg_seqby05, 
                                          se = "boot", 
                                          cluster = dfsquads$team_year_cluster, 
                                          R = num_boot_sim)

# Still to see coefficients (not changed by clustering)
coef(quantreg_seqby05) %>% round(3)
  # Also: quantreg_seqby05$coefficients[2,]
# To show sig testing
sum_quantreg_seqby05_clusterSE


# https://rkoenker.github.io/www/roger/research/rq/rq.html
# can use latex or latex.table to print to output files, creates a .tex but doesn't want to show it directly in the document; not sure it's worth figuring this out
# latex(sum_quantreg_seqby05_clusterSE) 

# "quantile process plot: one panel per predictor showing the coefficient as a continuous function of tau, with the OLS estimate as a dashed reference line and a shaded confidence band. It compresses what would otherwise be a 19-row table into a single image."
# Again, need tau's evenly spaced
# plot(sum_quantreg_seqby05)
plot(sum_quantreg_seqby05_clusterSE)

# To not show intercept
plot(sum_quantreg_seqby05_clusterSE,
     parm = "Years.Since.1982")


### Alternative way to graph values from models... but would need to make several different models
quantreg_50 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = .50)
quantreg_95 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = .95)
sjPlot::plot_model(quantreg_95,
           show.values = TRUE,
           )
# Multiple models...
sjPlot::plot_models(quantreg_50,
                    quantreg_95,
                   show.values = TRUE,
                   m.labels = c("Median model", "95th percentile"),
                   legend.title = "Model type"
                   )
# # sjPlots cannot do multiple values of tau, would need to feed them each separately
# Can do a table of a single model or multiple models, but not multiple tau
tab_model(quantreg_95) # weird R squared issue
tab_model(quantreg_50, quantreg_95)





# Example site: "Three signals tip the scale toward rq(). Tail decisions: rent caps, hospital stay limits, premium pricing care about the upper tail, not the average. Heteroscedasticity: if the spread of y grows with x, OLS reports a misleading single slope. Outliers: a few extreme y-values pull the OLS line away from the bulk of the data. The synthetic example below stresses the second signal."



# Example site: "Quantile regression earns its keep whenever the tails matter, variance shifts with predictors, or outliers corrupt OLS. For problems where the conditional mean is enough and residuals are roughly iid, lm() remains simpler and sufficient. The quantreg package goes further than rq(): rqss() adds nonparametric smoothing, crq() handles censored responses, and nlrq() fits nonlinear quantile models. All share the same tau interface you have already learned."


# Test fit difference between quantiles 
# http://www.econ.uiuc.edu/~roger/research/rq/vig.pdf 
# https://cran.r-project.org/web/packages/quantreg/quantreg.pdf
# "In the latter case the hypothesis of interest is that the slope coefficients of the models are identical."
  # joint=TRUE Joint Test of Equality of Slopes (if multiple IVs)
  # joint=FALSE Tests of Equality of Distinct Slopes (if multiple IVs)

# anova.rq and anova.rqs documentation: 
#   iid = TRUE, but probably should set to FALSE
#   se cannot be set to FALSE; only 'nid' or 'ker'
#     "ker" (in summary) is "Powell kernel version of the covariance matrix estimate"
#     "nid" from ?summary.rq states: ""nid" which presumes local (in tau) linearity (in x) of the the conditional quantile functions and computes a Huber sandwich estimate using a local estimate of the sparsity. If the initial fitting was done with method "sfn" then use of se = "nid" is recommended. However, if the cluster option is also desired then se = "boot" can be used and bootstrapping will also employ the "sfn" method." vs ""ker" which uses a kernel estimate of the sandwich as proposed by Powell(1991)."
 
#     Check on this (Koenker): "Powell's approach looks somewhat more pessimistic at the median, but seems somewhat more optimistic at.95. The bootstrap intervals are obviously too variable with only 20 replications, and perhaps also at 200."
  



quantreg_medv95 <- rq(age ~ Years.Since.1982, data = dfsquads, tau = c(.5, .95))
# summary(quantreg_medv95)
# Not taking into account clustered SEs
anova(quantreg_medv95, test = "Wald")
# Wald is the default: anova(quantreg_medv95)


#--------------
# Predictions (to to graph and make it concrete) 
#--------------

# Later found: can use geom_quantile for graphing
# geom_quantile(quantiles = .95) 
#  geom_quantile(quantiles = .95, color = "black", linetype = "dashed", alpha = .5) + 

tauval <- c(.05, .5, .95, .99)
taulab <- c("05th", "50th", "95th", "99th")

quantreg_tauval <- rq(age ~ Years.Since.1982, data = dfsquads, tau = tauval)

# With only year as predictor, it will be repetitive in the data
  # Match to year, grab distinct
pred_tauval <- data.frame(dfsquads %>% select(year), 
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


# Graph of just percentile lines
pred_tauval %>%
  ggplot(aes(x = year, y = age, color = Percentile)) +
  geom_line() + 
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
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
    linewidth = 0,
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
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")



# Place percentiles on top of: 
# Overall main player age graph
  # Labels of slopes aren't matching color... but this graph is probably too busy
dfsquads %>% 
  ggplot(aes(x = year, y = age, 
             color = Percentile # not in dfsquads, but matches labels to color
             )) +
  geom_jitter(color = "grey",# palette_green,
              shape = 21, fill = NA,
              height = 0, width = .8, alpha=.3) +
  geom_line(data = pred_tauval, 
            mapping = aes(x = year, y = age, color = Percentile)) + 
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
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
    label.size = 0,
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
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")















#--------------
####### Analysis by position 
#--------------

#---
# Reference group
#---
# squad_position_name was an ordered factor with labels for graphing;
  # Makes it see results and harder to relevel
  # Use squad_position_code, but also
    # dfsquads %>% count(squad_position_code)
  # relevel(squad_position_code, ref = "MF") makes it hard to see output... 
  # so just make new variable and change order or levels to relevel

# position that is first will be reference
# FW ref
dfsquads <- dfsquads %>% 
  mutate(pos_ = factor(squad_position_code, 
                       levels = c("FW", "MF", "DF", "GK")))
# MF ref
dfsquads <- dfsquads %>% 
  mutate(pos_ = factor(squad_position_code, 
                       levels = c("MF", "DF", "GK", "FW")))

# Most extreme at 95th is Forwards; at 90th it's Goal Keepers
# Least extreme at 95th and 90th is Midfielders; at 99th it's Goal Keepers

#---
# First just consider a single percentile
#---
quantreg_position_95 <- rq(age ~ Years.Since.1982*pos_, 
                           data = dfsquads, tau = .95)
# Brief view to see coef direction, not yet clustered SE
summary(quantreg_position_95)
# Cluster SE
sum_quantreg_position_95_clusterSE <- summary(quantreg_position_95, se = "boot", 
                                              cluster = dfsquads$team_year_cluster, R = num_boot_sim)
sum_quantreg_position_95_clusterSE



# Comparing 95th percentile vs median, but separately for each coefficient
# As Years.Since.1982 will tell the effect for the reference group, that is the one of interest; other interactions are differences of those
  # Not sure if there is a more efficient way, but would need to change reference group and repeat this to get each difference of 95th percentile vs median
medv_95 <- anova(rq(age ~ Years.Since.1982*pos_, 
                    data = dfsquads, 
                    tau = c(.50, .95)),
                 joint = FALSE)
medv_95



    #---
    # Implementing looping to get slope test for each position 
    #---
# to extract the coefficient of interest, this row of the table
medv_95[["table"]]["Years.Since.1982",]
# and just p value
medv_95[["table"]]["Years.Since.1982","pvalue"]






#---
# Multiple percentiles 
#---
tauval <- c(.05, .5, .95, .99)
taulab <- c("05th", "50th", "95th", "99th")

# quantreg_position_seqby05 <- rq(age ~ Years.Since.1982*pos_, 
#                            data = dfsquads, tau = seq(.05, .95, by = .05))
quantreg_position_tauval <- rq(age ~ Years.Since.1982*pos_, 
                                data = dfsquads, tau = tauval)
coef(quantreg_position_tauval) %>% round(3)
# set.seed(123)
# sum_quantreg_position_tauval_clusterSE <- summary(quantreg_position_tauval, se = "boot", 
#                                     cluster = dfsquads$team_year_cluster, R = num_boot_sim)
# sum_quantreg_position_tauval_clusterSE

# Not sure why this doesn't work for interactions: 
  # sum_quantreg_position_95_clusterSE$coefficients
  # coef(sum_quantreg_position_95_clusterSE)
  # plot(sum_quantreg_position_seqby05_clusterSE)
# Don't use plot for non-sequential tau values


      # # Method doesn't matter for results, it's about speed of processing time...
      # (quantreg_position_tauval_methodfn <- rq(age ~ Years.Since.1982*pos_, 
      #                                data = dfsquads, tau = tauval,
      #                                method = "fn"))
      # summary(quantreg_position_tauval_methodfn)
      # set.seed(123)
      # sum_quantreg_position_tauval_methodfn_clusterSE <- summary(quantreg_position_tauval_methodfn, se = "boot", 
      #                                                   cluster = dfsquads$team_year_cluster, R = num_boot_sim)
      # sum_quantreg_position_tauval_methodfn_clusterSE


#---
#### Table of each slope with SE and testing
#---
# built one myself, then later asked AI to find if this already existed
# (my emmeans package was out of date, so didn't realize there were updates to it that could do this)



#---
# My version
#---
### Set up outside the loop
thistau <- .95
allpositions <- c("MF", "DF", "GK", "FW")
# will increase this after testing 
num_boot_sim <- 200


# blank table to hold results
slopes_byposition <- NULL

# Loop over each position, get lower order term for its slope
for (thispos in allpositions){
  # Set thispos as reference group by putting it's level in the front
  dfsquads <- dfsquads %>% 
    mutate(pos_ = factor(squad_position_code, 
                         levels = c(thispos, setdiff(allpositions, thispos))))
  
  set.seed(123)
  sum_pos_thistau_bootSEcluster <- summary(
    rq(age ~ Years.Since.1982*pos_, 
       data = dfsquads, 
       tau = thistau), 
    se = "boot", 
    cluster = dfsquads$team_year_cluster, 
    R = num_boot_sim)
  
  slopes_thispos <- sum_pos_thistau_bootSEcluster$coefficients %>% 
    as_tibble() %>% 
    filter(row_number() %in% 1:2) %>% 
    mutate(Position = thispos,
           Coefficient = case_when(
             row_number() == 1 ~ "Intercept",
             row_number() == 2 ~ "Slope"
           ),
           tau = thistau # just to keep track of 
           )
  
  # Add to ongoing table for each position
  slopes_byposition <- bind_rows(slopes_byposition, 
                                 slopes_thispos)
  
}

# For every 4 years 
slopes_byposition <- slopes_byposition %>% 
  mutate(ValuePerWC = case_when(
    Coefficient == "Slope" ~ Value *4, # WC is every 4 years, per tournament change
    Coefficient == "Intercept" ~ Value),
         SEPerWC = case_when(
           Coefficient == "Slope" ~ `Std. Error`*4,
           Coefficient == "Intercept" ~ `Std. Error`)
  )
#---
# END: My version
#---


#---
# emmmeans version
#---
# Claude version with emmeans, 
  # which worked after updating emmeants past issue #458: https://github.com/rvlenth/emmeans/issues/458
#fit95 <- rq(age ~ Years.Since.1982 * pos_, data = dfsquads, tau = )
set.seed(123)
slope_emm_1tau <- emmeans::emtrends(
  quantreg_position_tauval, # fit95,
  specs   = ~ pos_,
  var     = "Years.Since.1982",
  tau = .95, #need emmeans updated, issue 458
  se      = "boot",
  cluster = dfsquads$team_year_cluster,
  R       = num_boot_sim
)

# To make into per WC values
slopes_byposition_1tau <- summary(slope_emm_1tau, infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  mutate(AgeChangePerWC = Years.Since.1982.trend * 4,
         SEPerWC    = SE * 4,
         lower.CL.PerWC = lower.CL *4,
         upper.CL.PerWC = upper.CL * 4,
         tau        = .95) 
# visually reposition...
# %>% 
#   relocate(pos_, AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC, p.value)

# if wanted: all pairwise slope differences with p-value adjustment, in one call
pairs(slope_emm_1tau)


### or all taus 
# Small note: Noticed this seems to use df from the full sample for calculating CI
# Not as ideal as using position specific; but it would still be in the thousands so not practically important
set.seed(123)
slopes_byposition_alltau <- emmeans::emtrends(quantreg_position_tauval, ~ pos_ | tau, 
                               var = "Years.Since.1982",
                      se = "boot", cluster = dfsquads$team_year_cluster, 
                      R = num_boot_sim)


# slopes by position at each tau into df
slopes_byposition_alltau_df <- summary(slopes_byposition_alltau, infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  mutate(AgeChangePerWC = Years.Since.1982.trend * 4,
         SEPerWC    = SE * 4,
         lower.CL.PerWC = lower.CL *4,
         upper.CL.PerWC = upper.CL *4) 



# One small gotcha: tau here is a numeric column, and == on floating point can occasionally misbehave (e.g. if it's stored as 0.9500000001 internally). Safer to use dplyr::near():
slopes_byposition_alltau_df %>% filter(dplyr::near(tau, .95))

# Multiple 
slopes_byposition_alltau_df %>% 
  filter(round(tau, 2) %in% c(.95, .99))


pairs(slopes_byposition_alltau)   # gives you all position-pair slope differences, separately for each tau

# To see in tibble or pull out one
pairs_alltau <- pairs(slopes_byposition_alltau) %>% 
  summary(infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  mutate(DiffPerWC      = estimate * 4,
         SEPerWC        = SE * 4,
         lower.CL.PerWC = lower.CL * 4,
         upper.CL.PerWC = upper.CL * 4)

pairs_alltau %>% filter(near(tau, .99))



# Making a table summary
# Key to use to replace them later if/when needed - such as slope table
# From the data frame, pull better names from squad_position_name to replace pos_
position_key <- dfsquads %>% 
  distinct(pos_, squad_position_name) %>% 
  mutate(pos_ = as.character(pos_)) %>% 
  deframe()   # named vector: names = pos_ codes (e.g. "MF"), values = full names
# Centralized order comes straight from squad_position_name's factor levels
# Later used in table
position_order <- levels(dfsquads$squad_position_name)

# will use position_key created above to change pos_ to the names
slopes_byposition_alltau %>% 
  filter(round(tau, 2) %in% c(.95, .99)) %>% 
  mutate(tau_label = paste0("\u03c4 = ", sprintf("%.2f", tau)), # "τ = 0.95"
         Position =  factor(position_key[as.character(pos_)], # updating non-abbrev positions
                            levels = position_order) # keep order from squad_position_names
  ) %>%   
  select(tau_label, Position, AgeChangePerWC, SEPerWC, 
         lower.CL.PerWC, upper.CL.PerWC, p.value) %>% 
  arrange(tau_label, Position) %>% 
  gt(groupname_col = "tau_label", rowname_col = "Position") %>%
  fmt_number( 
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC, p.value),
    decimals = 3
  ) %>% 
  fmt( # p values no leading zero and < .001 where appropriate
    columns = p.value, 
    fns = function(x) {
      ifelse(x < .001, 
             "<.001", 
             sub("^0\\.", ".", sprintf("%.3f", x)))
    }
  ) %>% 
  cols_merge(
    columns = c(lower.CL.PerWC, upper.CL.PerWC),
    pattern = "[{1}, {2}]"
  ) %>% 
  cols_label(
    AgeChangePerWC = "Age Δ /WC",
    SEPerWC        = "SE",
    lower.CL.PerWC = "95% CI",
    p.value        = "p"
  ) %>% 
  cols_align(
    align   = "center",
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, p.value)
  ) %>% 
  # To change header centered while the body stays some other alignment (or vice versa), that's tab_style(locations = cells_column_labels(...)) instead
  tab_style(
    style     = cell_text(align = "left"),
    locations = cells_stub()
  ) %>% 
  tab_header(title="Longevity by Position",
             subtitle = "Slope of player age per World Cup, SE bootstrapped and clustered by squad") %>%
  tab_options(table.align = "left")



### Predicted values 
# 2026 corresponds to Years.Since.1982 = 44
# Predicted values by position from regressions for all tauval
# 2026 corresponds to Years.Since.1982 = 44
set.seed(123)
pred_byposition_alltau <- emmeans::emmeans(
  quantreg_position_tauval,
  specs   = ~ pos_ | tau,
  at      = list(Years.Since.1982 = 2026 - 1982),
  se      = "boot",
  cluster = dfsquads$team_year_cluster,
  R       = num_boot_sim
)




# predicted values by position at each tau into df
pred_byposition_alltau_df <- summary(pred_byposition_alltau, infer = c(TRUE, TRUE)) %>% 
  as_tibble() %>% 
  rename(PredAge2026   = emmean,     # check names(.) if your emmeans labels this differently
         SE_Pred       = SE,
         lower.CL.Pred = lower.CL,
         upper.CL.Pred = upper.CL) %>% 
  mutate(Position = factor(position_key[as.character(pos_)], levels = position_order),
         tau_label = paste0("\u03c4 = ", sprintf("%.2f", tau)))


combined_table <- slopes_byposition_alltau_df %>% 
  filter(round(tau, 2) %in% c(.95, .99)) %>% 
  mutate(tau_label = paste0("\u03c4 = ", sprintf("%.2f", tau)), # "τ = 0.95"
         Position =  factor(position_key[as.character(pos_)], # updating non-abbrev positions
                            levels = position_order) # keep order from squad_position_names
  ) %>%   
  left_join(
    pred_byposition_alltau_df %>% 
      select(Position, tau_label, PredAge2026, SE_Pred, lower.CL.Pred, upper.CL.Pred),
    by = c("Position", "tau_label")
  ) %>% 
  select(tau_label, Position, AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC, p.value,
         PredAge2026, SE_Pred, lower.CL.Pred, upper.CL.Pred) %>% 
  arrange(tau_label, Position)


combined_table %>% 
  gt(groupname_col = "tau_label", rowname_col = "Position") %>%
  fmt_number( 
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, upper.CL.PerWC),
    decimals = 3
  ) %>% 
  fmt_number( 
    columns = c(PredAge2026, SE_Pred, lower.CL.Pred, upper.CL.Pred),
    decimals = 1
  ) %>% 
  fmt(
    columns = p.value, 
    fns = function(x) {
      ifelse(x < .001, "<.001", sub("^0\\.", ".", sprintf("%.3f", x)))
    }
  ) %>% 
  cols_merge(columns = c(lower.CL.PerWC, upper.CL.PerWC), pattern = "[{1}, {2}]") %>% 
  cols_merge(columns = c(lower.CL.Pred, upper.CL.Pred),   pattern = "[{1}, {2}]") %>% 
  cols_label(
    AgeChangePerWC = "Age Δ /WC",
    SEPerWC        = "SE",
    lower.CL.PerWC = "95% CI",
    p.value        = "p",
    PredAge2026    = "Age",
    SE_Pred        = "SE",
    lower.CL.Pred  = "95% CI"
  ) %>% 
  tab_spanner(label = "Slope (per WC cycle)", columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, p.value)) %>% 
  tab_spanner(label = "Predicted Age, 2026",  columns = c(PredAge2026, SE_Pred, lower.CL.Pred)) %>% 
  cols_align(
    align   = "center",
    columns = c(AgeChangePerWC, SEPerWC, lower.CL.PerWC, p.value, PredAge2026, SE_Pred, lower.CL.Pred)
  ) %>% 
  tab_style(style = cell_text(align = "left"), locations = cells_stub()) %>% 
  tab_header(title    = "Longevity by Position",
             subtitle = "Bootstrap and clustered slope, and predicted age at the 2026 World Cup") %>%
  tab_options(table.align = "left")






# Note that slopes_byposition and slope_all are bootstrapping, SE and therefore p values may not perfectly match; but maybe(?) should if we set.seed? Unclear if emtrends implemented in these two different ways will lead to that specific tau being calculated in the same way, so small deviations in SE and p may be acceptable 

#---
# END: emmmeans version
#---


#---
# Testing differences 
#---

### Pairwise comparisons 

taus_to_compare <- c(.5, .95, .99)
tau_pairs <- list(c(.5, .95), c(.5, .99), c(.95, .99))

pairwise_wald_byposition <- map_dfr(levels(dfsquads$squad_position_name), function(pos) {
  df_pos <- dfsquads %>% filter(squad_position_name == pos)
  
  map_dfr(tau_pairs, function(p) {
    fit_pair <- rq(age ~ Years.Since.1982, data = df_pos, tau = p)
    a   <- anova(fit_pair, test = "Wald", joint = FALSE)   # se = "nid", not bootstrapped/clustered — same accepted limitation as before
    tab <- a$table
    tibble(
      Position  = pos,
      tau_lower = p[1],
      tau_upper = p[2],
      F_value   = tab[, ncol(tab) - 1],
      p_value   = tab[, ncol(tab)]
    )
  })
})

pairwise_wald_byposition <- pairwise_wald_byposition %>%
  mutate(p_adj = p.adjust(p_value, method = "holm"))



### Just comparing 95th vs median: 
tau_pair <- c(.5, .95)

pairwise_wald_byposition_95 <- map_dfr(levels(dfsquads$squad_position_name), function(pos) {
  df_pos   <- dfsquads %>% filter(squad_position_name == pos)
  fit_pair <- rq(age ~ Years.Since.1982, data = df_pos, tau = tau_pair)
  a        <- anova(fit_pair, test = "Wald", joint = FALSE)   # se = "nid", not bootstrapped/clustered — same accepted limitation as before
  tab      <- a$table
  tibble(
    Position = pos,
    F_value  = tab[, ncol(tab) - 1],
    p_value  = tab[, ncol(tab)]
  )
}) %>%
  mutate(p_adj = p.adjust(p_value, method = "holm"))  # correcting across the 4 position tests


#---
# END: Testing differences 
#---




#--------------
# Predictions (to graph and make it concrete) 
#--------------

# With only year as predictor, it will be repetitive in the data
# Match to year, grab distinct
pred_tauval <- data.frame(dfsquads %>% select(year, squad_position_name), 
                          quantreg_position_tauval$fitted.values) %>% 
  distinct() 

colnames(pred_tauval) <- c("year", "squad_position_name", taulab)

        # ### Note, this is a more explict way to get predictions, but not necessary
        # pred_grid <-
        #   expand_grid(
        #     year = sort(unique(dfsquads$year)),
        #     squad_position_name = unique(dfsquads$squad_position_name)
        #   ) %>%
        #   mutate(
        #     Years.Since.1982 = year - 1982,
        #     pos_ = factor(case_when(
        #       squad_position_name == "Goal keeper" ~ "GK",  
        #       squad_position_name == "Defender" ~ "DF",
        #       squad_position_name == "Midfielder" ~ "MF",
        #       squad_position_name == "Forward" ~ "FW" 
        #     ),
        #     levels = levels(dfsquads$pos_))
        #   )
        # 
        # pred <- predict(
        #   quantreg_position_tauval,
        #   newdata = pred_grid
        # )
        # 
        ## And a cleaner way to get the pivoted data
        # map_dfr(seq_along(tauval), function(i){
        #   
        #   pred_grid %>%
        #     mutate(
        #       Percentile = taulab[i],
        #       age = pred[,i]
        #     )
        #   
        # })




pred_tauval <- pred_tauval %>% 
  pivot_longer(
    -c(year, squad_position_name),
    names_to = "Percentile", 
    values_to = "age",
  ) %>% 
  arrange(year, Percentile)

# Labels for lines 
line_labels <- pred_tauval %>%
  group_by(Percentile, squad_position_name) %>%
  slice_max(year, n = 1) %>%
  ungroup()

# Label of slopes; year and age determine placement on graph
  # short cut to compute slope from end points rather than map through regression results
  # coef(quantreg_position_tauval)
slope_labels <- pred_tauval %>%
  group_by(Percentile, squad_position_name) %>%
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
        # "95th" ~ 0.70,
        # "90th" ~ -0.70,
        "50th" ~ 0,
        #"10th" ~ 0
        "05th" ~ 0
      )
  )



# Graph of just percentile lines
  # facet wrap for position
pred_tauval %>%
  ggplot(aes(x = year, y = age, color = Percentile)) +
  geom_line() + 
  facet_wrap(.~squad_position_name) + #, scales = "free_y") + 
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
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
    label.size = 0,
    label.padding = unit(.08, "lines"),
    show.legend = FALSE
  ) +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
                                .15)) # extra room for labels
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages by Position",
       subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
       caption = "Slopes represent change in age per World Cup (every 4 years) for each percentile", 
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")



# With all data points, but facet wrap by position
dfsquads %>% 
  ggplot(aes(x = year, y = age, 
             color = Percentile # not in dfsquads, but matches labels to color
  )) +
  geom_jitter(color = "grey",# palette_green,
              shape = 21, fill = NA,
              height = 0, width = .8, alpha=.3) +
  geom_line(data = pred_tauval, 
            mapping = aes(x = year, y = age, color = Percentile)) +
  facet_wrap(.~squad_position_name) + #, scales = "free_y") + 
  scale_color_brewer(palette = "Set1", 
                     name = "Position") + 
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
    label.size = 0,
    label.padding = unit(.08, "lines"),
    show.legend = FALSE
  ) +
  # To only show actual years in the data
  scale_x_continuous(
    breaks = sort(unique(dfsquads$year)), 
    guide = guide_axis(angle = 45), 
    expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
                                .15)) # extra room for labels
  ) +
  labs(title = "Men's World Cup (1982-2026) Player Ages by Position",
       subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
       caption = "Slopes represent change in age per World Cup (every 4 years) for each percentile", 
       x = "Year", y = "Player Age (Years)") + 
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank(),
        legend.position = "none")



# # How else to visualize the interaction? 
    # # Don't really like this option 
    # library(visreg)
    # visreg(quantreg_position_95, "Years.Since.1982", by="pos_", overlay=TRUE)
    # visreg(quantreg_position_tauval, "Years.Since.1982", by="pos_", overlay=TRUE)






# # Just focusing on upper percentiles 
#   # Switch to color by position (not Percentile) and facet by Percentile (not position)
# # Doesn't really give much new info
# pred_tauval %>%
#   filter(Percentile %in% c("90th", "95th")) %>% 
#   ggplot(aes(x = year, y = age, color = squad_position_name )) +
#   geom_line() + 
#   facet_wrap(.~Percentile) + #, scales = "free_y") + 
#   scale_color_brewer(palette = "Set1", 
#                      name = "Position") +
#   geom_label(
#     data = slope_labels %>% filter(Percentile %in% c("90th", "95th")),
#     aes(label = label),
#     fill = scales::alpha("white", .75),
#     #color = "black",
#     size = 2.6,
#     label.size = 0,
#     label.padding = unit(.08, "lines"),
#     show.legend = FALSE
#   ) +
#   # To only show actual years in the data
#   scale_x_continuous(
#     breaks = sort(unique(dfsquads$year)), 
#     guide = guide_axis(angle = 45), 
#     expand = expansion(mult = c(0.02, # 0.02)) # extra space on the right
#                                 .15)) # extra room for labels
#   ) +
#   labs(title = "Men's World Cup (1982-2026) Player Ages by Position",
#        subtitle = "Quantile Regression Fit Lines at Selected Percentiles",
#        caption = "Slopes represent change in age per World Cup (every 4 years) for each percentile", 
#        x = "Year", y = "Player Age (Years)") + 
#   theme_minimal() +
#   theme(panel.grid.minor.x = element_blank(),
#         #legend.position = "none"
#         )
# 



# ____________
# # # Various messy labeling attempts
# ____________
      # # Combine percentile and slope labels 
      # line_slope_labels <- line_labels %>%
      #   left_join(
      #     slope_labels %>%
      #       select(Percentile, squad_position_name, slope_per_wc),
      #     by = c("Percentile", "squad_position_name")
      #   ) %>%
      #   mutate(
      #     label = sprintf("%s %+.3f/WC",
      #                     Percentile,
      #                     slope_per_wc)
      #   ) %>% 
      #   # now nudging for graph placement
      #   mutate(
      #     year = 2004,
      #     age = age + c(-0.25, -0.10, 0.10, 0.25)
      #   )
      # 
      # # Or create a slope box like a legend
      # slope_legend_labels <-
      #   slope_labels %>%
      #   left_join(
      #     pred_tauval %>%
      #       group_by(squad_position_name) %>%
      #       summarize(
      #         ymin = min(age),
      #         ymax = max(age),
      #         .groups = "drop"
      #       ),
      #     by = "squad_position_name"
      #   ) %>%
      #   mutate(
      #     year = min(pred_tauval$year) + 2,
      #     ymid = (ymin + ymax) / 2,
      #     rank = match(Percentile, rev(taulab)),
      #     # equally spaced around the midpoint
      #     age = ymid + c(1.5, 0.5, -0.5, -1.5) *
      #       (ymax - ymin) / 12, # controls spacing, adjust
      #     label = sprintf("%s  %+.3f/WC", Percentile, slope_per_wc)
      #   )
      # 
      # # Or one box
      # slope_box_labels <-
      #   slope_labels %>%
      #   arrange(squad_position_name,
      #           factor(Percentile, levels = rev(taulab))) %>%
      #   mutate(
      #     line = sprintf("%-4s %+.3f/WC", Percentile, slope_per_wc)
      #   ) %>%
      #   group_by(squad_position_name) %>%
      #   summarize(
      #     label = paste(line, collapse = "\n"),
      #     .groups = "drop"
      #   ) %>% 
      #   # now compute a dynamic position (assumes not scaled freely)
      #   left_join(
      #     pred_tauval %>%
      #       group_by(squad_position_name) %>%
      #       summarize(
      #         xmin = min(year),
      #         xmax = max(year),
      #         ymin = min(age),
      #         ymax = max(age),
      #         .groups = "drop"
      #       ),
      #     by = "squad_position_name"
      #   ) %>%
      #   mutate(
      #     year = xmin + 0.03 * (xmax - xmin),
      #     age  = (ymin + ymax) / 2
      #   )
    
    # Removed various prior labeling from ggplot
        # # Labels slopes
        # geom_label(
        #   data = slope_labels,
        #   aes(label = label),
        #   fill = "white",
        #   show.legend = FALSE
        # ) +
        # Labels slopes
        # ggrepel::geom_text_repel(
        #   data = slope_labels,
        #   aes(label = label
        #   )) +
        # # Legend for slopes
        # geom_label(
        #   data = slope_box_labels,
        #   aes(label = label),
        #   hjust = 0,
        #   vjust = 0.5,
        #   size = 2.7,
        #   lineheight = 1.05,
        #   fill = scales::alpha("white", 0.85),
        #   label.size = 0.25,
        #   label.padding = unit(0.15, "lines"),
        #   show.legend = FALSE
        # ) + 
# ____________
# # # END: Various messy labeling attempts
# ____________



