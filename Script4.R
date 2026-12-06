# load in libraries
install.packages("data.table")
library(data.table)

library(dplyr)
library(lubridate)
library(ggplot2)

## download data 

library(readxl)
sulfate_topten <- read_excel("sulfate_topten.xlsx")
View(sulfate_topten)

# filter out under 2m lakes 

lakes_greater_2m <- sulfate_topten%>%
  filter(lake_maxdepth_m >= 2)
View(lakes_greater_2m)

#group by yearly average

str(lakes_greater_2m)

lakes_greater_2m$year_only<- as.numeric(substr(lakes_greater_2m$sample_date, 1, 4))

head(lakes_greater_2m$year_only, 10)

yearly_avg<- lakes_greater_2m%>%
  group_by(year_only)%>%
  summarize(so4_mgl= mean(so4_mgl, na.rm = TRUE))
View(yearly_avg)


# plot yearly avg

ggplot(yearly_avg, aes(x=year_only, y= so4_mgl)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2) +
  geom_vline(xintercept = 1990, linetype = "dashed", color = "red") +
  labs(
    title = "Average Lake Sulfate Levels Over Time",
    subtitle = "Dashed line marks 1990 Clean Air Act Amendments",
    x = "Year",
    y = "Average Sulfate (mg/L)"
  ) +
  theme_minimal()



library(readxl)
sulfate_topten <- read_excel("sulfate_topten.xlsx")
View(sulfate_topten)

names(sulfate_topten)

summary(sulfate_topten$so4_mgl)
head(sulfate_topten[, c("source_id", "source_sample_siteid", "so4_mgl")])

sulfate_topten %>%
  count(source_id, sort = TRUE)
sulfate_topten %>%
  group_by(source_id) %>%
  summarise(
    n = sum(!is.na(so4_mgl)),
    median_so4 = median(so4_mgl, na.rm = TRUE),
    min_so4 = min(so4_mgl, na.rm = TRUE),
    max_so4 = max(so4_mgl, na.rm = TRUE)
  ) %>%
  arrange(desc(n))

install.packages("data.table")  # only needed once
library(data.table)


chemistry_limno <- fread(file.choose())


View(chemistry_limno)

names(chemistry_limno)
ls()

names(sulfate)
###############################################################################
#  Random Forest + SHAP: a beginner's walkthrough for finding "drivers"
#
#  Goal: figure out which environmental variables best explain (or "drive")
#        a response we care about, and in which direction they push it.
#
#  This follows the same recipe used in the deep_water_bloom_drivers project
#  (randomForest for the model, %IncMSE for variable importance, fastshap
#  with nsim = 100 for SHAP values, beeswarm + dependence plots), but on a
#  tiny built-in data set so you can run it start to finish in a minute or two.
#
#  The data: R's built-in `airquality` data set. Daily air measurements in
#  New York, May to September 1973.
#     Ozone   = ozone concentration (ppb)      <- our RESPONSE (what we explain)
#     Solar.R = solar radiation (Langleys)     <- predictor
#     Wind    = average wind speed (mph)       <- predictor
#     Temp    = maximum daily temperature (F)  <- predictor
#     Month   = month of the year (5 to 9)     <- predictor
#
#  Question we are asking: "What drives high ozone days?"
#
#  How to use this script: run it one section at a time (in RStudio, put your
#  cursor in a section and press Ctrl+Enter / Cmd+Enter line by line), read
#  the comments, and look at each output before moving on.
###############################################################################


# ---- 0. Install and load packages -------------------------------------------
# You only need to install packages once per computer. The line below installs
# anything that is missing, then library() loads them for this session.

pkgs <- c("randomForest", # builds the random forest model
          "fastshap",     # calculates SHAP values for any model
          "ggplot2",      # makes the plots
          "ggbeeswarm")   # makes the "beeswarm" SHAP summary plot
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(randomForest)
library(fastshap)
library(ggplot2)
library(ggbeeswarm)

# Random forests and SHAP both use random numbers. Setting a "seed" makes the
# random numbers the same every time, so you get the same answer as your
# classmates (and as yourself next week).
set.seed(123)


# ---- 1. Load and look at the data -------------------------------------------
data("airquality")
View(airquality)

head(airquality)      # first 6 rows
summary(airquality)   # min / max / mean of each column, and how many NAs

# Notice the "NA's" lines in the summary: some days are missing Ozone or
# Solar.R. NA means "Not Available" (no measurement was taken).


# ---- 2. Keep only the columns we need, and handle missing values -------------
# We drop "Day" because day-of-month (1 to 31) has no physical reason to
# affect ozone. Choosing predictors that make scientific sense is YOUR job;
# the model will happily find patterns in nonsense columns too.

df <- airquality[, c("Ozone", "Solar.R", "Wind", "Temp", "Month")]

View(df)

# randomForest() cannot use rows with NAs, so the simplest fix is to remove
# any row that has a missing value in any column. (Fancier options exist,
# like filling gaps by interpolation, but removing rows is honest and simple.)
nrow(df)              # rows before
df <- na.omit(df)
nrow(df)              # rows after -- we lost some data, which is a trade-off

# Always ask: did removing rows change the data a lot? Here we keep ~111 of
# 153 days, mostly losing days where Ozone was not measured.


# ---- 3. Fit the random forest -------------------------------------------------
# A random forest is a big collection of decision trees. Each tree:
#   * is grown on a random bootstrap sample of the rows (some rows repeated,
#     about 1/3 of rows left out), and
#   * at each split, only gets to choose from a random subset of predictors.
# The forest's prediction is the average of all the trees' predictions.
# Averaging many slightly different trees makes the model stable and good at
# capturing non-linear relationships and interactions without us specifying them.
#
# The formula `Ozone ~ .` means "predict Ozone using all the other columns".
#
# Key settings:
#   ntree      = how many trees (more is more stable; 500 is a common default)
#   mtry       = how many predictors each split may choose from
#                (default for regression = number of predictors / 3)
#   importance = TRUE tells it to calculate variable importance (Step 4)

rf <- randomForest(Ozone ~ .,
                   data       = df,
                   ntree      = 500,
                   importance = TRUE)

rf
# How to read this printout:
#   "Mean of squared residuals" = average squared prediction error (lower = better)
#   "% Var explained"           = like an R-squared, as a percentage
#
# IMPORTANT: these numbers are "out-of-bag" (OOB). Each tree never saw the
# ~1/3 of rows that were left out of its bootstrap sample, so those rows act
# like a built-in test set. That means OOB R-squared is an honest estimate of
# how well the model predicts NEW data, not just how well it memorized this data.

oob_r2 <- rf$rsq[length(rf$rsq)]
cat("OOB R-squared:", round(oob_r2, 2), "\n")

# Rule of thumb: if the OOB R-squared is low (say below ~0.3), the predictors
# don't explain the response well, and you should be careful about calling
# any of them "drivers".

# Optional check: does the error level off as trees are added? If the line is
# flat on the right side, 500 trees was plenty.
plot(rf, main = "OOB error vs. number of trees")

# (In the bloom project, ntree, mtry and nodesize were tuned with a grid
#  search and the combination with the best OOB R-squared was kept. For
#  learning, the defaults are fine.)


# ---- 4. Variable importance (%IncMSE) -----------------------------------------
# Question: "Which predictors matter most for the model's accuracy?"
#
# %IncMSE ("percent increase in mean squared error") is calculated like this:
#   1. Measure the model's OOB error.
#   2. Randomly shuffle ONE predictor's column (destroying its information).
#   3. Measure the error again.
# If shuffling a variable makes the predictions much worse, the model was
# relying on it, so it gets a high %IncMSE. Values near 0 (or negative) mean
# the variable was not useful.

imp <- importance(rf, type = 1)   # type = 1 gives %IncMSE
imp <- imp[order(imp[, 1], decreasing = TRUE), , drop = FALSE]
imp

varImpPlot(rf, type = 1, main = "Variable importance (%IncMSE)")

# LIMITATION: importance tells you HOW MUCH a variable matters, but not in
# WHICH DIRECTION (does more wind raise or lower ozone?). That is what SHAP
# adds.


# ---- 5. SHAP values --------------------------------------------------------------
# SHAP = SHapley Additive exPlanations. For EVERY row (every day) and EVERY
# predictor, SHAP gives a number that says:
#
#    "How much did this predictor push THIS day's prediction above or below
#     the average prediction?"
#
#   * positive SHAP -> that variable pushed predicted ozone UP on that day
#   * negative SHAP -> it pushed predicted ozone DOWN
#   * SHAP is in the SAME UNITS as the response (here, ppb of ozone)
#
# The idea comes from game theory: the predictors are "players" on a team
# and the prediction is the "payout"; SHAP fairly splits the payout among them.
#
# fastshap estimates SHAP values by simulation (Monte Carlo). nsim = 100 means
# it repeats the random simulation 100 times and averages, which makes the
# estimates stable. Bigger nsim = more accurate but slower.

X <- df[, c("Solar.R", "Wind", "Temp", "Month")]   # predictors only, no response

# fastshap needs a small "prediction wrapper": a function that takes the model
# and some data and returns a plain vector of predictions.
pred_fun <- function(object, newdata) {
  predict(object, newdata = newdata)
}

shap <- fastshap::explain(
  object       = rf,
  X            = X,
  pred_wrapper = pred_fun,
  nsim         = 100      # same as the bloom project; takes ~1 min here
)
shap <- as.data.frame(shap)

head(shap)   # one row per day, one column per predictor, values in ppb

# Sanity check that helps the idea click: for a single day, the average
# prediction + the sum of that day's SHAP values should be close to the
# model's prediction for that day (close, not exact, because the SHAP values
# are simulated estimates).
avg_pred <- mean(predict(rf, newdata = X))
day1     <- 1
cat("Average prediction:            ", round(avg_pred, 1), "\n",
    "Sum of SHAP values for day 1:  ", round(sum(shap[day1, ]), 1), "\n",
    "Average + SHAP sum:            ", round(avg_pred + sum(shap[day1, ]), 1), "\n",
    "Model's prediction for day 1:  ", round(predict(rf, X[day1, ]), 1), "\n")


# ---- 6. Turn SHAP output into a "long" table for plotting --------------------
# ggplot likes "long" data: one row per (day, variable) pair, with that
# variable's actual value and its SHAP value side by side.

shap_long <- data.frame(
  day      = rep(seq_len(nrow(X)), times = ncol(X)),
  variable = rep(names(X), each = nrow(X)),
  value    = unlist(X,    use.names = FALSE),   # the real measurement
  shap     = unlist(shap, use.names = FALSE)    # how much it moved the prediction
)

# Overall SHAP importance = average of the ABSOLUTE SHAP values. This is a
# second way to rank variables. Compare it to the %IncMSE ranking from Step 4;
# they usually agree on the top drivers.
shap_rank <- aggregate(abs(shap) ~ variable, data = shap_long, FUN = mean)
names(shap_rank)[2] <- "mean_abs_shap"
shap_rank <- shap_rank[order(shap_rank$mean_abs_shap, decreasing = TRUE), ]
shap_rank

# Order the variables so the most important is at the top of the plots
shap_long$variable <- factor(shap_long$variable,
                             levels = rev(shap_rank$variable))

# To color points by "low vs. high value" on one shared color scale, we
# standardize each variable (z-score: 0 = average, +2 = very high, -2 = very low).
shap_long$value_z <- ave(shap_long$value, shap_long$variable,
                         FUN = function(v) as.numeric(scale(v)))


# ---- 7. Beeswarm plot (the SHAP summary plot) --------------------------------
# One dot = one day. Each row of dots = one predictor.
#   x position = SHAP value (left of 0 = lowered ozone, right = raised ozone)
#   color      = whether that day's value of the predictor was low or high
#
# HOW TO READ IT:
#   * Rows near the top are the most important (widest spread of SHAP values).
#   * Look at where the colors fall. If red/high values sit on the RIGHT and
#     blue/low values on the LEFT, then "higher X -> higher ozone".
#     If it's the reverse, "higher X -> lower ozone".
#   * A long tail on one side means that variable occasionally has a big effect.

p_bee <- ggplot(shap_long, aes(x = shap, y = variable, color = value_z)) +
  geom_vline(xintercept = 0, color = "grey60") +
  geom_quasirandom(orientation = "y", size = 1.5, width = 0.3) +
  scale_color_gradient2(low = "#2166AC", mid = "grey85", high = "#B2182B",
                        limits = c(-2.5, 2.5), oob = scales::squish,
                        name = "Predictor\nvalue\n(low to high)",
                        breaks = c(-2, 0, 2), labels = c("low", "avg", "high")) +
  labs(title = "SHAP summary: what drives predicted ozone?",
       x = "SHAP value (change in predicted ozone, ppb)",
       y = NULL) +
  theme_bw()

print(p_bee)
ggsave("shap_beeswarm.png", p_bee, width = 7, height = 4, dpi = 300)


# ---- 8. Dependence plots (SHAP vs. the predictor's actual value) -------------
# The beeswarm shows direction roughly; dependence plots show the SHAPE of
# each relationship. One panel per predictor:
#   x = the measured value of the predictor
#   y = its SHAP value (effect on predicted ozone)
#   blue line = smoothed trend
#
# HOW TO READ IT:
#   * A rising line = higher values push ozone up.
#   * A flat section = changes in that range don't matter to the model.
#   * A bend or "step" = a threshold, e.g. "above ~80 F, ozone climbs fast".
#     Finding thresholds like this is one of the most useful things RF + SHAP
#     can do, because a linear regression would draw a straight line instead.
#   * Where the line crosses y = 0 is roughly the value at which that
#     predictor switches from lowering to raising the prediction.

p_dep <- ggplot(shap_long, aes(x = value, y = shap)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#2166AC") +
  # most important variable first (top-left panel)
  facet_wrap(~ factor(variable, levels = shap_rank$variable), scales = "free_x") +
  labs(title = "SHAP dependence plots",
       x = "Predictor value",
       y = "SHAP value (ppb ozone)") +
  theme_bw()

print(p_dep)
ggsave("shap_dependence.png", p_dep, width = 8, height = 6, dpi = 300)


# ---- 9. Putting it into words ------------------------------------------------
# A typical results sentence combines all three pieces:
#   (1) how good the model is, (2) which variables matter most, and
#   (3) which direction / shape their effects take. For example:
#
#   "The random forest explained XX% of the variation in ozone (OOB R^2).
#    Temperature and wind were the most important predictors. Ozone
#    predictions increased sharply when maximum temperature exceeded about
#    __ F and decreased with higher wind speeds, levelling off above __ mph."
#
# Fill in the blanks from YOUR output above.
#
# THINGS TO KEEP IN MIND:
#   * "Driver" here means "the model relies on it to predict", NOT proof of
#     cause and effect. Temperature and sunlight are correlated, for example,
#     so the model may split credit between them. Use your science knowledge
#     to interpret.
#   * Results are only as good as the model. Report the OOB R-squared.
#   * With small data sets, re-run with a different set.seed() and check that
#     the top drivers stay the same.
#
# EXERCISES TO TRY:
#   1. Add "Day" back in as a predictor. Does the model think it matters?
#      Why might a nonsense variable still get some importance?
#   2. Change set.seed(123) to another number and re-run everything. Which
#      results change and which stay the same?
#   3. Swap in your own data frame: put your response in place of Ozone and
#      your predictors in place of Solar.R, Wind, Temp, Month.


###################################################################
##################################################################
############ MY OWN RANDOM FORREST MODEL######################
################################################################
################################################################



sulfate_nlcd_A_model <- readRDS("sulfate_nlcd_A_model.rds")
View(sulfate_nlcd_A_model)


########################################
##########Precipitation###############
########################################


library(readr)
zone_climate_monthly <- read_csv("excel tables/zone_climate_monthly.csv")
View(zone_climate_monthly)

names(zone_climate_monthly)




library(dplyr)

climate_ppt <- zone_climate_monthly %>%
  select(
    zoneid,
    climate_year,
    climate_month,
    spatial_division,
    climate_ppt_mm
  )




climate_ppt %>%
  count(zoneid, spatial_division, climate_year, climate_month) %>%
  filter(n > 1)





library(dplyr)

climate_ppt_hu12 <- climate_ppt %>%
  filter(spatial_division == "hu12") %>%
  select(
    zoneid,
    climate_year,
    climate_month,
    climate_ppt_mm
  ) %>%
  rename(hu12_zoneid = zoneid)

View(climate_ppt_hu12)

sulfate_nlcd_A_model <- sulfate_nlcd_A_model %>%
  left_join(
    climate_ppt_hu12,
    by = c(
      "hu12_zoneid",
      "sample_year" = "climate_year",
      "sample_month" = "climate_month"
    )
  )



















