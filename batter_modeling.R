# Script: batter_modeling.R

# INTRODUCTION
# The EDA showed that home batters strike out less, walk more, and have a
# higher wOBA than away batters, and that batter outcomes shift with the
# inning, the pitcher faced, and the month.
# Here we model batter performance with linear regression. The question is
# whether batting at home is still associated with better performance once we
# account for how well the batter makes contact, their plate discipline, and
# the game environment they hit in.

# load libraries 
library(tidyverse)
library(modelr)
library(broom)

# pull data in 
model_file <- "data/processed/batter_season_model.rds"

non_pa_pattern <- paste(c("caught_stealing", "pickoff", "stolen_base", "truncated_pa",
                          "wild_pitch", "passed_ball", "runner_double_play",
                          "other_advance", "game_advisory"), collapse="|")
swing_descriptions <- c("hit_into_play", "foul", "foul_tip", "foul_bunt",
                        "swinging_strike", "swinging_strike_blocked", "missed_bunt",
                        "bunt_foul_tip", "foul_pitchout", "swinging_pitchout")
whiff_descriptions <- c("swinging_strike", "swinging_strike_blocked",
                        "missed_bunt", "swinging_pitchout")

summarise_batters <- function(f) {
  d <- readRDS(f)
  if (!"launch_speed_angle" %in% names(d)) d$launch_speed_angle <- NA_real_
  
  d <- d |>
    mutate(game_year = as.integer(game_year),
           batting_context = if_else(inning_topbot == "Top", "Away", "Home"),
           events = na_if(as.character(events), ""),
           description = as.character(description),
           type = as.character(type),
           zone = as.integer(zone),
           stand = as.character(stand),
           pitch_type = as.character(pitch_type))
  
  # The starter is the first pitcher used by the fielding team in each game
  starters <- d |>
    arrange(game_pk, inning_topbot, at_bat_number, pitch_number) |>
    distinct(game_pk, inning_topbot, .keep_all=TRUE) |>
    select(game_pk, inning_topbot, starter=pitcher)
  
  d <- d |>
    left_join(starters, by=c("game_pk", "inning_topbot")) |>
    mutate(vs_reliever = pitcher != starter,
           is_swing = description %in% swing_descriptions,
           is_whiff = description %in% whiff_descriptions,
           in_zone = zone %in% 1:9,
           out_zone = zone %in% 11:14)
  
  keys <- c("game_year", "batter", "batting_context")
  
  pa_stats <- d |>
    filter(!is.na(events), !str_detect(events, non_pa_pattern)) |>
    group_by(across(all_of(keys))) |>
    summarise(pa = n(),
              woba = sum(woba_value, na.rm=TRUE) / sum(woba_denom, na.rm=TRUE),
              stand = if_else(n_distinct(stand) > 1, "S", first(stand)),
              reliever_share = mean(vs_reliever),
              late_share = mean(inning >= 7),
              .groups="drop")
  
  bip_stats <- d |>
    filter(type == "X") |>
    group_by(across(all_of(keys))) |>
    summarise(avg_exit_velo = mean(launch_speed, na.rm=TRUE),
              avg_launch_angle = mean(launch_angle, na.rm=TRUE),
              hard_hit = mean(launch_speed >= 95, na.rm=TRUE),
              barrel = mean(launch_speed_angle == 6, na.rm=TRUE),
              .groups="drop")
  
  pitch_stats <- d |>
    group_by(across(all_of(keys))) |>
    summarise(chase = sum(out_zone & is_swing) / sum(out_zone),
              zone_swing = sum(in_zone & is_swing) / sum(in_zone),
              whiff = sum(is_whiff) / sum(is_swing),
              ff_velo_faced = mean(release_speed[which(pitch_type == "FF")], na.rm=TRUE),
              .groups="drop")
  
  rm(d); gc()
  
  pa_stats |>
    left_join(bip_stats, by=keys) |>
    left_join(pitch_stats, by=keys)
}

if (file.exists(model_file)) {
  batter_seasons <- readRDS(model_file)
} else {
  processed_files <- sort(list.files("data/processed",
                                     pattern="^statcast_clean_202[1-5]\\.rds$",
                                     full.names=TRUE))
  batter_seasons <- map_dfr(processed_files, summarise_batters)
  saveRDS(batter_seasons, model_file)
}

# keep batter/season/contexts with at least 100 plate appearances
batters <- batter_seasons |>
  filter(pa >= 100) |>
  mutate(batting_context = factor(batting_context, levels=c("Away", "Home")),
         season = as.character(game_year)) |>
  drop_na(woba, avg_exit_velo, avg_launch_angle, hard_hit, barrel,
          chase, zone_swing, whiff, reliever_share, late_share, ff_velo_faced)

#view batters 
batters

#explore output 
ggplot(batters, aes(x=woba)) +
  geom_histogram(binwidth=0.005) +
  labs(x="wOBA") +
  theme_minimal()

# wOBA by home and away
ggplot(batters, aes(x=batting_context, y=woba)) +
  geom_boxplot() +
  labs(x="Batting", y="wOBA") +
  theme_minimal()

# wOBA by season
ggplot(batters, aes(x=season, y=woba)) +
  geom_boxplot() +
  labs(x="Season", y="wOBA") +
  theme_minimal()

# check relationships 
ggplot(batters, aes(x=avg_exit_velo, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(x="Average Exit Velocity (mph)", y="wOBA") +
  theme_minimal()

ggplot(batters, aes(x=avg_launch_angle, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(x="Average Launch Angle (deg)", y="wOBA") +
  theme_minimal()

ggplot(batters, aes(x=barrel, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(x="Barrel Rate", y="wOBA") +
  theme_minimal()

ggplot(batters, aes(x=chase, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(x="Chase Rate", y="wOBA") +
  theme_minimal()

ggplot(batters, aes(x=reliever_share, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(x="Share of PAs Against Relievers", y="wOBA") +
  theme_minimal()

# candidate models 
f0 <- woba ~ 1
f1 <- woba ~ batting_context
f2 <- woba ~ batting_context + season
f3 <- woba ~ batting_context + season +
  avg_exit_velo + avg_launch_angle + hard_hit + barrel
f4 <- woba ~ batting_context + season +
  avg_exit_velo + avg_launch_angle + hard_hit + barrel +
  chase + zone_swing + whiff
f5 <- woba ~ batting_context + season +
  avg_exit_velo + avg_launch_angle + hard_hit + barrel +
  chase + zone_swing + whiff +
  stand + reliever_share + late_share + ff_velo_faced

# Goodness-of-fit
fit1 <- lm(f1, data=batters)
fit2 <- lm(f2, data=batters)
fit3 <- lm(f3, data=batters)
fit4 <- lm(f4, data=batters)
fit5 <- lm(f5, data=batters)

bind_rows(glance(fit1), glance(fit2), glance(fit3), glance(fit4), glance(fit5)) |>
  mutate(model=c("fit1", "fit2", "fit3", "fit4", "fit5")) |>
  select(model, r.squared, adj.r.squared, AIC, BIC)


# partitioning the dataset
# partition batters (not rows) 
set.seed(2)
batter_ids <- tibble(batter=unique(batters$batter))

batter_part <- resample_partition(batter_ids,
                                  p=c(train=0.6,
                                      valid=0.2,
                                      test=0.2))

batters_part <- list(
  train = batters |> semi_join(as.data.frame(batter_part$train), by="batter"),
  valid = batters |> semi_join(as.data.frame(batter_part$valid), by="batter"),
  test = batters |> semi_join(as.data.frame(batter_part$test), by="batter"))

map_int(batters_part, nrow)

# Training
fit_t0 <- lm(f0, data=batters_part$train)
fit_t1 <- lm(f1, data=batters_part$train)
fit_t2 <- lm(f2, data=batters_part$train)
fit_t3 <- lm(f3, data=batters_part$train)
fit_t4 <- lm(f4, data=batters_part$train)
fit_t5 <- lm(f5, data=batters_part$train)

# Validation
# fit_t0 predicts the average wOBA for everyone, which gives a baseline to beat.
rmse(fit_t0, batters_part$valid) # intercept only
rmse(fit_t1, batters_part$valid) # home/away
rmse(fit_t2, batters_part$valid) # + season
rmse(fit_t3, batters_part$valid) # + contact quality
rmse(fit_t4, batters_part$valid) # + plate discipline
rmse(fit_t5, batters_part$valid) # + game environment

mae(fit_t0, batters_part$valid)
mae(fit_t1, batters_part$valid)
mae(fit_t2, batters_part$valid)
mae(fit_t3, batters_part$valid)
mae(fit_t4, batters_part$valid)
mae(fit_t5, batters_part$valid)

# model selection 
step1 <- function(response, predictors, candidates, partition)
{
  rhs <- paste0(paste0(predictors, collapse="+"), "+", candidates)
  formulas <- lapply(paste0(response, "~", rhs), as.formula)
  rmses <- sapply(formulas,
                  function(fm) rmse(lm(fm, data=partition$train),
                                    data=partition$valid))
  names(rmses) <- candidates
  attr(rmses, "best") <- rmses[which.min(rmses)]
  rmses
}

model <- NULL
preds <- "1"
cands <- c("batting_context", "season", "stand",
           "avg_exit_velo", "avg_launch_angle", "hard_hit", "barrel",
           "chase", "zone_swing", "whiff",
           "reliever_share", "late_share", "ff_velo_faced")

repeat {
  s1 <- step1("woba", preds, cands, batters_part)
  best <- attr(s1, "best")
  if (length(model) > 0 && best >= tail(model, 1)) break
  model <- c(model, best)
  preds <- setdiff(c(preds, names(best)), "1")
  cands <- setdiff(cands, names(best))
  if (length(cands) == 0) break
}

model

step_model <- tibble(index=seq_along(model),
                     variable=factor(names(model), levels=names(model)),
                     RMSE=model)

ggplot(step_model, aes(y=RMSE)) +
  geom_point(aes(x=variable)) +
  geom_line(aes(x=index)) +
  labs(title="Stepwise model selection", x="Variable Added") +
  theme_minimal() +
  theme(axis.text.x=element_text(angle=45, hjust=1))

# Home/away is the variable we care about for this project, so it is kept in
# the final model even if stepwise selection does not pick it.
final_preds <- union(preds, "batting_context")
f_step <- as.formula(paste("woba ~", paste(final_preds, collapse=" + ")))
f_step

# Cross-validation
# We compare the candidate models with 5-fold cross-validation on the combined
# training and validation data. As with the partition above, folds are split
# by batter.
set.seed(3)
batters_train <- bind_rows(batters_part$train, batters_part$valid)

cv_folds <- tibble(batter=unique(batters_train$batter)) |>
  mutate(fold=sample(rep(1:5, length.out=n())))

batters_cv <- tibble(fold=1:5) |>
  mutate(train = map(fold, ~ batters_train |>
                       filter(batter %in% cv_folds$batter[cv_folds$fold != .x])),
         test = map(fold, ~ batters_train |>
                      filter(batter %in% cv_folds$batter[cv_folds$fold == .x])))

do_batter_cv <- function(formula) {
  batters_cv |>
    mutate(fit = map(train, ~ lm(formula, data = .)),
           rmse = map2_dbl(fit, test, ~ rmse(.x, .y))) |>
    summarize(cv_rmse = mean(rmse)) |>
    pull(cv_rmse)
}

do_batter_cv(f1)
do_batter_cv(f2)
do_batter_cv(f3)
do_batter_cv(f4)
do_batter_cv(f5)
do_batter_cv(f_step)

# final model
fit_final <- lm(f_step, data=batters_train)

rmse(fit_final, batters_part$test)
mae(fit_final, batters_part$test)

summary(fit_final)

tidy(fit_final, conf.int=TRUE)

# The batting_contextHome row is the estimated difference in wOBA between home
# and away, holding the other variables in the model constant.

# Plotting the predictions
batters_part$test |>
  add_predictions(fit_final) |>
  ggplot(aes(x=pred, y=woba)) +
  geom_point(alpha=0.3) +
  geom_abline(color="red") +
  labs(x="Predicted wOBA", y="Observed wOBA") +
  theme_minimal()

# MODEL DIAGNOSTICS
# Residuals versus fitted values
batters_train |>
  add_predictions(fit_final) |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=pred, y=resid)) +
  geom_point(alpha=0.2) +
  geom_hline(yintercept=0, color="red") +
  labs(x="Predicted wOBA", y="Residuals") +
  theme_minimal()

# Residuals versus plate appearances
# Rows with fewer plate appearances should have noisier wOBA, so we expect the
# residuals to spread out on the left.
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=pa, y=resid)) +
  geom_point(alpha=0.2) +
  geom_hline(yintercept=0, color="red") +
  labs(x="Plate Appearances", y="Residuals") +
  theme_minimal()

# Normality of residuals
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(sample=resid)) +
  geom_qq() +
  geom_qq_line(color="red") +
  theme_minimal()

batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=resid)) +
  geom_histogram(bins=60) +
  labs(x="Residuals") +
  theme_minimal()

# Residuals and candidate predictors
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=season, y=resid)) +
  geom_boxplot() +
  labs(x="Season", y="Residuals") +
  theme_minimal()

batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=stand, y=resid)) +
  geom_boxplot() +
  labs(x="Batter Handedness", y="Residuals") +
  theme_minimal()

batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=batting_context, y=resid)) +
  geom_boxplot() +
  labs(x="Batting", y="Residuals") +
  theme_minimal()

# SWING-LEVEL FATIGUE MODEL
# the season-level model averages out game-to-game changes like rest and
# inning, so here each row is one swing
# response is bat speed compared to the batter's own season average, so the
# model compares each swing to that batter's normal

# pull swing data in (only seasons with bat tracking)
swing_file <- "data/processed/swing_model.rds"

summarise_swings <- function(f) {
  d <- readRDS(f)
  if (!"bat_speed" %in% names(d) || all(is.na(d$bat_speed))) return(NULL)
  if (!"batter_days_since_prev_game" %in% names(d)) d$batter_days_since_prev_game <- NA_real_
  
  starters <- d |>
    arrange(game_pk, inning_topbot, at_bat_number, pitch_number) |>
    distinct(game_pk, inning_topbot, .keep_all=TRUE) |>
    select(game_pk, inning_topbot, starter=pitcher)
  
  d |>
    left_join(starters, by=c("game_pk", "inning_topbot")) |>
    group_by(game_pk, batter) |>
    mutate(pa_number = dense_rank(at_bat_number)) |>
    ungroup() |>
    filter(!is.na(bat_speed), bat_speed >= 50) |>
    transmute(game_year = as.integer(game_year),
              game_date = as.Date(game_date),
              batter,
              bat_speed,
              launch_speed = if_else(as.character(type) == "X", launch_speed, NA_real_),
              batting_context = if_else(inning_topbot == "Top", "Away", "Home"),
              facing = if_else(pitcher == starter, "Starter", "Reliever"),
              pa_number,
              two_strikes = strikes == 2,
              in_zone = as.integer(zone) %in% 1:9,
              rest_days = batter_days_since_prev_game)
}

if (file.exists(swing_file)) {
  swing_raw <- readRDS(swing_file)
} else {
  processed_files <- sort(list.files("data/processed",
                                     pattern="^statcast_clean_202[1-5]\\.rds$",
                                     full.names=TRUE))
  swing_raw <- map(processed_files, summarise_swings) |> compact() |> bind_rows()
  saveRDS(swing_raw, swing_file)
}

# bat speed under 50 mph is mostly bunts and checked swings (dropped above)
# keep batter-seasons with 200+ swings and rest of 10 days or less
# rest reference level is 1 day (normal schedule)
# march grouped with april, october grouped with september
swings <- swing_raw |>
  filter(!is.na(rest_days), rest_days <= 10) |>
  group_by(batter, game_year) |>
  filter(n() >= 200) |>
  mutate(bat_speed_dev = bat_speed - mean(bat_speed)) |>
  ungroup() |>
  mutate(rest = case_when(rest_days == 0 ~ "0",
                          rest_days == 1 ~ "1",
                          rest_days == 2 ~ "2",
                          TRUE ~ "3+"),
         rest = factor(rest, levels=c("1", "0", "2", "3+")),
         pa_number = factor(pmin(pa_number, 5), levels=1:5,
                            labels=c("1", "2", "3", "4", "5+")),
         facing = factor(facing, levels=c("Starter", "Reliever")),
         batting_context = factor(batting_context, levels=c("Away", "Home")),
         month = factor(month.abb[pmin(pmax(lubridate::month(game_date), 4), 9)],
                        levels=month.abb[4:9]))

#view swings 
swings

#explore output 
ggplot(swings, aes(x=bat_speed_dev)) +
  geom_histogram(binwidth=0.5) +
  labs(x="Bat Speed vs. Batter Average (mph)") +
  theme_minimal()

# candidate models 
# g1 controls for the swing situation (two strikes, pitch location)
# g2 adds fatigue, g3 adds game environment
g0 <- bat_speed_dev ~ 1
g1 <- bat_speed_dev ~ two_strikes + in_zone
g2 <- bat_speed_dev ~ two_strikes + in_zone + rest + pa_number
g3 <- bat_speed_dev ~ two_strikes + in_zone + rest + pa_number +
  facing + batting_context + month

# partition batters (not rows)
set.seed(4)
swing_ids <- tibble(batter=unique(swings$batter))

swing_part <- resample_partition(swing_ids,
                                 p=c(train=0.6,
                                     valid=0.2,
                                     test=0.2))

swings_part <- list(
  train = swings |> semi_join(as.data.frame(swing_part$train), by="batter"),
  valid = swings |> semi_join(as.data.frame(swing_part$valid), by="batter"),
  test = swings |> semi_join(as.data.frame(swing_part$test), by="batter"))

map_int(swings_part, nrow)

# Training
fit_s0 <- lm(g0, data=swings_part$train)
fit_s1 <- lm(g1, data=swings_part$train)
fit_s2 <- lm(g2, data=swings_part$train)
fit_s3 <- lm(g3, data=swings_part$train)

# Validation
rmse(fit_s0, swings_part$valid) # intercept only
rmse(fit_s1, swings_part$valid) # swing situation
rmse(fit_s2, swings_part$valid) # + fatigue
rmse(fit_s3, swings_part$valid) # + game environment

# final swing model
# r-squared will be small since most swing-to-swing variation is noise
# we care about the size and direction of the fatigue coefficients
swings_train <- bind_rows(swings_part$train, swings_part$valid)
fit_swing <- lm(g3, data=swings_train)

rmse(fit_swing, swings_part$test)
mae(fit_swing, swings_part$test)

summary(fit_swing)

tidy(fit_swing, conf.int=TRUE)

# coefficient plot
# each point is the change in bat speed (mph) compared to the reference level
# (1 day rest, 1st PA, starter, away, april), holding the rest constant
tidy(fit_swing, conf.int=TRUE) |>
  filter(term != "(Intercept)") |>
  ggplot(aes(x=estimate, y=reorder(term, estimate))) +
  geom_vline(xintercept=0, color="red") +
  geom_pointrange(aes(xmin=conf.low, xmax=conf.high)) +
  labs(x="Change in Bat Speed (mph)", y=NULL) +
  theme_minimal()

# MODEL DIAGNOSTICS
# random sample of swings for plotting
set.seed(5)
swing_sample <- swings_train |>
  slice_sample(n=20000) |>
  add_predictions(fit_swing) |>
  add_residuals(fit_swing, "resid")

# Residuals versus fitted values
ggplot(swing_sample, aes(x=pred, y=resid)) +
  geom_point(alpha=0.1) +
  geom_hline(yintercept=0, color="red") +
  labs(x="Predicted Bat Speed Difference (mph)", y="Residuals") +
  theme_minimal()

# Normality of residuals
ggplot(swing_sample, aes(sample=resid)) +
  geom_qq() +
  geom_qq_line(color="red") +
  theme_minimal()

ggplot(swing_sample, aes(x=resid)) +
  geom_histogram(bins=60) +
  labs(x="Residuals") +
  theme_minimal()

# same predictors on balls in play, with exit velocity compared to the batter's own season average
contact <- swings |>
  filter(!is.na(launch_speed)) |>
  group_by(batter, game_year) |>
  mutate(ev_dev = launch_speed - mean(launch_speed)) |>
  ungroup()

fit_ev <- lm(update(g3, ev_dev ~ .), data=contact)

tidy(fit_ev, conf.int=TRUE)

# residual boxplot by sitauation 
swing_sample |>
  mutate(situation = paste(if_else(two_strikes, "2 strikes", "0-1 strikes"),
                           if_else(in_zone, "in zone", "out of zone"), sep=", ")) |>
  ggplot(aes(x=situation, y=resid)) +
  geom_boxplot() +
  geom_hline(yintercept=0, color="red") +
  labs(x=NULL, y="Residuals") +
  theme_minimal()

#big takeaway:

fit_no_home <- lm(woba ~ season + avg_exit_velo + avg_launch_angle + hard_hit + barrel +
                    chase + zone_swing + whiff, data=batters)

# center wOBA on the overall average so both plots are in the same units
home_compare <- batters |>
  add_residuals(fit_no_home, "resid") |>
  mutate(woba_centered = woba - mean(woba))

# shared y-axis range for both plots
y_lims <- range(c(home_compare$woba_centered, home_compare$resid))

# before -> wOBA by home and away
ggplot(home_compare, aes(x=batting_context, y=woba_centered)) +
  geom_boxplot() +
  coord_cartesian(ylim=y_lims) +
  labs(title="wOBA: Home vs. Away", x="Batting", y="wOBA vs. Average") +
  theme_minimal()

# after -> residuals once contact quality and swing decisions are accounted for
ggplot(home_compare, aes(x=batting_context, y=resid)) +
  geom_boxplot() +
  coord_cartesian(ylim=y_lims) +
  labs(title="Residuals After Accounting for Contact and Swing Decisions",
       x="Batting", y="wOBA vs. Expected") +
  theme_minimal()

# print results
bind_rows(
  glance(fit_final) |>
    mutate(model = "Season wOBA",
           cv_rmse = do_batter_cv(f_step),
           test_rmse = rmse(fit_final, batters_part$test),
           test_mae = mae(fit_final, batters_part$test),
           baseline_rmse = rmse(fit_t0, batters_part$test)),
  glance(fit_swing) |>
    mutate(model = "Swing bat speed",
           cv_rmse = NA_real_,
           test_rmse = rmse(fit_swing, swings_part$test),
           test_mae = mae(fit_swing, swings_part$test),
           baseline_rmse = rmse(fit_s0, swings_part$test))) |>
  select(model, r.squared, adj.r.squared, AIC, BIC,
         cv_rmse, test_rmse, test_mae, baseline_rmse) |>
  print(width=Inf)