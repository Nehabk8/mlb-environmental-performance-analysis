# Script: batter_modeling.R

# load libraries 
library(tidyverse)
library(modelr)
library(broom)

dir.create("outputs", showWarnings=FALSE)

save_plot <- function(name, width=8, height=5) {
  ggsave(file.path("outputs", paste0(name, ".png")), plot=last_plot(),
         width=width, height=height, dpi=300, bg="white")}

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
  labs(title="Distribution of wOBA", x="wOBA") +
  theme_minimal()
save_plot("woba_distribution")

# wOBA by season
ggplot(batters, aes(x=season, y=woba)) +
  geom_boxplot() +
  labs(title="wOBA by Season", x="Season", y="wOBA") +
  theme_minimal()
save_plot("woba_by_season")

# check relationships 
ggplot(batters, aes(x=avg_exit_velo, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(title="wOBA and Average Exit Velocity", x="Average Exit Velocity (mph)", y="wOBA") +
  theme_minimal()
save_plot("woba_exit_velo")

ggplot(batters, aes(x=avg_launch_angle, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(title="wOBA and Average Launch Angle", x="Average Launch Angle (deg)", y="wOBA") +
  theme_minimal()
save_plot("woba_launch_angle")

ggplot(batters, aes(x=barrel, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(title="wOBA and Barrel Rate", x="Barrel Rate", y="wOBA") +
  theme_minimal()
save_plot("woba_barrel")

ggplot(batters, aes(x=chase, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(title="wOBA and Chase Rate", x="Chase Rate", y="wOBA") +
  theme_minimal()
save_plot("woba_chase")

ggplot(batters, aes(x=reliever_share, y=woba)) +
  geom_point(alpha=0.2) +
  geom_smooth() +
  geom_smooth(method="lm", color="red") +
  labs(title="wOBA and Share of PAs Against Relievers", x="Share of PAs Against Relievers", y="wOBA") +
  theme_minimal()
save_plot("woba_reliever_share")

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
  select(model, r.squared, adj.r.squared, AIC, BIC) |>
  print() |>
  write_csv("outputs/woba_model_comparison.csv")

bind_rows(tidy(fit3), tidy(fit4)) |>
  filter(term == "batting_contextHome") |>
  mutate(model = c("+ contact", "+ contact + swing decisions"))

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
  labs(title="Stepwise Model Selection", x="Variable Added") +
  theme_minimal() +
  theme(axis.text.x=element_text(angle=45, hjust=1))
save_plot("stepwise_selection")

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
write_csv(tidy(fit_final, conf.int=TRUE), "outputs/woba_coefficients.csv")

# The batting_contextHome row is the estimated difference in wOBA between home
# and away, holding the other variables in the model constant.

# Plotting the predictions
batters_part$test |>
  add_predictions(fit_final) |>
  ggplot(aes(x=pred, y=woba)) +
  geom_point(alpha=0.3) +
  geom_abline(color="red") +
  labs(title="Predicted vs. Observed wOBA", x="Predicted wOBA", y="Observed wOBA") +
  theme_minimal()
save_plot("woba_predicted_vs_observed")

# MODEL DIAGNOSTICS
# Residuals versus fitted values
batters_train |>
  add_predictions(fit_final) |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=pred, y=resid)) +
  geom_point(alpha=0.2) +
  geom_hline(yintercept=0, color="red") +
  labs(title="Residuals vs. Predicted wOBA", x="Predicted wOBA", y="Residuals") +
  theme_minimal()
save_plot("woba_resid_vs_fitted")

# Residuals versus plate appearances
# Rows with fewer plate appearances should have noisier wOBA, so we expect the
# residuals to spread out on the left.
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=pa, y=resid)) +
  geom_point(alpha=0.2) +
  geom_hline(yintercept=0, color="red") +
  labs(title="Residuals vs. Plate Appearances", x="Plate Appearances", y="Residuals") +
  theme_minimal()
save_plot("woba_resid_vs_pa")

# Normality of residuals
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(sample=resid)) +
  geom_qq() +
  geom_qq_line(color="red") +
  labs(title="Normal Q-Q Plot of Residuals") +
  theme_minimal()
save_plot("woba_qq")

batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=resid)) +
  geom_histogram(bins=60) +
  labs(title="Distribution of Residuals", x="Residuals") +
  theme_minimal()
save_plot("woba_resid_hist")

# Residuals and candidate predictors
batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=season, y=resid)) +
  geom_boxplot() +
  labs(title="Residuals by Season", x="Season", y="Residuals") +
  theme_minimal()
save_plot("woba_resid_by_season")

batters_train |>
  add_residuals(fit_final, "resid") |>
  ggplot(aes(x=batting_context, y=resid)) +
  geom_boxplot() +
  labs(title="Residuals by Home and Away", x="Batting", y="Residuals") +
  theme_minimal()
save_plot("woba_resid_by_home_away")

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
  labs(title="wOBA by Home and Away", x="Batting", y="wOBA vs. Average") +
  theme_minimal()
save_plot("home_away_before")

# after -> residuals once contact quality and swing decisions are accounted for
ggplot(home_compare, aes(x=batting_context, y=resid)) +
  geom_boxplot() +
  coord_cartesian(ylim=y_lims) +
  labs(title="Residuals After Accounting for Contact and Swing Decisions",
       x="Batting", y="wOBA vs. Expected") +
  theme_minimal()
save_plot("home_away_after")

# swing decisions: home vs away
batters |>
  select(batting_context, chase, zone_swing, whiff) |>
  pivot_longer(c(chase, zone_swing, whiff), names_to="metric", values_to="rate") |>
  mutate(metric = recode(metric, chase="Chase Rate", zone_swing="Zone Swing Rate",
                         whiff="Whiff Rate")) |>
  ggplot(aes(x=batting_context, y=rate, fill=batting_context)) +
  geom_boxplot() +
  facet_wrap(~ metric, scales="free_y") +
  scale_fill_manual(values=c(Home="#1B6CA8", Away="#D1495B")) +
  scale_y_continuous(labels=scales::label_percent()) +
  labs(title="Swing Decisions by Home and Away", x=NULL, y="Rate", fill="Batting") +
  theme_minimal()
save_plot("swing_decisions_home_away", width=9)

# does the same batted ball travel farther in some parks / months?
# controls for how the ball was hit (exit velo, launch angle), then adds ballpark and month

# pull batted-ball data in (fly balls and line drives, 10-50 deg launch angle)
bb_file <- "data/processed/batted_ball_model.rds"

summarise_batted_balls <- function(f) {
  readRDS(f) |>
    filter(as.character(type) == "X", bb_type %in% c("fly_ball", "line_drive")) |>
    transmute(game_year = as.integer(game_year),
              game_date = as.Date(game_date),
              home_team = as.character(home_team),
              launch_speed, launch_angle, hit_distance_sc) |>
    filter(!is.na(launch_speed), !is.na(launch_angle), !is.na(hit_distance_sc),
           between(launch_angle, 10, 50))
}

if (file.exists(bb_file)) {
  bb_raw <- readRDS(bb_file)
} else {
  processed_files <- sort(list.files("data/processed",
                                     pattern="^statcast_clean_202[1-5]\\.rds$",
                                     full.names=TRUE))
  bb_raw <- map_dfr(processed_files, summarise_batted_balls)
  saveRDS(bb_raw, bb_file)
}

# march grouped with april, october grouped with september
# OAK (Oakland) and ATH (Sacramento, 2025) are different parks, so kept separate
batted_balls <- bb_raw |>
  mutate(season = as.character(game_year),
         home_team = factor(home_team),
         month = factor(month.abb[pmin(pmax(lubridate::month(game_date), 4), 9)],
                        levels=month.abb[4:9]))

#view batted balls
batted_balls

# candidate models
# launch angle is curved (distance peaks around 25-30 deg), so it gets a polynomial
h0 <- hit_distance_sc ~ 1
h1 <- hit_distance_sc ~ launch_speed + poly(launch_angle, 3)
h2 <- hit_distance_sc ~ launch_speed + poly(launch_angle, 3) + season
h3 <- hit_distance_sc ~ launch_speed + poly(launch_angle, 3) + season + home_team
h4 <- hit_distance_sc ~ launch_speed + poly(launch_angle, 3) + season + home_team + month

# partition
set.seed(6)
bb_part <- resample_partition(batted_balls,
                              p=c(train=0.6,
                                  valid=0.2,
                                  test=0.2))

# Training
fit_h0 <- lm(h0, data=bb_part$train)
fit_h1 <- lm(h1, data=bb_part$train)
fit_h2 <- lm(h2, data=bb_part$train)
fit_h3 <- lm(h3, data=bb_part$train)
fit_h4 <- lm(h4, data=bb_part$train)

# Validation
rmse(fit_h0, bb_part$valid) # intercept only
rmse(fit_h1, bb_part$valid) # how the ball was hit
rmse(fit_h2, bb_part$valid) # + season
rmse(fit_h3, bb_part$valid) # + ballpark
rmse(fit_h4, bb_part$valid) # + month

# final carry model
bb_train <- bind_rows(as.data.frame(bb_part$train), as.data.frame(bb_part$valid))
fit_carry <- lm(h4, data=bb_train)

rmse(fit_carry, bb_part$test)
mae(fit_carry, bb_part$test)

summary(fit_carry)                  
tidy(fit_carry, conf.int=TRUE)
write_csv(tidy(fit_carry, conf.int=TRUE), "outputs/carry_coefficients.csv")

# ballpark effects -> extra feet compared to the average park, same exit velo and launch angle
park_effects <- tidy(fit_carry) |>
  filter(str_detect(term, "^home_team")) |>
  transmute(park = str_remove(term, "home_team"), estimate) |>
  add_row(park = levels(batted_balls$home_team)[1], estimate = 0) |>
  mutate(estimate = estimate - mean(estimate))

ggplot(park_effects, aes(x=reorder(park, estimate), y=estimate)) +
  geom_col() +
  coord_flip() +
  labs(title="Ball Carry by Ballpark", x="Ballpark",
       y="Extra Distance vs. Average Park (ft)") +
  theme_minimal()
save_plot("carry_by_park", height=9)

# month effects -> extra feet compared to april
tidy(fit_carry, conf.int=TRUE) |>
  filter(str_detect(term, "^month")) |>
  mutate(month = factor(str_remove(term, "month"), levels=month.abb[5:9])) |>
  ggplot(aes(x=month, y=estimate)) +
  geom_col() +
  labs(title="Ball Carry by Month", x="Month",
       y="Extra Distance vs. April (ft)") +
  theme_minimal()
save_plot("carry_by_month")

# residuals versus fitted
set.seed(7)
bb_train |>
  slice_sample(n=20000) |>
  add_predictions(fit_carry) |>
  add_residuals(fit_carry, "resid") |>
  ggplot(aes(x=pred, y=resid)) +
  geom_point(alpha=0.1) +
  geom_hline(yintercept=0, color="red") +
  labs(title="Residuals vs. Predicted Distance", x="Predicted Distance (ft)", y="Residuals") +
  theme_minimal()
save_plot("carry_resid_vs_fitted")

# Strikeout rate by ballpark 

k_file <- "data/processed/pa_k_model.rds"

summarise_pas <- function(f) {
  readRDS(f) |>
    mutate(events = na_if(as.character(events), "")) |>
    filter(!is.na(events), !str_detect(events, non_pa_pattern)) |>
    transmute(game_year = as.integer(game_year),
              game_date = as.Date(game_date),
              home_team = as.character(home_team),
              batter, pitcher,
              is_k = as.integer(events %in% c("strikeout", "strikeout_double_play")))
}

if (file.exists(k_file)) {
  k_raw <- readRDS(k_file)
} else {
  processed_files <- sort(list.files("data/processed",
                                     pattern="^statcast_clean_202[1-5]\\.rds$",
                                     full.names=TRUE))
  k_raw <- map_dfr(processed_files, summarise_pas)
  saveRDS(k_raw, k_file)
}

# batter and pitcher season k rates, leaving out the current pa
# keep batters and pitchers with 100+ pas in the season
pas <- k_raw |>
  group_by(batter, game_year) |>
  mutate(batter_k = (sum(is_k) - is_k) / (n() - 1), batter_pa = n()) |>
  group_by(pitcher, game_year) |>
  mutate(pitcher_k = (sum(is_k) - is_k) / (n() - 1), pitcher_pa = n()) |>
  ungroup() |>
  filter(batter_pa >= 100, pitcher_pa >= 100) |>
  mutate(season = as.character(game_year),
         home_team = factor(home_team),
         month = factor(month.abb[pmin(pmax(lubridate::month(game_date), 4), 9)],
                        levels=month.abb[4:9]))

#view pas
pas

# candidate models
k0 <- is_k ~ 1
k1 <- is_k ~ batter_k + pitcher_k
k2 <- is_k ~ batter_k + pitcher_k + season
k3 <- is_k ~ batter_k + pitcher_k + season + home_team
k4 <- is_k ~ batter_k + pitcher_k + season + home_team + month

# partition
set.seed(8)
k_part <- resample_partition(pas, p=c(train=0.6, valid=0.2, test=0.2))

# Training
fit_k0 <- lm(k0, data=k_part$train)
fit_k1 <- lm(k1, data=k_part$train)
fit_k2 <- lm(k2, data=k_part$train)
fit_k3 <- lm(k3, data=k_part$train)
fit_k4 <- lm(k4, data=k_part$train)

# Validation
rmse(fit_k0, k_part$valid) # intercept only
rmse(fit_k1, k_part$valid) # batter and pitcher skill
rmse(fit_k2, k_part$valid) # + season
rmse(fit_k3, k_part$valid) # + ballpark
rmse(fit_k4, k_part$valid) # + month

# final strikeout model
k_train <- bind_rows(as.data.frame(k_part$train), as.data.frame(k_part$valid))
fit_k <- lm(k4, data=k_train)

summary(fit_k)
tidy(fit_k, conf.int=TRUE)
write_csv(tidy(fit_k, conf.int=TRUE), "outputs/k_coefficients.csv")

# ballpark effects -> strikeout percentage points vs the average park
k_park <- tidy(fit_k) |>
  filter(str_detect(term, "^home_team")) |>
  transmute(park = str_remove(term, "home_team"), estimate) |>
  add_row(park = levels(pas$home_team)[1], estimate = 0) |>
  mutate(estimate = (estimate - mean(estimate)) * 100)

ggplot(k_park, aes(x=reorder(park, estimate), y=estimate)) +
  geom_col() +
  coord_flip() +
  labs(title="Strikeout Rate by Ballpark", x="Ballpark",
       y="Strikeout Rate vs. Average Park (percentage points)") +
  theme_minimal()
save_plot("k_by_park", height=9)

# strikeout model diagnostics
k_test <- as.data.frame(k_part$test) |>
  add_predictions(fit_k)

k_test |>
  mutate(pred_bin = ntile(pred, 20)) |>
  group_by(pred_bin) |>
  summarise(pred = mean(pred), observed = mean(is_k)) |>
  ggplot(aes(x=pred, y=observed)) +
  geom_point() +
  geom_abline(color="red") +
  labs(title="Predicted vs. Observed Strikeout Rate",
       x="Predicted Strikeout Rate", y="Observed Strikeout Rate") +
  theme_minimal()
save_plot("k_predicted_vs_observed")

k_resid <- k_train |>
  add_residuals(fit_k, "resid")

k_resid |>
  mutate(bin = ntile(batter_k, 20)) |>
  group_by(bin) |>
  summarise(batter_k = mean(batter_k), resid = mean(resid)) |>
  ggplot(aes(x=batter_k, y=resid)) +
  geom_point() +
  geom_hline(yintercept=0, color="red") +
  labs(title="Average Residual by Batter Strikeout Rate",
       x="Batter Strikeout Rate", y="Average Residual") +
  theme_minimal()
save_plot("k_resid_by_batter_k")

k_resid |>
  mutate(bin = ntile(pitcher_k, 20)) |>
  group_by(bin) |>
  summarise(pitcher_k = mean(pitcher_k), resid = mean(resid)) |>
  ggplot(aes(x=pitcher_k, y=resid)) +
  geom_point() +
  geom_hline(yintercept=0, color="red") +
  labs(title="Average Residual by Pitcher Strikeout Rate",
       x="Pitcher Strikeout Rate", y="Average Residual") +
  theme_minimal()
save_plot("k_resid_by_pitcher_k")

# print results
bind_rows(
  glance(fit_final) |>
    mutate(model = "Season wOBA (home/away)",
           test_rmse = rmse(fit_final, batters_part$test),
           test_mae = mae(fit_final, batters_part$test),
           baseline_rmse = rmse(fit_t0, batters_part$test)),
  glance(fit_carry) |>
    mutate(model = "Ball carry (ballpark, month)",
           test_rmse = rmse(fit_carry, bb_part$test),
           test_mae = mae(fit_carry, bb_part$test),
           baseline_rmse = rmse(fit_h0, bb_part$test)),
  glance(fit_k) |>
    mutate(model = "Strikeouts (ballpark, month)",
           test_rmse = rmse(fit_k, k_part$test),
           test_mae = mae(fit_k, k_part$test),
           baseline_rmse = rmse(fit_k0, k_part$test))) |>
  select(model, r.squared, adj.r.squared, test_rmse, test_mae, baseline_rmse) |>
  print(width=Inf) |>
  write_csv("outputs/model_summary.csv")

# grabbing AUC values for report
k_test |>
  summarise(brier = mean((is_k - pred)^2),
            baseline_brier = mean((is_k - mean(k_train$is_k))^2),
            auc = (mean(rank(pred)[is_k == 1]) - (sum(is_k) + 1) / 2) / sum(is_k == 0))