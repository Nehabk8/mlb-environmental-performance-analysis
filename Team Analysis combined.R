install.packages(c("baseballr", "tidyverse", "lubridate", "pROC"))

library(baseballr)
library(tidyverse)
library(lubridate)
library(pROC)
library(ggplot2)

# Retrieve all five seasons
schedule_2021<-mlb_schedule(season = 2021)
schedule_2022<-mlb_schedule(season = 2022)
schedule_2023<-mlb_schedule(season = 2023)
schedule_2024<-mlb_schedule(season = 2024)
schedule_2025<-mlb_schedule(season = 2025)

# Combine into one dataset
schedule_raw <- bind_rows(schedule_2021,schedule_2022,schedule_2023,schedule_2024,schedule_2025)

#filter out spring training, post season, cancelled games

games <- schedule_raw %>% filter(game_type == "R", status_abstract_game_state == "Final") %>% transmute(
    game_pk,date = as.Date(official_date), season = as.integer(season), 
    month = lubridate::month(official_date),
    home_team = teams_home_team_name, away_team = teams_away_team_name,
    home_score = teams_home_score, away_score = teams_away_score,
    home_win = as.integer(teams_home_is_winner), away_win = as.integer(teams_away_is_winner),
    venue_id, venue = venue_name, day_night, series_game_number )%>% filter(!is.na(home_score),
    !is.na(away_score), !is.na(home_win),!is.na(away_win)) %>% distinct(game_pk, .keep_all = TRUE)

#some stadiums were renamed (Minute Maid Park -> Daikin Park, Guaranteed Rate Field -> Rate Field)
#use the most recent name for each venue_id so they are not treated as different parks
games %>% distinct(venue_id, venue) %>% group_by(venue_id) %>% filter(n() > 1)
venue_names <- games %>% group_by(venue_id) %>% slice_max(date, n = 1, with_ties = FALSE) %>%
  select(venue_id, venue_name = venue)
games <- games %>% left_join(venue_names, by = "venue_id") %>% mutate(venue = venue_name) %>%
  select(-venue_name)

#format so its two row per game so each row is one observation for either home or away
home_games <- games %>% transmute(game_pk, date, season, month,
    team = home_team, opponent = away_team,
    is_home = 1, runs_scored = home_score,
    runs_allowed = away_score, win = home_win, venue,day_night, series_game_number)

away_games <- games %>% transmute(game_pk, date,season, month,
    team = away_team, opponent = home_team,
    is_home = 0, runs_scored = away_score,
    runs_allowed = home_score, win = away_win, venue,day_night, series_game_number)

# Combine both datasets
team_games <- bind_rows(home_games, away_games) %>% arrange(date, game_pk, team)


#historic data prior to game 
team_games <- team_games %>% group_by(team) %>% arrange(date, game_pk, .by_group = TRUE) %>% mutate(
    games_played_prior = row_number() - 1, 
    team_win_pct_prior = lag(cummean(win)), 
    team_runs_avg_prior = lag(cummean(runs_scored)), 
    team_runs_allowed_avg_prior = lag(cummean(runs_allowed))) %>% ungroup()

team_games <- team_games %>%
  mutate(day_night = factor(day_night),
    venue = factor(venue), is_home = factor(is_home),
    month = factor(month, levels = 1:12, labels = month.abb))

#opponent priors stats
opponent_stats <- team_games %>%  select(game_pk,team, opp_win_pct_prior = team_win_pct_prior,
    opp_runs_avg_prior = team_runs_avg_prior, opp_runs_allowed_avg_prior = team_runs_allowed_avg_prior)

team_games <- team_games %>%  left_join(opponent_stats, by = c("game_pk", "opponent" = "team"), 
                                        relationship = "many-to-one")


model_data <- team_games %>% drop_na(team_win_pct_prior, opp_win_pct_prior,
    team_runs_avg_prior, team_runs_allowed_avg_prior, opp_runs_avg_prior)
train_data <- model_data %>%  filter(season <= 2024)
test_data <- model_data %>% filter(season == 2025)


#historic win pct impact winning?
team_win_analysis <- team_games %>% filter(!is.na(team_win_pct_prior)) %>%
  mutate(win_pct_group = ntile(team_win_pct_prior, 10)) %>%
  group_by(win_pct_group) %>%summarise(avg_win_pct = mean(team_win_pct_prior),
    actual_win_rate = mean(win), n = n(),.groups = "drop")

win_plot<-ggplot(team_win_analysis, aes(x = avg_win_pct, y = actual_win_rate)) +
  geom_point(size = 3) +geom_line() + geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(title = "Historical Team Performance vs. Game Outcomes",
    x = "Average Historical Winning Percentage", y = "Actual Win Rate") +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) 
win_plot


#opponent historic win impact winning?
opp_win_analysis <- team_games %>% filter(!is.na(opp_win_pct_prior)) %>%
  mutate(opp_win_pct_group = ntile(opp_win_pct_prior, 10)) %>%
  group_by(opp_win_pct_group) %>%summarise(avg_opp_win_pct = mean(opp_win_pct_prior),
    actual_win_rate = mean(win),n = n(),.groups = "drop")

opp_win_plot<-ggplot(opp_win_analysis, aes(x = avg_opp_win_pct, y = actual_win_rate)) +
  geom_point(size = 3) +geom_line() + geom_abline(intercept = 1, slope = -1, linetype = "dashed")+ 
  labs(title = "Opponent Historical Performance vs. Game Outcomes",
    x = "Opponent Historical Winning Percentage", y = "Actual Win Rate") +
  scale_x_continuous(labels = scales::percent) +  scale_y_continuous(labels = scales::percent)
opp_win_plot


#does time of year/month matter?
monthly_analysis <- games %>% 
  mutate(month = lubridate::month(date, label = TRUE, abbr = TRUE)) %>%
  group_by(month) %>% summarise(total_games = n(), home_wins = sum(home_win, na.rm = TRUE),
    home_win_rate = mean(home_win, na.rm = TRUE), .groups = "drop")
monthly_analysis

month_plot<-ggplot(monthly_analysis, aes(x = month, y = home_win_rate)) +
  geom_col() + geom_hline(yintercept = 0.5, linetype = "dashed") +
  scale_y_continuous(labels = scales::percent) +  labs(title = "Home Team Win Rate by Month",
    x = "Month",y = "Home Team Win Rate")
month_plot

#by venue
venue_month_analysis <- games %>% 
  mutate(month = lubridate::month(date, label = TRUE, abbr = TRUE)) %>%
  group_by(venue, month) %>% 
  summarise(total_games = n(), home_win_rate = mean(home_win, na.rm = TRUE),
    .groups = "drop") %>% filter(total_games >= 10)

venue_month_plot<-ggplot(venue_month_analysis,aes(x = month, y = home_win_rate, group = venue)) +
  geom_line() + geom_point() +facet_wrap(~ venue) + scale_y_continuous(labels = scales::percent) +
  labs( title = "Home Team Win Rate by Venue and Month",
    x = "Month",y = "Home Win Rate")
venue_month_plot

games <- games %>%
  mutate(weather_region = case_when(
      home_team %in% c(
        "Boston Red Sox", "New York Yankees",
        "New York Mets", "Toronto Blue Jays",
        "Baltimore Orioles", "Philadelphia Phillies",
        "Washington Nationals", "Pittsburgh Pirates",
        "Cleveland Guardians", "Cleveland Indians","Detroit Tigers",
        "Chicago Cubs", "Chicago White Sox",
        "Milwaukee Brewers", "Minnesota Twins"
      ) ~ "Northeast & Great Lakes",
      
      home_team %in% c(
        "Cincinnati Reds", "St. Louis Cardinals",
        "Kansas City Royals", "Colorado Rockies"
      ) ~ "Central & Mountain",
      
      home_team %in% c(
        "Atlanta Braves", "Houston Astros",
        "Texas Rangers", "Miami Marlins",
        "Tampa Bay Rays"
      ) ~ "South",
      
      home_team %in% c(
        "Seattle Mariners", "San Francisco Giants",
        "Athletics", "Los Angeles Dodgers",
        "Los Angeles Angels", "San Diego Padres",
        "Arizona Diamondbacks", "Oakland Athletics", "Athletics"
      ) ~ "West & Pacific",
      
      TRUE ~ NA_character_
    )
  )

region_month_analysis <- games %>%
  mutate(    month = lubridate::month(date, label = TRUE, abbr = TRUE)) %>% 
  group_by(weather_region, month) %>%
  summarise( total_games = n(), home_win_rate = mean(home_win, na.rm = TRUE),
    .groups = "drop")

region_month_plot<-ggplot(region_month_analysis, 
                          aes(x = month, y = home_win_rate, group = 1)) +
  geom_line() + geom_point(size = 2) + geom_hline(yintercept = 0.5, linetype = "dashed") +
  facet_wrap(~ weather_region, ncol = 2) +  scale_y_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate by Month and Weather Region",
    x = "Month",y = "Home Win Rate" ) 
region_month_plot


#NOTE: venue, day_night (and month) are the same for both rows of a game and one row is always
#a win, so the team win rate for any venue or day/night is always 50%.
#these variables only matter through the home team -> use home_win from games for EDA


#does home field advantage exist?
home_overall <- games %>% summarise(total_games = n(), home_wins = sum(home_win),
                                    home_win_rate = mean(home_win))
home_overall
binom.test(sum(games$home_win), nrow(games), p = 0.5)

home_season_analysis <- games %>% group_by(season) %>%
  summarise(total_games = n(), home_win_rate = mean(home_win, na.rm = TRUE), .groups = "drop") %>%
  mutate(se = sqrt(home_win_rate * (1 - home_win_rate) / total_games))
home_season_analysis

home_season_plot<-ggplot(home_season_analysis, aes(x = factor(season), y = home_win_rate)) +
  geom_col() + geom_errorbar(aes(ymin = home_win_rate - 1.96*se, ymax = home_win_rate + 1.96*se),
                             width = 0.2) + geom_hline(yintercept = 0.5, linetype = "dashed") +
  coord_cartesian(ylim = c(0.45, 0.6)) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate by Season", x = "Season", y = "Home Team Win Rate")
home_season_plot

#runs scored home vs away
home_away_runs <- team_games %>% group_by(is_home) %>%
  summarise(win_rate = mean(win), runs_scored = mean(runs_scored),
            runs_allowed = mean(runs_allowed), .groups = "drop")
home_away_runs


#does day vs night matter?
day_night_analysis <- games %>% filter(!is.na(day_night)) %>% group_by(day_night) %>%
  summarise(total_games = n(), home_wins = sum(home_win),
            home_win_rate = mean(home_win, na.rm = TRUE), runs_per_game = mean(home_score + away_score),
            .groups = "drop")
day_night_analysis
prop.test(day_night_analysis$home_wins, day_night_analysis$total_games)

day_night_season <- games %>% filter(!is.na(day_night)) %>% group_by(season, day_night) %>%
  summarise(total_games = n(), home_win_rate = mean(home_win, na.rm = TRUE), .groups = "drop")

day_night_plot<-ggplot(day_night_season, aes(x = factor(season), y = home_win_rate, fill = day_night)) +
  geom_col(position = "dodge") + geom_hline(yintercept = 0.5, linetype = "dashed") +
  coord_cartesian(ylim = c(0.45, 0.6)) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate: Day vs Night Games", x = "Season",
       y = "Home Team Win Rate", fill = "Game Time")
day_night_plot


#does venue matter?
venue_analysis <- games %>% group_by(venue) %>%
  summarise(total_games = n(), home_win_rate = mean(home_win, na.rm = TRUE),
            runs_per_game = mean(home_score + away_score), .groups = "drop") %>%
  arrange(desc(home_win_rate))
venue_analysis
#venues with few games = neutral sites (London, Tokyo, Field of Dreams...) or temporary parks
venue_analysis %>% filter(total_games < 100)

venue_main <- games %>% group_by(venue) %>% filter(n() >= 100) %>% ungroup()
chisq.test(table(venue_main$venue, venue_main$home_win))

venue_plot<-ggplot(venue_analysis %>% filter(total_games >= 100),
                   aes(x = home_win_rate, y = reorder(venue, home_win_rate))) +
  geom_col() + geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_vline(xintercept = mean(games$home_win), color = "blue") +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate by Venue (100+ games)",
       subtitle = "Blue line = league average", x = "Home Team Win Rate", y = "Venue")
venue_plot

venue_runs_plot<-ggplot(venue_analysis %>% filter(total_games >= 100),
                        aes(x = runs_per_game, y = reorder(venue, runs_per_game))) +
  geom_col() + geom_vline(xintercept = mean(games$home_score + games$away_score), linetype = "dashed") +
  labs(title = "Total Runs per Game by Venue (100+ games)", x = "Runs per Game", y = "Venue")
venue_runs_plot


#MODELS
#home_sign = +1 for home row, -1 for away row so both rows of a game get opposite adjustments
#venues with <100 games in 2021-2024 (neutral sites, new 2025 parks) grouped as "Other"
keep_venues <- games %>% filter(season <= 2024) %>% count(venue) %>% filter(n >= 100) %>% pull(venue)

model_data <- team_games %>% drop_na(team_win_pct_prior, opp_win_pct_prior,
                                     team_runs_avg_prior, team_runs_allowed_avg_prior, opp_runs_avg_prior,
                                     opp_runs_allowed_avg_prior, day_night) %>%
  mutate(home_sign = if_else(as.character(is_home) == "1", 1, -1), night = as.integer(day_night == "night"),
         venue_grp = factor(if_else(venue %in% keep_venues, venue, "Other")))
train_data <- model_data %>%  filter(season <= 2024)
test_data <- model_data %>% filter(season == 2025)

base_model <- glm(win ~ team_win_pct_prior + opp_win_pct_prior + team_runs_avg_prior +
                    team_runs_allowed_avg_prior + opp_runs_avg_prior + opp_runs_allowed_avg_prior,
                  data = train_data, family = binomial)
home_model <- update(base_model, . ~ . + home_sign)
day_night_model <- update(base_model, . ~ . + home_sign + home_sign:night)
venue_model <- update(base_model, . ~ . + home_sign:venue_grp)
all_model <- update(base_model, . ~ . + home_sign:venue_grp + home_sign:night)

summary(home_model)
summary(day_night_model)

#likelihood ratio tests
anova(base_model, home_model, test = "LRT")
anova(home_model, day_night_model, test = "LRT")
anova(home_model, venue_model, test = "LRT")

#evaluate on 2025
log_loss <- function(y, p) -mean(y * log(p) + (1 - y) * log(1 - p))
models <- list("Baseline" = base_model, "+ Home/Away" = home_model, "+ Day/Night" = day_night_model,
               "+ Venue" = venue_model, "+ All three" = all_model)

model_results <- imap_dfr(models, function(m, name) {
  p <- predict(m, test_data, type = "response")
  tibble(model = name, auc = as.numeric(auc(roc(test_data$win, p, quiet = TRUE))),
         log_loss = log_loss(test_data$win, p), brier = mean((p - test_data$win)^2),
         accuracy = mean((p >= 0.5) == test_data$win))
})
model_results

#is each model's AUC better than baseline?
base_roc <- roc(test_data$win, predict(base_model, test_data, type = "response"), quiet = TRUE)
roc.test(base_roc, roc(test_data$win, predict(home_model, test_data, type = "response"), quiet = TRUE))
roc.test(base_roc, roc(test_data$win, predict(venue_model, test_data, type = "response"), quiet = TRUE))

model_plot<-ggplot(model_results, aes(x = factor(model, levels = names(models)), y = auc)) +
  geom_col() + geom_text(aes(label = round(auc, 3)), vjust = -0.5) +
  coord_cartesian(ylim = c(0.55, 0.6)) +
  labs(title = "2025 Test AUC: Baseline vs Environmental Models", x = "Model", y = "AUC")
model_plot


##############BASELINE MODEL#########################

# Historical stats for the home team
home_history <- team_games %>%
  filter(as.character(is_home) == "1") %>%
  transmute(
    game_pk,
    home_win_pct_prior = team_win_pct_prior,
    home_runs_avg_prior = team_runs_avg_prior,
    home_runs_allowed_avg_prior = team_runs_allowed_avg_prior
  )

# Historical stats for the away team
away_history <- team_games %>%
  filter(as.character(is_home) == "0") %>%
  transmute(
    game_pk,
    away_win_pct_prior = team_win_pct_prior,
    away_runs_avg_prior = team_runs_avg_prior,
    away_runs_allowed_avg_prior = team_runs_allowed_avg_prior
  )

game_model_data <- games %>%
  left_join(home_history, by = "game_pk") %>%
  left_join(away_history, by = "game_pk") %>%
  drop_na(
    home_win_pct_prior,
    away_win_pct_prior,
    home_runs_avg_prior,
    home_runs_allowed_avg_prior,
    away_runs_avg_prior,
    away_runs_allowed_avg_prior
  )

train_games <- game_model_data %>%
  filter(season <= 2024)

test_games <- game_model_data %>%
  filter(season == 2025)

#Fit simple baseline using only the two historical win percentages.
simple_baseline <- glm(
  home_win ~ home_win_pct_prior + away_win_pct_prior,
  data = train_games,
  family = binomial
)

summary(simple_baseline)
#answers:How well can we predict whether the home team wins based solely on the historical winning percentages of the two teams?
'Predictor	Estimate	P-value	Interpretation
Home prior win %	+1.785	5.35e-12	Positive association with home wins
Away prior win %	-2.064	1.36e-15	Negative association with home wins
Intercept	+0.255	0.192	Not statistically significant

Both predictors are highly statistically significant.

This makes intuitive sense:
- A stronger home team is more likely to win.
- A stronger away team makes a home win less likely.'

#Now we add the four runs-related variables.
full_baseline <- glm(
  home_win ~
    home_win_pct_prior +
    away_win_pct_prior +
    home_runs_avg_prior +
    home_runs_allowed_avg_prior +
    away_runs_avg_prior +
    away_runs_allowed_avg_prior,
  data = train_games,
  family = binomial
)

summary(full_baseline)
#answers:Do historical offensive and defensive performance measures improve predictions beyond historical winning percentages alone?
'Predictor	Estimate	P-value	Interpretation
Home prior win %	-0.312	0.6336	Not significant
Away prior win %	-0.635	0.3246	Not significant
Home runs scored	+0.174	0.0211	Significant
Home runs allowed	-0.288	0.000157	Significant
Away runs scored	-0.122	0.0930	Not significant at 0.05
Away runs allowed	+0.203	0.00788	Significant

the prior win percentages are no longer individually significant once you account for scoring and defensive performance.
That doesnt mean historical winning percentage is useless. It suggests that some of the information it captures overlaps 
with the more detailed run statistics.'

# Compare model fit
anova(simple_baseline, full_baseline, test = "Chisq")

# Compare AIC
AIC(simple_baseline, full_baseline)
'P-value 0.0000237 the four additional run-related predictors collectively improve the models fit.use the full historical 
baseline as your primary baseline going forward.'


# Predictions on 2025
simple_pred <- predict(
  simple_baseline,
  newdata = test_games,
  type = "response"
)

full_pred <- predict(
  full_baseline,
  newdata = test_games,
  type = "response"
)

# Evaluation metrics
baseline_results <- tibble(
  model = c("Simple Baseline", "Full Historical Baseline"),
  
  AUC = c(
    as.numeric(auc(roc(test_games$home_win, simple_pred))),
    as.numeric(auc(roc(test_games$home_win, full_pred)))
  ),
  
  log_loss = c(
    -mean(test_games$home_win * log(pmax(simple_pred, 1e-15)) +
            (1-test_games$home_win) * log(pmax(1-simple_pred, 1e-15))),
    
    -mean(test_games$home_win * log(pmax(full_pred, 1e-15)) +
            (1-test_games$home_win) * log(pmax(1-full_pred, 1e-15)))
  ),
  
  Brier = c(
    mean((simple_pred - test_games$home_win)^2),
    mean((full_pred - test_games$home_win)^2)
  )
)

baseline_results

# Prepare data with all six historical variables and environmental variables
#Prepare the environmental modeling data
env_model_data <- game_model_data %>%
  drop_na(
    home_win_pct_prior,
    away_win_pct_prior,
    home_runs_avg_prior,
    home_runs_allowed_avg_prior,
    away_runs_avg_prior,
    away_runs_allowed_avg_prior,
    month,
    day_night,
    venue
  ) %>%
  mutate(
    month = factor(month, levels = 1:12, labels = month.abb),
    day_night = factor(stringr::str_to_lower(day_night))
  )

# Chronological split
train_env <- env_model_data %>% filter(season <= 2024)
test_env <- env_model_data %>% filter(season == 2025)

# Group venues with fewer than 100 training games
keep_venues <- train_env %>%
  count(venue) %>%
  filter(n >= 100) %>%
  pull(venue)

train_env <- train_env %>%
  mutate(
    venue_grp = factor(if_else(venue %in% keep_venues,
                               as.character(venue), "Other"))
  )

test_env <- test_env %>%
  mutate(
    venue_grp = factor(
      if_else(venue %in% keep_venues, as.character(venue), "Other"),
      levels = levels(train_env$venue_grp)
    )
  )
#Refit the full historical baseline
full_baseline_env <- glm(
  home_win ~
    home_win_pct_prior +
    away_win_pct_prior +
    home_runs_avg_prior +
    home_runs_allowed_avg_prior +
    away_runs_avg_prior +
    away_runs_allowed_avg_prior,
  data = train_env,
  family = binomial
)

#Add each environmental variable individually
# Add day/night
day_model <- update(
  full_baseline_env,
  . ~ . + day_night
)

# Add venue
venue_model <- update(
  full_baseline_env,
  . ~ . + venue_grp
)

# Add month
month_model <- update(
  full_baseline_env,
  . ~ . + month
)

# Add all environmental variables
combined_model <- update(
  full_baseline_env,
  . ~ . + day_night + venue_grp + month
)

#Compare model fit
anova(full_baseline_env, day_model, test = "Chisq")

anova(full_baseline_env, venue_model, test = "Chisq")

anova(full_baseline_env, month_model, test = "Chisq")

anova(full_baseline_env, combined_model, test = "Chisq")

#Evaluate all models on 2025
# Function to calculate evaluation metrics
evaluate_model <- function(model, data, model_name) {
  
  p <- predict(model, newdata = data, type = "response")
  
  tibble(
    model = model_name,
    AUC = as.numeric(auc(roc(data$home_win, p, quiet = TRUE))),
    log_loss = -mean(
      data$home_win * log(pmax(p, 1e-15)) +
        (1 - data$home_win) * log(pmax(1 - p, 1e-15))
    ),
    Brier = mean((p - data$home_win)^2),
    accuracy = mean((p >= 0.5) == data$home_win)
  )
}

# Compare models
environmental_results <- bind_rows(
  evaluate_model(full_baseline_env, test_env, "Full Baseline"),
  evaluate_model(day_model, test_env, "Baseline + Day/Night"),
  evaluate_model(venue_model, test_env, "Baseline + Venue"),
  evaluate_model(month_model, test_env, "Baseline + Month"),
  evaluate_model(combined_model, test_env, "Baseline + All Environmental")
)

environmental_results

#comparison graph
ggplot(environmental_results,
       aes(x = reorder(model, AUC), y = AUC)) +
  geom_col() +
  geom_text(aes(label = round(AUC, 3)), hjust = -0.2) +
  coord_flip() +
  labs(
    title = "Environmental Variables and MLB Game Prediction",
    x = NULL,
    y = "2025 Test AUC"
  ) +
  theme_minimal()

print(environmental_results, n = Inf, width = Inf)
'Model	AUC	Log loss	Brier	Accuracy
Full baseline	0.572	0.682	0.244	0.560
+ Day/night	0.573	0.682	0.244	0.563
+ Venue	0.572	0.682	0.244	0.553
+ Month	0.559	0.685	0.246	0.552
+ All environmental	0.562	0.685	0.246	0.552

interpretation:
- Day/night: Slight improvement across the metrics, but extremely small.
- Venue: No meaningful improvement. Accuracy actually decreases.
- Month: Makes predictions worse across all four metrics.
- All environmental variables: Worse than the historical baseline.

Comparison	P-value	Conclusion
Baseline vs. day/night	0.492	Not significant
Baseline vs. venue	0.000000465	Significant
Baseline vs. month	0.05357	Not significant at 0.05
Baseline vs. all environmental	0.000000167	Significant

current results suggest:
- Historical performance provides the strongest predictive foundation.
- Venue has a statistically significant relationship with outcomes in the training data, but doesnt improve out-of-sample predictions.
- Day/night and month provide little or no additional predictive value.
- Combining environmental variables does not improve prediction of 2025 outcomes.'

null_model <- glm(
  home_win ~ 1,
  data = train_games,
  family = binomial
)

'Historical team performance provided a baseline for predicting MLB game outcomes, but adding environmental and game-context variables 
did not meaningfully improve out-of-sample predictive performance. Although venue and combined environmental models showed statistically 
significant improvements in training fit, these improvements did not translate to the 2025 test set. This suggests that the additional variables 
provided limited generalizable predictive information beyond historical team performance.'

#homefield advantage
# Overall home-field advantage
#Null: Home teams do not have a winning advantage.
#Alternative: Home teams win more than 50% of games.
# Overall home-field advantage
home_overall <- games %>%
  summarise(
    total_games = n(),
    home_wins = sum(home_win),
    home_win_rate = mean(home_win)
  )

home_overall

# Test whether home teams win more than 50%

binom.test(
  sum(games$home_win),
  nrow(games),
  p = 0.5,
  alternative = "greater"
)


'An exact binomial test was conducted to determine whether MLB home teams win more than 50% of games. Across 12,148 regular-season 
games from 2021–2025, home teams won 6,455 games, representing a 53.14% win rate. The results indicated a statistically significant 
home-field advantage (p = 2.48 × 10⁻¹²). Therefore, the null hypothesis that home teams win 50% of games was rejected.'




'1. Home-field advantage: Our null hypothesis was that home teams win 50% of games, meaning there is no home-field advantage. 
We rejected the null hypothesis because home teams won 53.14% of games, with a p-value of 2.48 × 10⁻¹². Therefore, home-field advantage 
is statistically significant.

2. Environmental factors: Our null hypothesis was that ballpark, day/night, and month do not significantly improve predictions of game outcomes. 
We rejected the overall null hypothesis because venue and the combined environmental factors significantly improved training-model fit. However, 
these factors did not meaningfully improve predictions on the 2025 test data.

3. Null: Ballpark/Venue has no impact on winning. Alt: Ballpark has an impact on winning. 

2021–2024 (training data): Adding venue and environmental variables made the regression model fit the historical data significantly better. 
In other words, the model found patterns in the historical data that helped explain game outcomes.

2025 (testing data): When we used those models to predict games they hadnt seen before, the environmental variables didnt improve predictions. 
The model performed about the same or slightly worse than the baseline model.

What does that mean? The environmental variables helped explain patterns in the historical data, but those patterns didnt translate into better 
predictions for 2025. This could mean the model was overfitting to the training data.'

# 1. Home-team win rate by season
home_season_plot

# 2. Historical team performance vs. actual win rate
win_plot

# 3. Home-team win rate by venue
venue_plot

# 4. Model performance comparison (2025 test AUC)
model_plot


home_season_plot <- ggplot(home_season_analysis,
                           aes(x = factor(season), y = home_win_rate)) +
  geom_col(fill = "#B22222", width = 0.7) +
  geom_errorbar(aes(ymin = home_win_rate - 1.96*se,
                    ymax = home_win_rate + 1.96*se),
                width = 0.2, color = "#263746") +
  geom_hline(yintercept = 0.5, linetype = "dashed",
             color = "#263746") +
  coord_cartesian(ylim = c(0.45, 0.6)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate by Season",
       x = "Season", y = "Home Team Win Rate") +
  theme_minimal(base_size = 12)

venue_plot <- ggplot(venue_analysis %>% filter(total_games >= 100),
                     aes(x = home_win_rate,
                         y = reorder(venue, home_win_rate))) +
  geom_col(fill = "#B22222") +
  geom_vline(xintercept = 0.5, linetype = "dashed",
             color = "#222222") +
  geom_vline(xintercept = mean(games$home_win),
             color = "#222222", linewidth = 1) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Home Team Win Rate by Venue",
       subtitle = "Dashed line = 50% | black line = league average",
       x = "Home Team Win Rate", y = "Venue") +
  theme_minimal(base_size = 12)


model_plot <- ggplot(model_results,
                     aes(x = factor(model, levels = names(models)),
                         y = auc, fill = model)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(auc, 3)),
            vjust = -0.5, size = 3.5) +
  scale_fill_manual(values = c(
    "#222222", "#B22222", "#D62828",
    "#888888", "#555555"
  )) +
  coord_cartesian(ylim = c(0.55, 0.6)) +
  labs(title = "2025 Test AUC: Baseline vs Environmental Models",
       x = "Model", y = "AUC") +
  theme_minimal(base_size = 12)


home_advantage <- data.frame(
  category = c("Expected (No Advantage)", "Observed Home Win Rate"),
  win_rate = c(0.50, mean(games$home_win))
)

home_advantage_plot <- ggplot(
  home_advantage,
  aes(x = category, y = win_rate, fill = category)
) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = scales::percent(win_rate, accuracy = 0.01)),
            vjust = -0.6, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#B8B8B8", "#B22222")) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 0.65)) +
  labs(title = "Home-Field Advantage",
       subtitle = "Home win rate vs. expected 50%",
       x = NULL, y = "Win Rate") +
  theme_minimal(base_size = 12)
home_advantage_plot
