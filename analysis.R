# When Chemistry Counts: Quarterback-Receiver Familiarity and Passing Performance
# Sydney Phlegar | New York University
# Exploratory analysis of NFL regular-season play-by-play data, 2016-2025.
# Historical data (2009-2015) are used to initialize experience measures.
# Run from the repository root. The first run downloads and caches public data.
# Mixed-effects models may take considerable time to fit.
# Install dependencies once, if needed:
# install.packages(c("nflreadr", "tidyverse", "lme4", "broom.mixed"))
# The RDS caches are local outputs and need not be committed to GitHub.

library(tidyverse)
library(nflreadr)
library(lme4)
library(broom.mixed)

set.seed(42)

# 1. LOAD DATA -----------------------------------------------

if (file.exists("nfl_pbp_2006_2025.rds")) {

  pbp <- readRDS("nfl_pbp_2006_2025.rds")

} else {

  pbp <- nflreadr::load_pbp(2006:2025)

  saveRDS(pbp, "nfl_pbp_2006_2025.rds")

}

pbp <- as_tibble(pbp)

# Inspect raw data
print(dim(pbp))
glimpse(pbp)

# 2. DATA QUALITY --------------------------------------------

# 2a. Missing receiver IDs by season and completion status

receiver_missingness <- pbp %>%
  filter(
    season_type == "REG",
    pass_attempt == 1,
    sack == 0,
    complete_pass %in% c(0, 1)
  ) %>%
  group_by(season, complete_pass) %>%
  summarise(
    n = n(),
    n_missing = sum(is.na(receiver_player_id)),
    pct_missing = 100 * mean(is.na(receiver_player_id)),
    .groups = "drop"
  )

receiver_missingness %>%
  select(season, complete_pass, pct_missing) %>%
  pivot_wider(
    names_from = complete_pass,
    values_from = pct_missing,
    names_prefix = "complete_"
  ) %>%
  print(n = Inf)

# 2b. Visualize historical missingness

print(ggplot(
  receiver_missingness,
  aes(
    x = season,
    y = pct_missing,
    color = factor(complete_pass)
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(
    xintercept = 2008.5,
    linetype = "dashed",
    color = "grey50"
  ) +
  scale_color_manual(
    values = c("0" = "#D55E00", "1" = "#0072B2"),
    labels = c("Incomplete", "Complete")
  ) +
  scale_x_continuous(breaks = seq(2006, 2025, 2)) +
  labs(
    title = "Historical missingness in receiver identification",
    subtitle = "NFL regular-season passing attempts, 2006–2025",
    x = "Season",
    y = "Missing receiver IDs (%)",
    color = "Pass outcome"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom"))

# 2c. Inspect incomplete passes without receiver IDs

pbp %>%
  filter(
    season == 2025,
    season_type == "REG",
    pass_attempt == 1,
    sack == 0,
    complete_pass == 0,
    is.na(receiver_player_id)
  ) %>%
  select(desc, air_yards, cpoe, receiver_id) %>%
  slice_sample(n = 30) %>%
  print(n = Inf, width = Inf)

# 2d. Assess whether alternative receiver IDs are available

pbp %>%
  filter(
    season_type == "REG",
    pass_attempt == 1,
    sack == 0,
    complete_pass == 0,
    is.na(receiver_player_id)
  ) %>%
  group_by(season) %>%
  summarise(
    n_missing = n(),
    n_alternative_id = sum(!is.na(receiver_id)),
    pct_recoverable = 100 * mean(!is.na(receiver_id)),
    .groups = "drop"
  ) %>%
  print(n = Inf)

# 3. DATA PREPROCESSING --------------------------------------

# Exclude 2006–2008 due to systematic missingness
# in intended receiver IDs for incomplete passes.
#
# Retain regular-season passing plays directed toward
# identifiable intended receivers.
#
# Exclude sacks, spikes, and two-point conversions.

passes <- pbp %>%
  filter(
    season >= 2009,
    season_type == "REG",
    play_type == "pass",
    pass_attempt == 1,
    sack == 0,
    qb_spike == 0,
    two_point_attempt == 0,
    !is.na(passer_player_id),
    !is.na(receiver_player_id),
    complete_pass %in% c(0, 1)
  ) %>%
  select(
    game_id,
    play_id,
    game_date,
    season,
    week,
    posteam,
    defteam,
    passer_player_id,
    passer_player_name,
    receiver_player_id,
    receiver_player_name,
    complete_pass,
    air_yards,
    cp,
    cpoe,
    epa,
    qtr,
    quarter_seconds_remaining,
    score_differential,
    down,
    ydstogo,
    yardline_100,
    wp,
    interception,
    qb_hit,
    shotgun,
    no_huddle,
    pass_location
  ) %>%
  arrange(game_date, game_id, play_id)

# Inspect retained data

print(dim(passes))
glimpse(passes)

# Check for duplicate plays

print(passes %>%
  count(game_id, play_id) %>%
  filter(n > 1))

# Number of eligible passes by season

passes %>%
  count(season) %>%
  print(n = Inf)

# 4. VARIABLE CONSTRUCTION -----------------------------------

# 4a. Individual quarterback experience
#
# Number of prior eligible passing attempts made by
# the quarterback within the observation window.

passes <- passes %>%
  group_by(passer_player_id) %>%
  mutate(
    prior_qb_attempts = row_number() - 1L
  ) %>%
  ungroup()

# 4b. Individual receiver experience
#
# Number of prior eligible targets received by
# the receiver within the observation window.

passes <- passes %>%
  group_by(receiver_player_id) %>%
  mutate(
    prior_receiver_targets = row_number() - 1L
  ) %>%
  ungroup()

# 4c. Dyadic experience
#
# Prior targets: number of previous passing attempts
# between a specific quarterback and receiver.
#
# Prior shared games: number of previous games in
# which the quarterback targeted that receiver.

passes <- passes %>%
  group_by(passer_player_id, receiver_player_id) %>%
  mutate(
    prior_targets = row_number() - 1L,

    prior_shared_games = match(
      game_id, unique(game_id)
    ) - 1L
  ) %>%
  ungroup()

# 4d. Dyad identification and log transformations

passes <- passes %>%
  mutate(
    dyad_id = paste(
      passer_player_id,
      receiver_player_id,
      sep = "_"
    ),

    log_familiarity = log1p(prior_targets),

    log_qb_experience = log1p(prior_qb_attempts),

    log_receiver_experience = log1p(prior_receiver_targets),

    log_shared_games = log1p(prior_shared_games)
  )

# 4e. Relative familiarity
#
# Proportion of the quarterback's prior eligible
# attempts directed toward the focal receiver.
#
# Proportion of the receiver's prior eligible
# targets originating from the focal quarterback.

passes <- passes %>%
  mutate(
    relative_familiarity_qb = if_else(
      prior_qb_attempts > 0,
      prior_targets / prior_qb_attempts,
      NA_real_
    ),

    relative_familiarity_receiver = if_else(
      prior_receiver_targets > 0,
      prior_targets / prior_receiver_targets,
      NA_real_
    )
  )

# 4f. Situational pressure
#
# High pressure:
# - Fourth quarter
# - Five or fewer minutes remaining
# - Score differential of eight points or fewer

passes <- passes %>%
  mutate(
    high_pressure = case_when(

      is.na(qtr) |
        is.na(quarter_seconds_remaining) |
        is.na(score_differential) ~ NA_integer_,

      qtr == 4 &
        quarter_seconds_remaining <= 300 &
        abs(score_differential) <= 8 ~ 1L,

      TRUE ~ 0L
    ),

    pressure = factor(
      high_pressure,
      levels = c(0, 1),
      labels = c("Normal pressure", "High pressure")
    ),

    score_status = case_when(
      score_differential < 0 ~ "Trailing",
      score_differential == 0 ~ "Tied",
      score_differential > 0 ~ "Leading",
      TRUE ~ NA_character_
    ),

    score_status = factor(
      score_status,
      levels = c("Trailing", "Tied", "Leading")
    )
  )

# 5. ANALYTICAL SAMPLE ---------------------------------------

analysis_df <- passes %>%
  filter(season >= 2016)

# Inspect analytical sample

print(dim(analysis_df))
glimpse(analysis_df)

# Check that experience measures are logically consistent

print(analysis_df %>%
  summarise(
    invalid_qb_experience = sum(
      prior_targets > prior_qb_attempts
    ),)

    invalid_receiver_experience = sum(
      prior_targets > prior_receiver_targets
    ),

    invalid_shared_games = sum(
      prior_shared_games > prior_targets
    ),

    invalid_relative_qb = sum(
      relative_familiarity_qb > 1,
      na.rm = TRUE
    ),

    invalid_relative_receiver = sum(
      relative_familiarity_receiver > 1,
      na.rm = TRUE
    )
  ) %>%
  print(width = Inf)

# Save preprocessed analytical dataset

saveRDS(
  analysis_df,
  "nfl_familiarity_analysis_2016_2025.rds"
)

# 6. DESCRIPTIVE STATISTICS ----------------------------------

# 6a. Sample characteristics

sample_summary <- analysis_df %>%
  summarise(
    n_passes = n(),
    n_games = n_distinct(game_id),
    n_quarterbacks = n_distinct(passer_player_id),
    n_receivers = n_distinct(receiver_player_id),
    n_dyads = n_distinct(dyad_id),

    completion_rate = mean(complete_pass),

    mean_cpoe = mean(cpoe, na.rm = TRUE),

    mean_epa = mean(epa, na.rm = TRUE),

    pct_high_pressure = 100 * mean(
      high_pressure, na.rm = TRUE
    ),

    mean_prior_targets = mean(prior_targets),
    sd_prior_targets = sd(prior_targets),
    median_prior_targets = median(prior_targets),
    max_prior_targets = max(prior_targets)
  )

sample_summary %>%
  print(width = Inf)

# 6b. Outcome distribution

print(analysis_df %>%
  count(complete_pass) %>%
  mutate(proportion = n / sum(n)))

# 6c. Familiarity distribution

print(summary(analysis_df$prior_targets))
print(summary(analysis_df$prior_shared_games))
print(summary(analysis_df$relative_familiarity_qb))
print(summary(analysis_df$relative_familiarity_receiver))

# 6d. Descriptive statistics by pressure condition

pressure_summary <- analysis_df %>%
  group_by(pressure) %>%
  summarise(
    n = n(),

    n_dyads = n_distinct(dyad_id),

    completion_rate = mean(complete_pass),

    mean_cpoe = mean(cpoe, na.rm = TRUE),

    mean_epa = mean(epa, na.rm = TRUE),

    mean_prior_targets = mean(prior_targets),

    median_prior_targets = median(prior_targets),

    mean_air_yards = mean(air_yards, na.rm = TRUE),

    .groups = "drop"
  )

pressure_summary %>%
  print(width = Inf)

# 6e. Descriptive statistics by season

analysis_df %>%
  group_by(season) %>%
  summarise(
    n = n(),
    completion_rate = mean(complete_pass),
    mean_cpoe = mean(cpoe, na.rm = TRUE),
    mean_prior_targets = mean(prior_targets),
    pct_high_pressure = 100 * mean(
      high_pressure, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)

# 6f. Most experienced quarterback–receiver dyads
#
# Add one to prior_targets to include the focal pass.

analysis_df %>%
  group_by(dyad_id) %>%
  slice_max(
    prior_targets,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  transmute(
    quarterback = passer_player_name,
    receiver = receiver_player_name,
    observed_targets = prior_targets + 1L
  ) %>%
  arrange(desc(observed_targets)) %>%
  slice_head(n = 15) %>%
  print(n = Inf)

# 7. ANALYTICAL DIAGNOSTICS ----------------------------------

# 7a. Missingness across analytical variables

missingness_summary <- analysis_df %>%
  summarise(
    across(
      everything(),
      ~ 100 * mean(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "pct_missing"
  ) %>%
  arrange(desc(pct_missing))

missingness_summary %>%
  print(n = Inf)

# 7b. Missingness by pressure condition

analysis_df %>%
  group_by(pressure) %>%
  summarise(
    across(
      c(air_yards, cp, cpoe, epa, down, ydstogo),
      ~ 100 * mean(is.na(.x))
    ),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# 7c. Correlations between key continuous variables

correlation_df <- analysis_df %>%
  select(
    complete_pass,
    cpoe,
    epa,
    high_pressure,
    log_familiarity,
    log_shared_games,
    log_qb_experience,
    log_receiver_experience,
    relative_familiarity_qb,
    relative_familiarity_receiver,
    air_yards
  )

correlation_matrix <- cor(
  correlation_df,
  use = "pairwise.complete.obs"
)

print(round(correlation_matrix, 2))

# 7d. Number of observations per dyad

dyad_summary <- analysis_df %>%
  group_by(dyad_id) %>%
  summarise(
    n_passes = n(),
    n_high_pressure = sum(
      high_pressure == 1,
      na.rm = TRUE
    ),
    n_normal_pressure = sum(
      high_pressure == 0,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(summary(dyad_summary$n_passes))

dyad_summary %>%
  summarise(
    n_dyads = n(),

    n_single_observation = sum(n_passes == 1),

    n_both_pressure_conditions = sum(
      n_high_pressure > 0 &
        n_normal_pressure > 0
    ),

    pct_both_pressure_conditions = 100 * mean(
      n_high_pressure > 0 &
        n_normal_pressure > 0
    )
  ) %>%
  print(width = Inf)

# 8. EXPLORATORY VISUALIZATIONS ------------------------------

# Consistent colors across figures

pressure_colors <- c(
  "Normal pressure" = "#0072B2",
  "High pressure" = "#D55E00"
)

# 8a. Raw distribution of prior targets

print(ggplot(analysis_df, aes(x = prior_targets)) +
  geom_histogram(
    binwidth = 25,
    fill = "#0072B2",
    color = "white"
  ) +
  labs(
    title = "Distribution of quarterback–receiver familiarity",
    subtitle = "NFL regular-season passing plays, 2016–2025",
    x = "Prior dyadic targets",
    y = "Number of passing plays"
  ) +
  theme_minimal(base_size = 13))

# Distribution after log transformation

print(ggplot(analysis_df, aes(x = log_familiarity)) +
  geom_histogram(
    bins = 40,
    fill = "#0072B2",
    color = "white"
  ) +
  labs(
    title = "Log-transformed familiarity",
    x = "Log(prior dyadic targets + 1)",
    y = "Number of passing plays"
  ) +
  theme_minimal(base_size = 13))

# 8b. Create exploratory familiarity bins

exploratory_df <- analysis_df %>%
  filter(!is.na(pressure)) %>%
  mutate(
    familiarity_bin = cut(
      prior_targets,
      breaks = c(-1, 0, 10, 25, 50, 100, 250, Inf),
      labels = c(
        "0",
        "1–10",
        "11–25",
        "26–50",
        "51–100",
        "101–250",
        "251+"
      )
    )
  ) %>%
  group_by(familiarity_bin, pressure) %>%
  summarise(
    n = n(),

    completion_rate = mean(complete_pass),

    n_cpoe = sum(!is.na(cpoe)),
    mean_cpoe = mean(cpoe, na.rm = TRUE),

    n_epa = sum(!is.na(epa)),
    mean_epa = mean(epa, na.rm = TRUE),

    mean_air_yards = mean(air_yards, na.rm = TRUE),

    .groups = "drop"
  )

exploratory_df %>%
  print(n = Inf, width = Inf)

# 8c. Completion percentage by familiarity and pressure

p_completion <- ggplot(
  exploratory_df,
  aes(
    x = familiarity_bin,
    y = completion_rate,
    color = pressure,
    group = pressure
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = pressure_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Does familiarity matter more under pressure?",
    subtitle = "Unadjusted NFL passing performance, 2016–2025",
    x = "Prior quarterback–receiver targets",
    y = "Completion percentage",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_completion)

# 8d. Completion percentage over expected

p_cpoe <- ggplot(
  exploratory_df,
  aes(
    x = familiarity_bin,
    y = mean_cpoe,
    color = pressure,
    group = pressure
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = pressure_colors) +
  labs(
    title = "Familiarity and passing efficiency under pressure",
    subtitle = "NFL regular-season passing plays, 2016–2025",
    x = "Prior quarterback–receiver targets",
    y = "Completion percentage over expected",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_cpoe)

# 8e. Expected points added

p_epa <- ggplot(
  exploratory_df,
  aes(
    x = familiarity_bin,
    y = mean_epa,
    color = pressure,
    group = pressure
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = pressure_colors) +
  labs(
    title = "Familiarity and offensive value under pressure",
    subtitle = "NFL regular-season passing plays, 2016–2025",
    x = "Prior quarterback–receiver targets",
    y = "Mean expected points added",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_epa)

# 8f. Air yards by familiarity and pressure

p_air_yards <- ggplot(
  exploratory_df,
  aes(
    x = familiarity_bin,
    y = mean_air_yards,
    color = pressure,
    group = pressure
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = pressure_colors) +
  labs(
    title = "Does familiarity influence pass selection?",
    subtitle = "Average target depth by familiarity and pressure",
    x = "Prior quarterback–receiver targets",
    y = "Mean air yards",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

print(p_air_yards)

# 9. SAVE FIGURES --------------------------------------------

dir.create(
  "figures",
  showWarnings = FALSE
)

ggsave(
  "figures/exploratory_completion.png",
  plot = p_completion,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/exploratory_cpoe.png",
  plot = p_cpoe,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/exploratory_epa.png",
  plot = p_epa,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/exploratory_air_yards.png",
  plot = p_air_yards,
  width = 8,
  height = 5,
  dpi = 300
)

# 10. STATISTICAL MODELING -----------------------------------

# 10a. Prepare modeling dataset
# Retain a common sample with observed air yards for planned adjusted models.
# Air yards is not included as a predictor in the models reported here.

model_df <- analysis_df %>%
  mutate(
    season_f = factor(season),
    down_f = factor(down),
    passer_player_id = factor(passer_player_id),
    receiver_player_id = factor(receiver_player_id),
    dyad_id = factor(dyad_id),
    game_id = factor(game_id),
    defteam = factor(defteam)
  ) %>%
  filter(
    !is.na(air_yards),
    !is.na(high_pressure)
  )

# Confirm analytical sample size

print(dim(model_df))

# 10b. Model 0: Intercept-only model

m0 <- glmer(
  complete_pass ~ 1 +
    (1 | passer_player_id) +
    (1 | receiver_player_id) +
    (1 | dyad_id) +
    (1 | game_id),

  data = model_df,
  family = binomial(link = "logit"),

  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 200000)
  )
)

print(summary(m0))

print(VarCorr(m0))

print(isSingular(m0))

# 10c. Model 1: Unadjusted focal predictors

m1 <- glmer(
  complete_pass ~
    log_familiarity * high_pressure +
    (1 | passer_player_id) +
    (1 | receiver_player_id) +
    (1 | dyad_id) +
    (1 | game_id),

  data = model_df,
  family = binomial(link = "logit"),

  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 200000)
  )
)

print(summary(m1))

print(VarCorr(m1))

print(isSingular(m1))

# 10d. Model 1 fixed effects

print(broom.mixed::tidy(
  m1,
  effects = "fixed",
  conf.int = TRUE
))

# Model 1 odds ratios

print(broom.mixed::tidy(
  m1,
  effects = "fixed",
  conf.int = TRUE,
  exponentiate = TRUE
))

# Compare baseline model with focal predictor model

print(anova(m0, m1, test = "Chisq"))
