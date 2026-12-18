# When Chemistry Counts
### Quarterback–Receiver Familiarity and Passing Performance Under Pressure

**Sydney Phlegar | 4th Year PhD Student, Social Psychology, New York University**

## Research Question

Does interpersonal familiarity between quarterbacks and receivers predict passing performance, especially in high-pressure situations?

Drawing on social psychological research on interpersonal coordination and team performance, this project examines whether accumulated experience between teammates is associated with more effective execution under pressure.

## Data

Using publicly available NFL play-by-play data from [nflverse](https://nflverse.nflverse.com/), I constructed an analytical dataset comprising:

| Sample characteristic | N |
|---|---:|
| Passing attempts | 173,267 |
| Regular-season games | 2,639 |
| Quarterbacks/passers | 348 |
| Receivers | 1,625 |
| Unique quarterback–receiver dyads | 6,574 |

The analytical sample spans the 2016–2025 NFL seasons, with historical data beginning in 2009 used to construct cumulative experience measures.

## Methodology

- **Interpersonal/dyadic familiarity:** The cumulative number of prior observed targets between a quarterback and receiver, calculated chronologically and log-transformed.
- **Situational pressure:** Passing attempts occurring during the final five minutes of the fourth quarter when the absolute score differential was eight points or fewer.
- **Performance outcomes:** Pass completion, completion percentage over expected (CPOE), and expected points added (EPA).

I conducted exploratory analyses and fitted cross-classified multilevel logistic regression models with random intercepts for quarterbacks, receivers, quarterback–receiver dyads, and games.

## Exploratory Findings

### 1. Completion Probability

![Completion probability](figures/exploratory_completion.png)

Completion percentage was lower in high-pressure situations (61.7%) than in other situations (66.9%). Descriptively, this performance gap was smaller among highly familiar dyads.

### 2. Completion Percentage Over Expected

![CPOE](figures/exploratory_cpoe.png)

Greater familiarity was descriptively associated with higher CPOE, suggesting that raw completion percentages may obscure meaningful differences in performance relative to expected pass difficulty.

### 3. Expected Points Added

![EPA](figures/exploratory_epa.png)

More familiar quarterback–receiver dyads generally generated greater offensive value per passing attempt.

### 4. Target Depth

![Target depth](figures/exploratory_air_yards.png)

More familiar dyads generally attempted deeper passes, highlighting the importance of distinguishing pass selection from pass execution.

## Preliminary Statistical Modeling

A cross-classified multilevel logistic regression model was fitted to 173,262 passing attempts.

| Predictor | Estimate (log-odds) | SE | p |
|---|---:|---:|---:|
| Familiarity | 0.0069 | 0.0045 | .127 |
| High pressure | -0.2497 | 0.0598 | <.001 |
| Familiarity × Pressure | 0.0087 | 0.0148 | .559 |

The focal predictor model significantly improved fit relative to the intercept-only model (likelihood ratio chi-square = 102.43, df = 3, p < .001).

Although the Familiarity x Pressure interaction was directionally consistent with the original hypothesis, it was not statistically significant. These preliminary findings highlight the importance of distinguishing descriptive patterns from associations that account for individual and relational variability.

## Football Implications and Future Directions

This project provides a preliminary framework for investigating how continuity and accumulated interpersonal experience relate to offensive performance in the NFL.

Future analyses will examine:

- Whether familiarity predicts performance after accounting for pass difficulty, game context, and individual player experience.
- Whether familiarity is associated with more ambitious pass selection.
- Whether performance improves within partnerships as players accumulate shared experience.
- Alternative operationalizations of familiarity and situational pressure.

## Limitations

This observational analysis cannot establish causal effects. Successful partnerships may persist longer, and familiarity may be associated with player ability, offensive schemes, and other contextual factors. Historical experience measures are limited by available data, and the analytical sample excludes passes without identifiable intended receivers.

## Technical Skills

- R, tidyverse, nflreadr, ggplot2, lme4
- Large-scale data processing
- Longitudinal feature engineering
- Exploratory data analysis and visualization
- Cross-classified multilevel modeling
- Logistic regression and statistical inference

## About the Author

I am a 4th year PhD student in Social Psychology at New York University studying interpersonal communication, team dynamics, coordination, and decision-making. This independent project applies my behavioral science and quantitative research expertise to football analytics.
