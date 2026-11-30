Question 3: Prediction of Low Birth Weight
================
Xiaobo Shen

## Research Question

Does first-trimester smoking intensity improve prediction of low birth
weight in a later year?

## Data Preparation

``` r
births <- read_csv(
  "data/analysis_births_2023_2025.csv.gz",
  col_types = cols(
    year = col_integer(),
    maternal_age = col_integer(),
    cigarettes_daily_trimester1 = col_integer(),
    smoked_trimester1 = col_logical(),
    birth_weight_g = col_integer(),
    low_birth_weight = col_logical()
  )
)

glimpse(births)
```

    ## Rows: 10,474,625
    ## Columns: 6
    ## $ year                        <int> 2023, 2023, 2023, 2023, 2023, 2023, 2023, …
    ## $ maternal_age                <int> 37, 29, 22, 21, 35, 22, 27, 32, 23, 29, 33…
    ## $ cigarettes_daily_trimester1 <int> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ smoked_trimester1           <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, …
    ## $ birth_weight_g              <int> 3625, 3284, 3097, 3249, 3765, 3028, 2939, …
    ## $ low_birth_weight            <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, …

``` r
births |>
  count(year, name = "births")
```

    ## # A tibble: 3 × 2
    ##    year  births
    ##   <int>   <int>
    ## 1  2023 3475888
    ## 2  2024 3506516
    ## 3  2025 3492221

``` r
births |>
  summarise(
    missing_age = sum(is.na(maternal_age)),
    missing_intensity = sum(is.na(cigarettes_daily_trimester1)),
    missing_smoking = sum(is.na(smoked_trimester1)),
    missing_outcome = sum(is.na(low_birth_weight))
  )
```

    ## # A tibble: 1 × 4
    ##   missing_age missing_intensity missing_smoking missing_outcome
    ##         <int>             <int>           <int>           <int>
    ## 1           0                 0               0               0

## Define Predictor Groups

Maternal age and smoking intensity were categorized using the same
definitions as Question 2.

``` r
births <- births |>
  mutate(
    age_group = cut(
      maternal_age,
      breaks = c(-Inf, 19, 24, 29, 34, 39, Inf),
      labels = c(
        "Under 20", "20–24", "25–29",
        "30–34", "35–39", "40+"
      )
    ),
    smoking_intensity = cut(
      cigarettes_daily_trimester1,
      breaks = c(-1, 0, 4, 9, 19, Inf),
      labels = c("0", "1–4", "5–9", "10–19", "20+")
    )
  )

stopifnot(
  !anyNA(births$age_group),
  !anyNA(births$smoking_intensity),
  all(
    births$smoked_trimester1 ==
      (births$cigarettes_daily_trimester1 > 0)
  )
)

births |>
  count(age_group, name = "births")
```

    ## # A tibble: 6 × 2
    ##   age_group  births
    ##   <fct>       <int>
    ## 1 Under 20   400669
    ## 2 20–24     1765956
    ## 3 25–29     2870898
    ## 4 30–34     3204860
    ## 5 35–39     1796230
    ## 6 40+        436012

``` r
births |>
  count(smoking_intensity, name = "births")
```

    ## # A tibble: 5 × 2
    ##   smoking_intensity   births
    ##   <fct>                <int>
    ## 1 0                 10229412
    ## 2 1–4                  53318
    ## 3 5–9                  51317
    ## 4 10–19                80114
    ## 5 20+                  60464

## Training and Test Sets

Records from 2023–2024 were used for training, and records from 2025
were reserved for testing. Birth counts were aggregated by year,
maternal age group, and smoking intensity.

``` r
model_data <- births |>
  group_by(
    year,
    age_group,
    smoked_trimester1,
    smoking_intensity
  ) |>
  summarise(
    total_births = n(),
    low_births = sum(low_birth_weight),
    .groups = "drop"
  ) |>
  mutate(other_births = total_births - low_births)

train_data <- model_data |>
  filter(year %in% c(2023, 2024))

test_data <- model_data |>
  filter(year == 2025)

stopifnot(
  sum(model_data$total_births) == nrow(births),
  sum(train_data$total_births) +
    sum(test_data$total_births) == nrow(births)
)

split_summary <- tibble(
  dataset = c("Training", "Test"),
  years = c("2023–2024", "2025"),
  births = c(
    sum(train_data$total_births),
    sum(test_data$total_births)
  ),
  low_births = c(
    sum(train_data$low_births),
    sum(test_data$low_births)
  )
) |>
  mutate(low_birth_weight_pct = 100 * low_births / births)

knitr::kable(split_summary, digits = 2)
```

| dataset  | years     |  births | low_births | low_birth_weight_pct |
|:---------|:----------|--------:|-----------:|---------------------:|
| Training | 2023–2024 | 6982404 |     487246 |                 6.98 |
| Test     | 2025      | 3492221 |     241188 |                 6.91 |

## Fit Prediction Models

Three logistic regression models were fitted using the 2023–2024
training data. Model 1 included maternal age group. Model 2 added
first-trimester smoking status. Model 3 included maternal age group and
smoking-intensity categories.

``` r
model_1 <- glm(
  cbind(low_births, other_births) ~ age_group,
  family = binomial(),
  data = train_data
)

model_2 <- glm(
  cbind(low_births, other_births) ~
    age_group + smoked_trimester1,
  family = binomial(),
  data = train_data
)

model_3 <- glm(
  cbind(low_births, other_births) ~
    age_group + smoking_intensity,
  family = binomial(),
  data = train_data
)

model_check <- tibble(
  model = c(
    "Model 1: Age",
    "Model 2: Age + smoking status",
    "Model 3: Age + smoking intensity"
  ),
  converged = c(
    model_1$converged,
    model_2$converged,
    model_3$converged
  ),
  coefficients = c(
    length(coef(model_1)),
    length(coef(model_2)),
    length(coef(model_3))
  )
)

knitr::kable(model_check)
```

| model                            | converged | coefficients |
|:---------------------------------|:----------|-------------:|
| Model 1: Age                     | TRUE      |            6 |
| Model 2: Age + smoking status    | TRUE      |            7 |
| Model 3: Age + smoking intensity | TRUE      |           10 |

## Predictions for 2025

Each model was used to predict low-birth-weight probabilities for the
same 2025 test records.

``` r
test_predictions <- test_data |>
  mutate(
    observed_pct = 100 * low_births / total_births,
    pred_1 = predict(
      model_1,
      newdata = test_data,
      type = "response"
    ),
    pred_2 = predict(
      model_2,
      newdata = test_data,
      type = "response"
    ),
    pred_3 = predict(
      model_3,
      newdata = test_data,
      type = "response"
    )
  )

stopifnot(
  all(is.finite(as.matrix(
    test_predictions |> select(pred_1, pred_2, pred_3)
  ))),
  all(as.matrix(
    test_predictions |> select(pred_1, pred_2, pred_3)
  ) >= 0),
  all(as.matrix(
    test_predictions |> select(pred_1, pred_2, pred_3)
  ) <= 1)
)

test_predictions |>
  select(
    age_group,
    smoking_intensity,
    observed_pct,
    pred_1,
    pred_2,
    pred_3
  ) |>
  mutate(
    across(starts_with("pred_"), ~ 100 * .x)
  ) |>
  knitr::kable(
    digits = 2,
    col.names = c(
      "Maternal age",
      "Cigarettes/day",
      "Observed (%)",
      "Model 1 (%)",
      "Model 2 (%)",
      "Model 3 (%)"
    )
  )
```

| Maternal age | Cigarettes/day | Observed (%) | Model 1 (%) | Model 2 (%) | Model 3 (%) |
|:-------------|:---------------|-------------:|------------:|------------:|------------:|
| Under 20     | 0              |        10.23 |       10.04 |        9.83 |        9.83 |
| Under 20     | 1–4            |        14.57 |       10.04 |       20.91 |       20.10 |
| Under 20     | 5–9            |        13.86 |       10.04 |       20.91 |       19.99 |
| Under 20     | 10–19          |        14.73 |       10.04 |       20.91 |       21.09 |
| Under 20     | 20+            |        10.04 |       10.04 |       20.91 |       22.17 |
| 20–24        | 0              |         7.45 |        7.60 |        7.36 |        7.36 |
| 20–24        | 1–4            |        13.16 |        7.60 |       16.16 |       15.50 |
| 20–24        | 5–9            |        11.19 |        7.60 |       16.16 |       15.41 |
| 20–24        | 10–19          |        12.67 |        7.60 |       16.16 |       16.30 |
| 20–24        | 20+            |        12.91 |        7.60 |       16.16 |       17.19 |
| 25–29        | 0              |         6.17 |        6.38 |        6.18 |        6.18 |
| 25–29        | 1–4            |        13.65 |        6.38 |       13.77 |       13.19 |
| 25–29        | 5–9            |        11.91 |        6.38 |       13.77 |       13.11 |
| 25–29        | 10–19          |        13.12 |        6.38 |       13.77 |       13.89 |
| 25–29        | 20+            |        14.53 |        6.38 |       13.77 |       14.67 |
| 30–34        | 0              |         6.10 |        6.32 |        6.13 |        6.13 |
| 30–34        | 1–4            |        15.28 |        6.32 |       13.67 |       13.09 |
| 30–34        | 5–9            |        14.37 |        6.32 |       13.67 |       13.01 |
| 30–34        | 10–19          |        14.79 |        6.32 |       13.67 |       13.79 |
| 30–34        | 20+            |        16.38 |        6.32 |       13.67 |       14.56 |
| 35–39        | 0              |         6.89 |        7.22 |        7.00 |        7.00 |
| 35–39        | 1–4            |        17.49 |        7.22 |       15.44 |       14.80 |
| 35–39        | 5–9            |        17.81 |        7.22 |       15.44 |       14.72 |
| 35–39        | 10–19          |        18.02 |        7.22 |       15.44 |       15.58 |
| 35–39        | 20+            |        20.45 |        7.22 |       15.44 |       16.43 |
| 40+          | 0              |         9.07 |        9.30 |        9.03 |        9.03 |
| 40+          | 1–4            |        21.74 |        9.30 |       19.41 |       18.64 |
| 40+          | 5–9            |        19.06 |        9.30 |       19.41 |       18.54 |
| 40+          | 10–19          |        21.82 |        9.30 |       19.41 |       19.57 |
| 40+          | 20+            |        25.38 |        9.30 |       19.41 |       20.60 |

## Compare Predictive Performance

Predictive performance was evaluated using individual-level root mean
squared error (RMSE) on the 2025 test set. Errors were calculated from
the grouped birth counts, with each birth contributing equally.

``` r
prediction_long <- test_predictions |>
  pivot_longer(
    cols = c(pred_1, pred_2, pred_3),
    names_to = "model",
    values_to = "predicted_probability"
  )

performance <- prediction_long |>
  group_by(model) |>
  summarise(
    test_births = sum(total_births),
    mse = sum(
      low_births * (1 - predicted_probability)^2 +
        other_births * predicted_probability^2
    ) / sum(total_births),
    .groups = "drop"
  ) |>
  mutate(
    rmse = sqrt(mse),
    model = recode(
      model,
      pred_1 = "Model 1: Age",
      pred_2 = "Model 2: Age + smoking status",
      pred_3 = "Model 3: Age + smoking intensity"
    )
  )

performance |>
  select(model, test_births, rmse) |>
  knitr::kable(
    digits = 8,
    col.names = c("Model", "Test births", "Test RMSE")
  )
```

| Model                            | Test births | Test RMSE |
|:---------------------------------|------------:|----------:|
| Model 1: Age                     |     3492221 | 0.2533761 |
| Model 2: Age + smoking status    |     3492221 | 0.2531243 |
| Model 3: Age + smoking intensity |     3492221 | 0.2531218 |

## Prediction Error Comparison

``` r
ggplot(performance, aes(x = model, y = rmse)) +
  geom_point(size = 3, color = "steelblue") +
  geom_text(
    aes(label = sprintf("%.8f", rmse)),
    vjust = -1,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "Model 1: Age" = "Model 1\nAge",
      "Model 2: Age + smoking status" =
        "Model 2\nAge + smoking status",
      "Model 3: Age + smoking intensity" =
        "Model 3\nAge + smoking intensity"
    )
  ) +
  scale_y_continuous(
    labels = function(x) sprintf("%.5f", x),
    expand = expansion(mult = c(0.15, 0.25))
  ) +
  labs(
    title = "Prediction error on the 2025 test set",
    x = NULL,
    y = "Individual-level RMSE",
    caption = "Lower RMSE indicates better predictions. The vertical axis is zoomed to show small differences."
  ) +
  theme_minimal(base_size = 12)
```

![](P8105_Q3_prediction_files/figure-gfm/rmse-plot-1.png)<!-- -->

Adding smoking status reduced test RMSE from approximately 0.2533761 to
0.2531243. Replacing smoking status with smoking-intensity categories
further reduced RMSE to approximately 0.2531218. Although Model 3 had
the lowest test RMSE, its improvement over Model 2 was very small,
suggesting limited additional predictive value from smoking intensity in
these models.

## Observed and Predicted Probabilities

``` r
plot_data <- prediction_long |>
  mutate(
    model = factor(
      model,
      levels = c("pred_1", "pred_2", "pred_3"),
      labels = c(
        "Model 1: Age",
        "Model 2: Age + smoking status",
        "Model 3: Age + smoking intensity"
      )
    )
  )

ggplot(
  plot_data,
  aes(
    x = smoking_intensity,
    y = 100 * predicted_probability,
    color = model,
    group = model
  )
) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 1.8) +
  geom_point(
    data = test_predictions,
    aes(
      x = smoking_intensity,
      y = observed_pct
    ),
    inherit.aes = FALSE,
    color = "black",
    shape = 4,
    size = 3,
    stroke = 1
  ) +
  facet_wrap(~ age_group, ncol = 3) +
  scale_color_manual(
    values = c("#7570B3", "#1B9E77", "#D95F02")
  ) +
  labs(
    title = "Observed and predicted low birth weight in 2025",
    x = "First-trimester cigarettes per day",
    y = "Low birth weight (%)",
    color = NULL,
    caption = "Black crosses show observed percentages; colored lines show model predictions."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
```

![](P8105_Q3_prediction_files/figure-gfm/observed-predicted-1.png)<!-- -->

The observed-versus-predicted plots revealed differences across maternal
age groups. Models 2 and 3 tended to overpredict low-birth-weight
probabilities among smokers younger than 25 and underpredict
probabilities in several smoking categories among mothers aged 35 or
older. Thus, the small overall prediction-error differences should be
considered alongside subgroup prediction discrepancies.

## Conclusion

Among the three models, the model including maternal age group and
smoking intensity had the lowest RMSE on the 2025 test set. However, its
improvement over the model using binary smoking status was very small.
Smoking intensity therefore provided limited additional predictive value
beyond smoking status in these models.

These models included maternal age group as the only baseline predictor
and did not include an interaction between age and smoking. Their
predictions may therefore miss age-specific patterns. Smoking
information was self-reported, and the analysis was restricted to
eligible singleton births with recorded exposure and outcome
information. Performance was evaluated in one held-out year using RMSE;
further evaluation would be needed to assess broader predictive
usefulness.
