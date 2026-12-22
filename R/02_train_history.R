library(dplyr)
source("R/01_build_metrics.R")

current_year <- as.integer(format(Sys.Date(), "%Y"))
all_seasons <- 2021:current_year

dir.create("data/historical", showWarnings = FALSE, recursive = TRUE)
dir.create("models", showWarnings = FALSE, recursive = TRUE)

# 1. Incrementally build any missing historical seasons
for (yr in all_seasons) {
  file_path <- sprintf("data/historical/team_sheets_%d.csv", yr)
  if (!file.exists(file_path)) {
    message("Building historical dataset for: ", yr)
    cutoff <- get_selection_monday(yr)
    df <- build_season_metrics(season = yr, cutoff_date = cutoff, label_tourney = TRUE)
    write.csv(df, file_path, row.names = FALSE)
  } else {
    message("Cached dataset found for: ", yr)
  }
}

# 2. Load all historical seasons
hist_df <- list.files("data/historical", pattern = "\\.csv$", full.names = TRUE) %>%
  lapply(read.csv) %>%
  bind_rows() %>%
  filter(!is.na(rpi_rank), !is.na(adj_dsr))

# 3. Leave-One-Season-Out (LOSO) Cross-Validation
loso_predictions <- list()
loso_summary <- list()

for (holdout_yr in sort(unique(hist_df$season))) {
  train_data <- hist_df %>% filter(season != holdout_yr)
  test_data  <- hist_df %>% filter(season == holdout_yr)
  
  # Fit At-Large Selection model on all other seasons
  m_at_large <- glm(
    made_tourney ~ rpi_rank + q1_wins + q2_wins + q3_losses + q4_losses + sos_rank + adj_dsr + raw_wp,
    data = train_data %>% filter(is_likely_aq == 0),
    family = binomial(link = "logit")
  )
  
  # Fit Top-16 Host model on all other seasons
  m_host <- glm(
    is_host ~ rpi_rank + q1_wins + q2_wins + sos_rank + adj_dsr + raw_wp,
    data = train_data %>% filter(rpi_rank <= 40),
    family = binomial(link = "logit")
  )
  
  # Predict on the held-out season
  test_scored <- test_data %>%
    mutate(
      pred_at_large_prob = round(predict(m_at_large, newdata = ., type = "response"), 4),
      pred_host_prob = round(predict(m_host, newdata = ., type = "response"), 4),
      composite_score = round((0.65 * pred_at_large_prob) + (0.35 * pred_host_prob), 4)
    )
  
  # Simulate selecting the exact number of actual At-Large bids from that year
  actual_at_large_count <- sum(test_scored$made_tourney == 1 & test_scored$is_likely_aq == 0, na.rm = TRUE)
  
  test_scored <- test_scored %>%
    arrange(desc(is_likely_aq), desc(composite_score), rpi_rank) %>%
    mutate(
      sim_rank = row_number(),
      pred_in_field = as.integer(
        is_likely_aq == 1 |
        (is_likely_aq == 0 & cumsum(is_likely_aq == 0) <= actual_at_large_count)
      )
    ) %>%
    arrange(desc(pred_host_prob), rpi_rank) %>%
    mutate(
      pred_host = as.integer(row_number() <= 16)
    )
  
  # Calculate out-of-sample accuracy metrics for the held-out year
  at_large_pool <- test_scored %>% filter(is_likely_aq == 0)
  at_large_hits <- sum(at_large_pool$made_tourney == 1 & at_large_pool$pred_in_field == 1, na.rm = TRUE)
  host_hits     <- sum(test_scored$is_host == 1 & test_scored$pred_host == 1, na.rm = TRUE)
  
  loso_summary[[as.character(holdout_yr)]] <- data.frame(
    season = holdout_yr,
    actual_at_large_bids = actual_at_large_count,
    at_large_correct = at_large_hits,
    at_large_accuracy = round(at_large_hits / max(actual_at_large_count, 1), 4),
    hosts_correct_out_of_16 = host_hits
  )
  
  loso_predictions[[as.character(holdout_yr)]] <- test_scored
}

loso_summary_df <- bind_rows(loso_summary)
loso_all_preds  <- bind_rows(loso_predictions)

print("=== Leave-One-Season-Out (LOSO) Backtest Summary ===")
print(loso_summary_df)

# Save LOSO validation results so you can inspect every past miss/hit
write.csv(loso_summary_df, "models/loso_validation_summary.csv", row.names = FALSE)
write.csv(loso_all_preds, "models/loso_detailed_predictions.csv", row.names = FALSE)

# 4. Fit Final Production Models on ALL Available Seasons
final_at_large_model <- glm(
  made_tourney ~ rpi_rank + q1_wins + q2_wins + q3_losses + q4_losses + sos_rank + adj_dsr + raw_wp,
  data = hist_df %>% filter(is_likely_aq == 0),
  family = binomial(link = "logit")
)

final_host_model <- glm(
  is_host ~ rpi_rank + q1_wins + q2_wins + sos_rank + adj_dsr + raw_wp,
  data = hist_df %>% filter(rpi_rank <= 40),
  family = binomial(link = "logit")
)

model_bundle <- list(
  at_large_model = final_at_large_model,
  host_model = final_host_model,
  loso_summary = loso_summary_df,
  trained_seasons = all_seasons,
  trained_on = Sys.Date()
)

saveRDS(model_bundle, "models/committee_model.rds")
message("Saved updated committee_model.rds and LOSO validation reports.")
