library(dplyr)
source("R/01_build_metrics.R")

current_year <- as.integer(format(Sys.Date(), "%Y"))
all_seasons <- 2021:current_year

dir.create("data/historical", showWarnings = FALSE, recursive = TRUE)
dir.create("models", showWarnings = FALSE, recursive = TRUE)

# Incrementally build any missing historical seasons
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

# Load all historical seasons
hist_df <- list.files("data/historical", pattern = "\\.csv$", full.names = TRUE) %>%
  lapply(read.csv) %>%
  bind_rows() %>%
  filter(!is.na(rpi_rank), !is.na(adj_dsr))

# Train 1: At-Large Selection Probability Model (excluding obvious lower-RPI AQs)
at_large_train <- hist_df %>%
  filter(is_likely_aq == 0)

at_large_model <- glm(
  made_tourney ~ rpi_rank + q1_wins + q2_wins + q3_losses + q4_losses + sos_rank + adj_dsr + raw_wp,
  data = at_large_train,
  family = binomial(link = "logit")
)

# Train 2: Top-16 Regional Host Probability Model
host_model <- glm(
  is_host ~ rpi_rank + q1_wins + q2_wins + sos_rank + adj_dsr + raw_wp,
  data = hist_df %>% filter(rpi_rank <= 40),
  family = binomial(link = "logit")
)

# Save both models and training metadata
model_bundle <- list(
  at_large_model = at_large_model,
  host_model = host_model,
  trained_seasons = all_seasons,
  trained_on = Sys.Date()
)

saveRDS(model_bundle, "models/committee_model.rds")
message("Saved updated committee_model.rds trained on seasons 2021-", current_year)
