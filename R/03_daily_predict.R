library(dplyr)
source("R/01_build_metrics.R")

dir.create("data/current", showWarnings = FALSE, recursive = TRUE)

# Determine active baseball season year (if Oct-Dec, use upcoming spring season; otherwise current year)
current_month <- as.integer(format(Sys.Date(), "%m"))
active_season <- ifelse(current_month >= 10, as.integer(format(Sys.Date(), "%Y")) + 1L, as.integer(format(Sys.Date(), "%Y")))

# Build live metrics up to today
live_sheets <- tryCatch({
  build_season_metrics(season = active_season, cutoff_date = NULL, label_tourney = FALSE)
}, error = function(e) {
  message("No schedule data available yet for ", active_season, ": ", e$message)
  return(NULL)
})

if (is.null(live_sheets) || nrow(live_sheets) == 0) {
  message("Season ", active_season, " has no completed games yet. Exiting cleanly without overwriting current CSV.")
  quit(save = "no", status = 0)
}

# Load trained committee model
model_bundle <- readRDS("models/committee_model.rds")

# Predict At-Large and Top-16 Host probabilities
scored_teams <- live_sheets %>%
  mutate(
    at_large_prob = round(predict(model_bundle$at_large_model, newdata = ., type = "response"), 4),
    host_prob = round(predict(model_bundle$host_model, newdata = ., type = "response"), 4),
    # Composite committee score used for tie-breaking and seeding
    committee_score = round((0.65 * at_large_prob) + (0.35 * host_prob), 4)
  ) %>%
  group_by(conference) %>%
  mutate(
    # Flag top-RPI team in each conference as current projected Automatic Qualifier
    projected_aq = as.integer(!is.na(conference) & conference != "" & rpi_rank == min(rpi_rank, na.rm = TRUE))
  ) %>%
  ungroup()

# Select 64-team field: All Projected AQs + Top At-Large teams to reach 64
num_aqs <- sum(scored_teams$projected_aq, na.rm = TRUE)
at_large_spots <- max(64 - num_aqs, 0)

at_large_selected <- scored_teams %>%
  filter(projected_aq == 0) %>%
  arrange(desc(committee_score), rpi_rank) %>%
  mutate(
    at_large_rank = row_number(),
    status = case_when(
      at_large_rank <= (at_large_spots - 4) ~ "In (Lock/Safe)",
      at_large_rank <= at_large_spots ~ "Last Four In",
      at_large_rank <= (at_large_spots + 4) ~ "First Four Out",
      at_large_rank <= (at_large_spots + 8) ~ "Next Four Out",
      TRUE ~ "Out"
    )
  )

final_projections <- scored_teams %>%
  left_join(at_large_selected %>% select(team_id, at_large_rank, status), by = "team_id") %>%
  mutate(
    status = ifelse(projected_aq == 1, "Automatic Qualifier", status),
    in_field = as.integer(status %in% c("Automatic Qualifier", "In (Lock/Safe)", "Last Four In"))
  ) %>%
  arrange(desc(in_field), desc(host_prob), desc(committee_score), rpi_rank) %>%
  mutate(
    overall_seed = ifelse(in_field == 1, row_number(), NA_integer_),
    projected_host = as.integer(!is.na(overall_seed) & overall_seed <= 16),
    regional_seed_line = ifelse(in_field == 1, ceiling(overall_seed / 16), NA_integer_),
    last_updated = as.character(Sys.Date())
  )

write.csv(final_projections, "data/current/projected_bracket.csv", row.names = FALSE)
message("Updated data/current/projected_bracket.csv for season ", active_season)
