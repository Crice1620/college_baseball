library(baseballr)
library(dplyr)
library(stringr)
library(tidyr)
library(rvest)

# Calculate Selection Monday for any year
# NCAA Regionals start on the Friday falling between May 29 and June 4; Selection Monday is 4 days prior.
get_selection_monday <- function(year) {
  candidates <- seq(as.Date(paste0(year, "-05-29")), as.Date(paste0(year, "-06-04")), by = "day")
  regional_friday <- candidates[weekdays(candidates) == "Friday"][1]
  return(regional_friday - 4)
}

# Opponent-adjusted Margin of Victory (Ridge Regression DSR equivalent)
compute_ridge_dsr <- function(games_df, lambda = 10) {
  teams <- sort(unique(games_df$team_id))
  n_teams <- length(teams)
  team_idx <- setNames(seq_along(teams), teams)
  
  uniq_games <- games_df %>%
    filter(team_id < opponent_id) %>%
    mutate(
      t1 = team_idx[as.character(team_id)],
      t2 = team_idx[as.character(opponent_id)],
      hfa = case_when(
        site == "Home" ~ 1,
        site == "Road" ~ -1,
        TRUE ~ 0
      )
    ) %>%
    filter(!is.na(t1), !is.na(t2))
  
  n_games <- nrow(uniq_games)
  X <- matrix(0, nrow = n_games, ncol = n_teams + 1)
  
  for (i in seq_len(n_games)) {
    X[i, uniq_games$t1[i]] <- 1
    X[i, uniq_games$t2[i]] <- -1
    X[i, n_teams + 1] <- uniq_games$hfa[i]
  }
  
  y <- uniq_games$run_diff
  
  # Ridge solution: (X'X + lambda*I)^-1 X'y (do not penalize HFA column)
  penalty <- diag(c(rep(lambda, n_teams), 0.01))
  beta <- solve(crossprod(X) + penalty, crossprod(X, y))
  
  data.frame(
    team_id = as.integer(teams),
    adj_dsr = round(as.numeric(beta[1:n_teams]), 3),
    stringsAsFactors = FALSE
  )
}

# Helper: Scrape official D1 School -> Conference mapping from NCAA.com RPI table
get_ncaa_conferences <- function(team_df) {
  ncaa_lu <- tryCatch({
    page <- read_html("https://ncaa.com")
    tbl <- html_table(page, fill = TRUE)[[1]]
    colnames(tbl)[1:4] <- c("Rank", "School", "Record", "Conf")
    
    tbl %>%
      filter(!is.na(School), School != "School", !is.na(Conf), Conf != "Conf", Conf != "") %>%
      mutate(clean_school = str_remove_all(School, "\\.")) %>%
      distinct(clean_school, .keep_all = TRUE) %>%
      arrange(desc(nchar(clean_school)))
  }, error = function(e) {
    message("Warning: Could not fetch NCAA.com conference table: ", e$message)
    data.frame(clean_school = character(), Conf = character())
  })
  
  if (nrow(ncaa_lu) == 0) {
    return(team_df %>% select(team_id) %>% mutate(conference = NA_character_))
  }
  
  matched_conf <- sapply(team_df$team_name, function(tname) {
    clean_tname <- str_remove_all(tname, "\\.")
    idx <- which(str_starts(clean_tname, fixed(ncaa_lu$clean_school)))
    if (length(idx) > 0) ncaa_lu$Conf[idx[1]] else NA_character_
  })
  
  data.frame(
    team_id = team_df$team_id,
    conference = as.character(matched_conf),
    stringsAsFactors = FALSE
  )
}

# Main function to build full team sheets for a given season
build_season_metrics <- function(season, cutoff_date = NULL, label_tourney = FALSE) {
  message("Fetching schedule for season: ", season)
  raw_games <- load_ncaa_baseball_schedule(seasons = season)
  
  d1_ids <- raw_games %>%
    filter(division == 1) %>%
    mutate(team_id = as.integer(team_id)) %>%
    pull(team_id) %>%
    unique()
  
  parsed_games <- raw_games %>%
    mutate(
      team_id = as.integer(team_id),
      opponent_id = as.integer(opponent_id)
    ) %>%
    filter(
      division == 1,
      opponent_id %in% d1_ids,
      !is.na(team_score),
      !is.na(opponent_score)
    ) %>%
    mutate(
      game_date = as.Date(date, format = "%m/%d/%Y"),
      site = case_when(
        str_starts(opponent, "@") ~ "Road",
        str_detect(opponent, "@") ~ "Neutral",
        TRUE ~ "Home"
      ),
      win = as.integer(team_score > opponent_score),
      loss = as.integer(team_score < opponent_score),
      run_diff = pmax(pmin(team_score - opponent_score, 8), -8),
      rpi_weight = case_when(
        site == "Road" & win == 1 ~ 1.3,
        site == "Home" & loss == 1 ~ 1.3,
        site == "Neutral" ~ 1.0,
        site == "Home" & win == 1 ~ 0.7,
        site == "Road" & loss == 1 ~ 0.7,
        TRUE ~ 1.0
      )
    )
  
  # Filter to pre-Selection Monday games for resume metrics
  if (!is.null(cutoff_date)) {
    resume_games <- parsed_games %>% filter(game_date < as.Date(cutoff_date))
  } else {
    resume_games <- parsed_games
  }
  
  # 1. Weighted WP & Splits
  team_wp <- resume_games %>%
    group_by(team_id, team_name) %>%
    summarise(
      season = first(season),
      games_played = n(),
      wins = sum(win),
      losses = sum(loss),
      raw_wp = wins / pmax(wins + losses, 1),
      weighted_wins = sum(win * rpi_weight),
      weighted_losses = sum(loss * rpi_weight),
      wp = weighted_wins / pmax(weighted_wins + weighted_losses, 0.001),
      road_wins = sum(win[site == "Road"]),
      road_losses = sum(loss[site == "Road"]),
      road_record = paste0(road_wins, "-", road_losses),
      neutral_record = paste0(sum(win[site == "Neutral"]), "-", sum(loss[site == "Neutral"])),
      .groups = "drop"
    )
  
  # Fetch NCAA.com conference labels
  conf_lookup <- get_ncaa_conferences(team_wp)
  
  # 2. OWP (excluding head-to-head games)
  team_owp <- resume_games %>%
    select(team_id, opponent_id, win, loss) %>%
    left_join(
      team_wp %>% select(opponent_id = team_id, opp_w = wins, opp_l = losses),
      by = "opponent_id"
    ) %>%
    mutate(
      adj_opp_w = opp_w - loss,
      adj_opp_l = opp_l - win,
      adj_opp_wp = adj_opp_w / pmax(adj_opp_w + adj_opp_l, 1)
    ) %>%
    group_by(team_id) %>%
    summarise(owp = mean(adj_opp_wp, na.rm = TRUE), .groups = "drop")
  
  # 3. OOWP
  team_oowp <- resume_games %>%
    select(team_id, opponent_id) %>%
    left_join(team_owp, by = c("opponent_id" = "team_id")) %>%
    group_by(team_id) %>%
    summarise(oowp = mean(owp, na.rm = TRUE), .groups = "drop")
  
  # 4. Ridge DSR
  dsr_df <- compute_ridge_dsr(resume_games)
  
  # 5. Combine RPI, SOS, DSR
  rpi_table <- team_wp %>%
    left_join(team_owp, by = "team_id") %>%
    left_join(team_oowp, by = "team_id") %>%
    left_join(dsr_df, by = "team_id") %>%
    left_join(conf_lookup, by = "team_id") %>%
    mutate(
      rpi = round((0.25 * wp) + (0.50 * owp) + (0.25 * oowp), 4),
      sos = round((2/3 * owp) + (1/3 * oowp), 4)
    ) %>%
    arrange(desc(rpi)) %>%
    mutate(
      rpi_rank = row_number(),
      sos_rank = min_rank(desc(sos)),
      dsr_rank = min_rank(desc(adj_dsr))
    )
  
  # 6. Quadrants & Avg RPI Wins/Losses
  team_sheets <- resume_games %>%
    left_join(rpi_table %>% select(opponent_id = team_id, opp_rpi_rank = rpi_rank), by = "opponent_id") %>%
    mutate(
      quad = case_when(
        (site == "Home" & opp_rpi_rank <= 25) |
        (site == "Neutral" & opp_rpi_rank <= 40) |
        (site == "Road" & opp_rpi_rank <= 60) ~ "Q1",

        (site == "Home" & opp_rpi_rank <= 50) |
        (site == "Neutral" & opp_rpi_rank <= 80) |
        (site == "Road" & opp_rpi_rank <= 120) ~ "Q2",

        (site == "Home" & opp_rpi_rank <= 100) |
        (site == "Neutral" & opp_rpi_rank <= 160) |
        (site == "Road" & opp_rpi_rank <= 240) ~ "Q3",

        TRUE ~ "Q4"
      )
    ) %>%
    group_by(team_id) %>%
    summarise(
      Q1 = paste0(sum(win[quad == "Q1"]), "-", sum(loss[quad == "Q1"])),
      Q2 = paste0(sum(win[quad == "Q2"]), "-", sum(loss[quad == "Q2"])),
      Q3 = paste0(sum(win[quad == "Q3"]), "-", sum(loss[quad == "Q3"])),
      Q4 = paste0(sum(win[quad == "Q4"]), "-", sum(loss[quad == "Q4"])),
      q1_wins = sum(win[quad == "Q1"]),
      q1_losses = sum(loss[quad == "Q1"]),
      q2_wins = sum(win[quad == "Q2"]),
      q2_losses = sum(loss[quad == "Q2"]),
      q3_losses = sum(loss[quad == "Q3"]),
      q4_losses = sum(loss[quad == "Q4"]),
      avg_rpi_win = round(mean(opp_rpi_rank[win == 1], na.rm = TRUE), 1),
      avg_rpi_loss = round(mean(opp_rpi_rank[loss == 1], na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    right_join(rpi_table, by = "team_id") %>%
    select(
      season, rpi_rank, team_name, team_id, conference, wins, losses, rpi, sos_rank,
      adj_dsr, dsr_rank, Q1, Q2, Q3, Q4, avg_rpi_win, avg_rpi_loss,
      road_record, neutral_record, everything()
    ) %>%
    arrange(rpi_rank)
  
  # 7. Auto-label NCAA Tournament bids, Top 16 hosts, & 1-per-conference AQs for future seasons (2027+)
  if (label_tourney && !is.null(cutoff_date)) {
    sel_mon <- as.Date(cutoff_date)
    reg_friday <- sel_mon + 4
    reg_monday <- reg_friday + 3
    
    regional_games <- parsed_games %>%
      filter(game_date >= reg_friday & game_date <= reg_monday)
    
    tourney_teams <- unique(regional_games$team_id)
    host_teams <- regional_games %>%
      filter(site == "Home") %>%
      pull(team_id) %>%
      unique()
    
    # Tournament teams whose final pre-Selection Monday game was a WIN (Conf Tourney Champions)
    aq_candidates <- parsed_games %>%
      filter(game_date >= (sel_mon - 6) & game_date < sel_mon, team_id %in% tourney_teams) %>%
      group_by(team_id) %>%
      arrange(desc(game_date), desc(contest_id)) %>%
      slice(1) %>%
      ungroup() %>%
      filter(win == 1) %>%
      pull(team_id)
    
    team_sheets <- team_sheets %>%
      mutate(
        made_tourney = as.integer(team_id %in% tourney_teams),
        is_host = as.integer(team_id %in% host_teams),
        raw_aq_flag = as.integer(made_tourney == 1 & (team_id %in% aq_candidates | rpi_rank > 55))
      ) %>%
      group_by(conference) %>%
      mutate(
        is_likely_aq = case_when(
          is.na(conference) | conference == "DI Independent" ~ 0L,
          sum(raw_aq_flag) >= 1 ~ as.integer(raw_aq_flag == 1 & row_number() == which(raw_aq_flag == 1)[1]),
          sum(made_tourney) >= 1 ~ as.integer(made_tourney == 1 & rpi_rank == min(rpi_rank[made_tourney == 1])),
          TRUE ~ 0L
        )
      ) %>%
      ungroup() %>%
      select(-raw_aq_flag)
}
return(team_sheets)
}
