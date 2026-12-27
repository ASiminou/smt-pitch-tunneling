# Calculating Strikeouts 
# Goal: To find the pitcher that had the most strikeouts in a game in the data
# so that we can start with that pitcher for analysis.
# We will have to "back" into strikeouts based on outcomes as it is not a batted ball event.

library(tidyverse)
library(arrow)
library(dplyr)

### Source Starter Code ----

source("SMT_Data_Starter.R")

### Filtering to Season 1 for consistency with Billy's code ----

ball_events_y1 <- ball_events %>%
  filter(year == "y1") %>%
  mutate(game_str_ppg = paste(game_string,
                              play_per_game,
                              sep = "_")) %>% 
  collect()

# data investigation
# How many games are we looking at:
# length(unique(df[["some_col"]]))
# 247 games
# Expect about 16 strikeouts per game (both teams)
# Should be around 4k strikeouts in this dataset
length(unique(ball_events_y1[["game_string"]]))

# find plays that ended in strikeouts
# possible edge cases - foul tip strikeouts? also strikeouts with a dropped third strike.
# Play per game is really pitch per game (a new play each pitch) so we need to link to at bats maybe to figure out 
# on which plays per game the the batter changed and the batter did not get on base 

# replace NAs so comparisons function properly
lineups_ppg <- lineups %>% 
  #   mutate(x = replace_na(x, 0))
  mutate(  on_1b = replace_na(on_1b, "-1"),
           on_2b = replace_na(on_2b, "-1"),
           on_3b = replace_na(on_3b, "-1"),
           game_str_ppg = paste(game_string,
                                play_per_game,
                                sep = "_"),
           game_str_ab = paste(game_string,
                               at_bat,
                               sep = "_"))

#solves many warnings for lineups

lineups_ppg <- lineups %>% 
  mutate(on_1b = replace_na(on_1b, "-1"),
         on_2b = replace_na(on_2b, "-1"),
         on_3b = replace_na(on_3b, "-1"),
         game_str_ppg = paste(game_string, play_per_game, sep = "_"),
         game_str_ab  = paste(game_string, at_bat, sep = "_"))

# dedupe boundary-play duplicates before anything joins to this
lineups_ppg <- lineups_ppg |>
  distinct(game_string, play_per_game, game_str_ppg, .keep_all = TRUE)


# 77.5 average at bats per game is reasonableish
length(unique(lineups_ppg[["game_str_ab"]]))

# Check to make sure all the ball events data has lineup data
# result <- anti_join(df1, df2, by = "id_column") df2 lineups
# all NA game string and ppg so this is not an issue
missing_lineups <- anti_join(ball_events_y1, lineups_ppg, by = "game_str_ppg")

# A strikeout occurs when the at bat (or batter) changes and the batter is not on base in
# next play (all from the lineups table) 
# AND when the last play of the at bat does not have a ball hit into play by the batter (from ball events)
last_plays_of_abs <- lineups_ppg %>% 
  group_by(game_string, at_bat) %>% 
  slice_max(play_per_game, n = 1, with_ties = FALSE) %>% 
  ungroup()

# Ball events for plays that were the last play of the at bat
last_ab_ball_events <- ball_events_y1 %>% 
  inner_join(.,
             last_plays_of_abs,
             by = join_by(game_string, play_per_game, game_str_ppg)) %>% 
  arrange(game_string, play_per_game)


# Keeps all ball events from the last play per game 
# where the ball was not put in play
not_in_play <- last_ab_ball_events %>% 
  group_by(game_string, at_bat, play_per_game) %>% 
  # no ball in play
  filter(!any(ball_eventcode == 4)) %>% 
  mutate(game_str_ppg_not_ip = paste(game_string,
                                     play_per_game,
                                     sep = "_")) %>% 
  ungroup()

# Now we need to filter to one row per play per game with 
# df %>% 
# distinct(column_name) %>% 
# pull(column_name)
# we expect around 35-40% of at bats to not have a ball in play
not_in_play_gsppg <- not_in_play %>% 
  distinct(game_str_ppg_not_ip) %>% 
  pull(game_str_ppg_not_ip)

# this returns 6452 rows. Last play of at bats has 19317 obsv 
# That is 33.4 % of at bats not ending in ball in play - very reasonable


# Now we take plays from the not in play dataframe where the 
# next play in the lineups dataframe does not have that player on base.
# ISSUES:
# Probably counting bases loaded walks here that ended the game as strikeouts (Rare)
      # This is not a big issue for this project which is focused on starting pitchers
# also probably not counting dropped third strikes where the batter got on base.
plays_no_game_state_change <- last_plays_of_abs %>%
  arrange(game_string, play_per_game) %>% 
  filter(  (batter != lead(on_1b)) 
           & (batter != lead(on_2b)) 
           & (batter != lead(on_3b)) 
  ) %>% 
  mutate(game_str_ppg = paste(game_string,
                              play_per_game,
                              sep = "_"))

# 4355 is very reasonable for about 19k at bats. 

strikeouts <- plays_no_game_state_change %>% 
  filter(game_str_ppg %in% not_in_play_gsppg)

# Find pitcher that had most strikeouts in one game
pitcher_ks_per_game <- strikeouts %>% 
  group_by(game_string, pitcher) %>% 
  summarize(strikeouts = n())

# Static helpers used for every game

y_grid <- c(50, 45, 40, 35, 30, 25, 23.5, 20, 15, 10, 5, 0)

get_position_at_y <- function(ball_pos_df, target_y) {
  ball_pos_df <- ball_pos_df[order(ball_pos_df$ball_position_y), ]
  
  ball_pos_df <- ball_pos_df %>% 
    filter(
      !is.na(ball_pos_df$ball_position_x) &
        !is.na(ball_pos_df$ball_position_y) &
        !is.na(ball_pos_df$ball_position_z) &
        !is.na(ball_pos_df$timestamp)
    )
  # browser()
  
  # If fewer than 2 rows, interpolation is not possible
  if (nrow(ball_pos_df) < 2) {
    return(data.frame(
      target_y = target_y,
      x = NA_real_,
      z = NA_real_,
      timestamp = NA_real_
    ))
  }
  
  # if target outside observed y range, NA
  if (target_y < min(ball_pos_df$ball_position_y, na.rm = TRUE) ||
      target_y > max(ball_pos_df$ball_position_y, na.rm = TRUE)) {
    return(data.frame(
      target_y = target_y,
      x = NA_real_,
      z = NA_real_,
      timestamp = NA_real_
    ))
  }
  
  data.frame(
    target_y = target_y,
    # Interpolate horizontal position
    x = approx(# give coordinates of points to be interpolated
      # May also want to try a spline, default is linear.
      x = ball_pos_df$ball_position_y,
      y = ball_pos_df$ball_position_x,
      # interpolate at target_y
      xout = target_y)$y,
    # interpolate vertical position
    z = approx(x = ball_pos_df$ball_position_y, 
               y = ball_pos_df$ball_position_z,
               xout = target_y)$y
    ,
    
    timestamp = approx(
      x = ball_pos_df$ball_position_y,
      y = ball_pos_df$timestamp,
      xout = target_y)$y
  )
}

interpolate_one_pitch <- function(pitch_df)
{
  do.call(
    # r bind to stack the positions at different y positions
    rbind,
    lapply(y_grid, function(y) get_position_at_y(pitch_df, y))
  )
}

# function to determine commit points to calculate early separation vs late break
commit_point_y <- function(pitch_grid_df) {
  #  check for nulls
  d <- pitch_grid_df[!is.na(pitch_grid_df$target_y) & !is.na(pitch_grid_df$timestamp), ]
  # cant have a commit point with less than 2 rows
  if (nrow(d) < 2) return(NA_real_)
  # get timestamp at the minimum target y
  arrival_time <- d$timestamp[which.min(d$target_y)]
  # conisder commit time 175 ms before arrival based on goodeyes article:
  # https://www.goodeyes.com/blog/science-of-seeing-hitting-fastball/
  commit_time  <- arrival_time - 175
  # estimate target y at commit time
  res <- approx(x = d$timestamp, y = d$target_y, xout = commit_time)$y
  if (length(res) == 0) return(NA_real_)
  # return res
  res
}

# function to calculate tunneling for pitcher
run_tunneling_for_game <- function(game_string_input, pitcher_input) {
  
  # filter to requested pitcher and game
  game_Ks <- strikeouts %>%
    filter(game_string == game_string_input, pitcher == pitcher_input)
  
  # filter play per games for our pitcher
  play_per_games_our_pitcher <- lineups_ppg %>%
    filter(game_string == game_string_input,
           game_str_ab %in% game_Ks$game_str_ab)
  
  # if no rows return
  if (nrow(play_per_games_our_pitcher) == 0) return(NULL)
  # 
  # ball_positions_strikeouts <- ball_positions %>%
  #   mutate(game_str_ppg = paste(game_string, play_per_game, sep = "_")) %>%
  #   filter(game_string == game_string_input) %>%
  #   collect()
  
  # as numeric to sort correctly, filter ball positions to our game
  ball_positions_strikeouts <- ball_positions %>%
    mutate(ball_position_x = as.numeric(ball_position_x),
           ball_position_y = as.numeric(ball_position_y),
           ball_position_z = as.numeric(ball_position_z),
           game_str_ppg = paste(game_string,
                                play_per_game,
                                sep = "_")) %>%
    filter(game_string == game_string_input) %>% # "y1_d201_TES_ARN"
    collect()
  
  # take that and filter to the play per games for our pitcher
  ball_pos_during_strikeouts <- ball_positions_strikeouts %>%
    filter(play_per_game %in% play_per_games_our_pitcher$play_per_game) %>%
    mutate(play_per_game = as.integer(play_per_game)) %>%
    left_join(.,
              select(lineups_ppg, game_string, play_per_game, game_str_ppg, at_bat, game_str_ab),
              by = join_by(game_string, play_per_game, game_str_ppg))
  
  # interpolate at y grid
  pitch_grids <- ball_pos_during_strikeouts %>%
    group_by(game_string, game_str_ab, play_per_game) %>%
    group_modify(~ interpolate_one_pitch(.x)) %>%
    ungroup()
  
  # True pitch sequence, from EVERY pitch actually thrown before any filtering has been done yet
  true_pitch_order <- pitch_grids |>
    distinct(game_str_ab, play_per_game) |>
    group_by(game_str_ab) |>
    mutate(pitch_seq = dense_rank(play_per_game)) |>
    ungroup()
  
  # apply commit points 
  commit_points <- pitch_grids |>
    group_by(game_string, game_str_ab, play_per_game) |>
    summarise(commit_y = commit_point_y(pick(everything())),
                     .groups = "drop")
  
  # last pitch of AB was the payoff pitch
  payoff_pitches <- pitch_grids |>
    group_by(game_str_ab) |>
    summarise(payoff_play = max(play_per_game), .groups = "drop")
  
  # join pitch grids (positions at target y's)
  pitch_pairs <- pitch_grids |>
    inner_join(pitch_grids,
                      by = c("game_string", "game_str_ab", "target_y"),
                      suffix = c("_1", "_2"),
                      relationship = "many-to-many") |>
    # join the payoff pitches for each ab
    left_join(payoff_pitches, by = "game_str_ab") |>
    # filter to only max play per game and play per games before that max (no dupes)
    filter(play_per_game_2 == payoff_play,
                  play_per_game_1 <  play_per_game_2) |>
    mutate(
      distance_x  = x_1 - x_2,
      distance_z  = z_1 - z_2,
      distance_xz = sqrt(distance_x^2 + distance_z^2)
    )
  
  # For each ppg, check the flight time
  flight_times <- pitch_grids |>
    group_by(game_str_ab, play_per_game) |>
    summarise(flight_ms = max(timestamp, na.rm = TRUE) - min(timestamp, na.rm = TRUE),
                     .groups = "drop") |>
    filter(flight_ms >= 300, flight_ms <= 650)   # physically plausible pitch flight times only
  
  # join commit points and flight times for pitch 1 and 2
  # use the commit point of the faster pitch
  # evidence shows that hitters react the same for different pitches but then slow the swing down after committing:
  # https://www.ntt-review.jp/archive/ntttechnical.php?contents=ntr201803fa3.html
  pair_boundaries <- pitch_pairs |>
    distinct(game_str_ab, play_per_game_1, play_per_game_2) |>
    left_join(commit_points |> rename(commit_y_1 = commit_y),
                     by = c("game_str_ab", "play_per_game_1" = "play_per_game")) |>
    left_join(commit_points |> rename(commit_y_2 = commit_y),
                     by = c("game_str_ab", "play_per_game_2" = "play_per_game")) |>
    left_join(flight_times |> rename(flight_1 = flight_ms),
                     by = c("game_str_ab", "play_per_game_1" = "play_per_game")) |>
    left_join(flight_times |> rename(flight_2 = flight_ms),
                     by = c("game_str_ab", "play_per_game_2" = "play_per_game")) |>
    mutate(boundary_y = if_else(flight_1 <= flight_2, commit_y_1, commit_y_2))
  
  # calculate tunneling scores for each pair
  tunneling_scores <- pitch_pairs |>
    left_join(pair_boundaries |>
                select(game_str_ab, play_per_game_1, play_per_game_2, boundary_y, flight_1, flight_2),
              by = c("game_str_ab", "play_per_game_1", "play_per_game_2")) |>
    group_by(game_str_ab, play_per_game_1, play_per_game_2) |>
    summarise(
      boundary_y   = first(boundary_y),
      flight_1     = first(flight_1),
      flight_2     = first(flight_2),
      approach_sep = mean(distance_xz[target_y >= boundary_y], na.rm = TRUE),
      break_sep    = mean(distance_xz[target_y <  boundary_y], na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      boundary_flight = if_else(flight_1 <= flight_2, flight_1, flight_2),
      # time into flight that decision had to be made (% of total flight)
      break_prop      = 175 / boundary_flight,
      # time into flight before decision point
      approach_prop   = 1 - break_prop,
      # weight the means by the amount of flight spent
      tunnel_score    = approach_prop * (-approach_sep) + break_prop * (break_sep),
      game_string     = game_string_input,
      pitcher         = pitcher_input
    ) |>
    left_join(true_pitch_order |> rename(seq_1 = pitch_seq),
              by = c("game_str_ab", "play_per_game_1" = "play_per_game")) |>
    left_join(true_pitch_order |> rename(seq_2 = pitch_seq),
              by = c("game_str_ab", "play_per_game_2" = "play_per_game")) |>
    filter(approach_sep < 0.33) |>
    drop_na(tunnel_score)
  
  tunneling_scores
}

# testing
test_result <- run_tunneling_for_game("y1_d201_TES_ARN", "ARN-7290")
nrow(test_result)                                   # expect 42
test_result |> arrange(desc(tunnel_score)) |> head(42)  # expect ~0.987 on top


set.seed(1)
sample_pitcher_games_random <- pitcher_ks_per_game |>
  dplyr::slice_sample(n = 8)

all_tunneling_scores_random <- map2_dfr(
  sample_pitcher_games_random$game_string,
  sample_pitcher_games_random$pitcher,
  run_tunneling_for_game
) |>
  drop_na(tunnel_score)   # cleanup


# ---- memory decay by true pitch sequence ----
all_tunneling_scores_random <- all_tunneling_scores_random |>
  mutate(
    seq_gap              = seq_2 - seq_1,
    decay_lambda          = 0.3,
    decay_weight          = exp(-decay_lambda * (seq_gap - 1)),
    tunnel_score_decayed  = tunnel_score * decay_weight
  )

# ---- percentile -> stat+ ----
all_tunneling_scores_random <- all_tunneling_scores_random |>
  mutate(
    tunnel_percentile = percent_rank(tunnel_score_decayed) * 100,
    tunnel_plus        = tunnel_percentile / 50 * 100
  )

summary(all_tunneling_scores_random$tunnel_plus)



# ---- Distribution of raw tunnel_score, showing the right skew ----

# First, look at the actual range so the zoom choice is deliberate, not guessed
summary(all_tunneling_scores_random$tunnel_score)
quantile(all_tunneling_scores_random$tunnel_score, probs = c(0.01, 0.99, 1))

ggplot(all_tunneling_scores_random, aes(x = tunnel_score)) +
  geom_histogram(bins = 30, fill = "#eb6834", color = "white") +
  # We want to make sure the extreme outliers 99%+ don't skew the distribution here. 
  coord_cartesian(
    xlim = quantile(all_tunneling_scores_random$tunnel_score, probs = c(0.01, 0.99))
  ) +
  labs(x = "tunnel score", y = "count",
       title = "Distribution of tunnel scores") + 
  theme_minimal()
