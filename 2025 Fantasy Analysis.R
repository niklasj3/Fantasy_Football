library(tidyverse)
library(nflverse)
library(xlsx)
# steps: set up pick position difference
# run code
# be sure to use i_drafted and drafted
# before real drafts, need ranking and updated ADPS

# important to note that in the final pick comparison table for last ADP before rows, the pick_pt_diff is the alternative to
# the pick pt diff for the row where current
# so current should be read as safe/most likely point gain
# and last adp before is slightly lower if that player falls
# here enter the difference between first/second, and second/third round picks
position_difference <- c(2, 16)


three_year_stats <- load_player_stats(seasons = c(2021, 2022, 2023), stat_type = c("offense"))

three_year_stats <- three_year_stats %>%
  select(-headshot_url)

#ppfd impact--------------------------------------------------------------------------------------------------------------------------


qb_stats <- three_year_stats %>%
  filter(position == "QB") %>%
  group_by(player_id, player_name, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
         0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
         0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
         -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
         total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                              0.1 * total_rushing_yds, 6 * total_rushing_tds,
                              0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                              -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd) %>% 
  ungroup()

rb_stats <- three_year_stats %>%
  filter(position == "RB") %>%
  group_by(player_id, player_name, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd)  %>% 
  ungroup()


wr_stats <- three_year_stats %>%
  filter(position == "WR") %>%
  group_by(player_id, player_name, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd)  %>% 
  ungroup()


te_stats <- three_year_stats %>%
  filter(position == "TE") %>%
  group_by(player_id, player_name, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd)  %>% 
  ungroup()

all_stats <- three_year_stats %>%
  filter(position %in% c("QB", "WR", "RB", "TE")) %>%
  group_by(player_id, player_name, position, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd_overall = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd_overall = row_number()) %>%
  ungroup() %>%
  group_by() %>%
  group_by(season, position) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd_position = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd_position = row_number()) %>%
  ungroup() %>%
  arrange(desc(season), rank_fd_overall)

reference_list <- all_stats %>%
  filter(position %in% c("QB", "WR", "RB", "TE"),
         season == 2023) %>%
  select(player_name, position, season, total_fp, rank_fd_position, rank_fd_overall) %>%
  rename(season_total_fantasy_points = total_fp, 
          position_rank = rank_fd_position,
          overall_rank = rank_fd_overall) %>%
  mutate(position_rank = paste0(position, position_rank))

stat_list_path <- "C:/Rstudio/Outputs/NFL Fantasy/2023 Point Leaders PPFD.xlsx"

all_stats_analysis <- all_stats %>%
  ungroup() %>%
  filter(position %in% c("QB", "WR", "RB")) %>%
  filter(rank_fd_overall > 300 & rank_no_fd_overall > 300) %>%
  mutate(rank_gain = rank_no_fd_overall - rank_fd_overall) %>%
  group_by(position) %>%
  summarize(total_rank_gain = sum(rank_gain),
            avg_rank_gain = mean(rank_gain))

flex_stats <- three_year_stats %>%
  filter(position == "WR" | position == "RB" | position == "TE") %>%
  group_by(player_id, player_name, position, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd)  %>% 
  ungroup()

flex_stats_analysis <- flex_stats %>%
  ungroup() %>%
  mutate(rank_gain = rank_no_fd - rank_fd) %>%
  group_by(position) %>%
  summarize(total_rank_gain = sum(rank_gain),
            avg_rank_gain = mean(rank_gain))


wr_rb_stats <- three_year_stats %>%
  filter(position == "WR" | position == "RB") %>%
  group_by(player_id, player_name, position, season) %>%
  summarize(total_passing_yards = sum(passing_yards),
            total_passing_tds = sum(passing_tds),
            total_passing_fds = sum(passing_first_downs),
            total_rushing_yds = sum(rushing_yards),
            total_rushing_tds = sum(rushing_tds),
            total_rushings_fds = sum(rushing_first_downs),
            total_receiving_yds = sum(receiving_yards),
            total_receiving_tds = sum(receiving_tds),
            total_receiving_fds = sum(receiving_first_downs),
            total_receptions = sum(receptions),
            total_int = sum(interceptions),
            total_fumbles_lost = sum(rushing_fumbles_lost, sack_fumbles_lost, receiving_fumbles_lost),
            sum_twopt = sum(passing_2pt_conversions, rushing_2pt_conversions, receiving_fumbles_lost)) %>%
  group_by(across(player_id:sum_twopt)) %>%
  summarize(total_fp =  sum(0.04 * total_passing_yards, 4 * total_passing_tds, 0.2 * total_passing_fds, 
                            0.1 * total_rushing_yds, 6 * total_rushing_tds, 0.5 * total_rushings_fds, 
                            0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receiving_fds, 0.5 * total_receptions,
                            -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE),
            total_fp_no_fd = sum(0.04 * total_passing_yards, 4 * total_passing_tds, 
                                 0.1 * total_rushing_yds, 6 * total_rushing_tds,
                                 0.1 * total_receiving_yds, 6 * total_receiving_tds, 0.5 * total_receptions,
                                 -2 * total_int, -2 * total_fumbles_lost, 2 * sum_twopt, na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(season) %>%
  arrange(desc(total_fp)) %>%
  mutate(rank_fd = row_number()) %>%
  arrange(desc(total_fp_no_fd)) %>%
  mutate(rank_no_fd = row_number()) %>%
  arrange(desc(season), rank_fd)  %>% 
  ungroup()

wr_rb_stats_analysis <- wr_rb_stats %>%
  ungroup() %>%
  mutate(rank_gain = rank_no_fd - rank_fd) %>%
  filter(rank_fd > 250 & rank_no_fd > 250) %>%
  group_by(position) %>%
  summarize(total_rank_gain = sum(rank_gain),
            avg_rank_gain = mean(rank_gain))



# future_year_prediction_analysis -------------------------------------------------------------------------------------------------

# ideas:
# first approach would be simple, to average points at a position then rank to find point difference
# would then make decisions based on that
# second approach would be try to predict future points for individual players based on previous statistics
# could add various stats available in package to try to create a model predicting future performance
# rank or fantasy points as dependent variable and previous years stats as independent variables
# maybe could try to create a couple independent variables too


average_points_by_position <- all_stats %>%
  filter(position %in% c("QB", "WR", "RB", "TE")) %>%
  group_by(position, rank_fd_position) %>%
  summarise(average_points = mean(total_fp))

overall_fp_rank_avg <- average_points_by_position %>%
  ungroup() %>%
  arrange(desc(average_points)) %>%
  mutate(overall_points_rank = row_number())

pos_point_differential <- overall_fp_rank_avg %>%
  arrange(average_points) %>%
  group_by(position) %>%
  mutate(pos_pt_diff = as.numeric(average_points - lag(average_points, default = first(average_points)))) %>%
  arrange(desc(average_points)) %>%
  mutate(pos_rnk = paste0(position, row_number()))

differential_gaps <- pos_point_differential %>%
  arrange(desc(pos_pt_diff))

qb_average_stats <- average_points_by_position %>%
  ungroup() %>%
  filter(position == "QB", rank_fd_position < 32)

rb_average_stats <- average_points_by_position %>%
  ungroup() %>%
  filter(position == "RB", rank_fd_position < 60)

wr_average_stats <- average_points_by_position %>%
  ungroup() %>%
  filter(position == "WR", rank_fd_position < 80)

te_average_stats <- average_points_by_position %>%
  ungroup() %>%
  filter(position == "TE", rank_fd_position < 40)

# qb_avg_pts_graph <- ggplot(qb_average_stats, aes(x=rank_fd_position, y=average_points)) +
#   geom_point()
# 
# wr_avg_pts_graph <- ggplot(wr_average_stats, aes(x=rank_fd_position, y=average_points)) +
#   geom_point()
# 
# rb_avg_pts_graph <- ggplot(rb_average_stats, aes(x=rank_fd_position, y=average_points)) +
#   geom_point()
# 
# te_avg_pts_graph <- ggplot(te_average_stats, aes(x=rank_fd_position, y=average_points)) +
#   geom_point()


qb_pt_diff <- pos_point_differential %>%
  ungroup() %>%
  filter(position == "QB", rank_fd_position < 32)

rb_pt_diff <- pos_point_differential %>%
  ungroup() %>%
  filter(position == "RB", rank_fd_position < 60)

wr_pt_diff <- pos_point_differential %>%
  ungroup() %>%
  filter(position == "WR", rank_fd_position < 80)

te_pt_diff <- pos_point_differential %>%
  ungroup() %>%
  filter(position == "TE", rank_fd_position < 40)

# qb_pt_diff_graph <- ggplot(qb_pt_diff, aes(x=rank_fd_position, y=pos_pt_diff)) +
#   geom_point()
# 
# wr_pt_diff_graph <- ggplot(wr_pt_diff, aes(x=rank_fd_position, y=pos_pt_diff)) +
#   geom_point()
# 
# rb_pt_diff_graph <- ggplot(rb_pt_diff, aes(x=rank_fd_position, y=pos_pt_diff)) +
#   geom_point()
# 
# te_pt_diff_graph <- ggplot(te_pt_diff, aes(x=rank_fd_position, y=pos_pt_diff)) +
#   geom_point()


rankings_adp_data <- read.xlsx("C:/Rstudio/Inputs/NFL Fantasy/NFL Ranks and ADP.xlsx", sheetIndex = 1)
colnames(rankings_adp_data) <- tolower(str_replace_all(colnames(rankings_adp_data), " ", "_"))

rankings_adp <- rankings_adp_data %>%
  rename(position = pos,
         underdog_adp = underdog,
         sleeper_adp = sleeper,
         overall_rank = rank) %>%
  group_by(position) %>%
  mutate(pos_rank_num = row_number()) %>%
  ungroup() %>%
  mutate(pos_rnk = paste0(position, pos_rank_num)) %>%
  select(-team, -position, -pos_rank_num)

current_draft_board <- pos_point_differential %>%
  left_join(rankings_adp, by = c("pos_rnk" = "pos_rnk"))

current_pick_number <- 1


drafted <- function(drafted_player){

test_board <- current_draft_board

current_draft_board <- subset(current_draft_board, player_name != drafted_player)
assign('current_draft_board', current_draft_board,envir=.GlobalEnv)

if(nrow(test_board) != nrow(current_draft_board)){
current_pick_number <- current_pick_number + 1} else{
  print("PLAYER NOT REMOVED")
  current_pick_number <- current_pick_number
}

assign('current_pick_number', current_pick_number, envir=.GlobalEnv)

}

my_team <- tibble()

i_drafted <- function(drafted_player){
  
  test_board <- current_draft_board
  
  my_picked_player <- current_draft_board %>%
    filter(player_name == drafted_player) 
  
  my_team <- rbind(my_team, my_picked_player)
  assign('my_team', my_team,envir=.GlobalEnv)
  
  current_draft_board <- subset(current_draft_board, player_name != drafted_player)
  assign('current_draft_board', current_draft_board,envir=.GlobalEnv)
  
  if(nrow(test_board) != nrow(current_draft_board)){
    current_pick_number <- current_pick_number + 1} else{
      print("PLAYER NOT REMOVED")
      current_pick_number <- current_pick_number
    }
  
  assign('current_pick_number', current_pick_number, envir=.GlobalEnv)
  
}

# player draft recommendations
# would like to return a list; one primary rec, and one each at QB, WR, RB, TE
# also include estimate of next player available at each position and point diff between them

pick_gap <- position_difference[1]

pick_rec <- function(){


  current_pick_by_pos <- current_draft_board %>%
    group_by(position) %>%
    filter(average_points == max(average_points)) %>% 
    mutate(pick_type = "current")

  next_pick_number <- current_pick_number + pick_gap
  
  next_pick_by_pos <- current_draft_board %>%
    group_by(position) %>%
    filter(underdog_adp > next_pick_number) %>%
    group_by(position) %>%
    filter(average_points == max(average_points)) %>% 
    mutate(pick_type = "first ADP after")
  
  steal_pick_by_pos <- current_draft_board %>%
    group_by(position) %>%
    filter(underdog_adp < next_pick_number) %>%
    group_by(position) %>%
    filter(average_points == min(average_points)) %>% 
    mutate(pick_type = "last ADP before")

pick_comparison_table_after <-  rbind(current_pick_by_pos, next_pick_by_pos)

pick_comparison_after <- pick_comparison_table_after %>%
  arrange(position, average_points) %>%
  mutate(pick_pt_diff = as.numeric(average_points - lag(average_points, default = first(average_points))))

pick_comparison_table_before <-  rbind(current_pick_by_pos, steal_pick_by_pos)

pick_comparison_before <- pick_comparison_table_before %>%
  arrange(position, desc(average_points)) %>%
  mutate(pick_pt_diff = -as.numeric(average_points - lag(average_points, default = first(average_points))))

pick_comparison_before_for_addition_to_table <- pick_comparison_before %>%
  filter(pick_type == "last ADP before")

final_pick_comparison_table <- rbind(pick_comparison_after, pick_comparison_before_for_addition_to_table) %>%
  arrange(position, desc(average_points)) %>%
  mutate(next_pick = next_pick_number)

my_team_positions <- unique(my_team$position)

pick_rec <- pick_comparison_after %>%
  ungroup() %>%
  group_by(position) %>%
  mutate(filter_position = if_else((position == "QB" | position =="TE") & any(my_team_positions == position), "Y", "N")) %>% 
  ungroup() %>%
  filter(filter_position != "Y") %>%
  filter(pick_pt_diff == max(pick_pt_diff)) %>%
  select(player_name, pick_pt_diff)

if(pick_gap == position_difference[1]){
  pick_gap <- position_difference[2]
  assign('pick_gap', pick_gap, envir=.GlobalEnv)
} else if (pick_gap == position_difference[2]){
  pick_gap <- position_difference[1]
  assign('pick_gap', pick_gap, envir=.GlobalEnv)
} else {
  print("error: pick diff does not match")
}

print(pick_rec)
view(final_pick_comparison_table)
  
}

nflreadr::clear_cache()
