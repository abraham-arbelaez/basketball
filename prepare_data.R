## Builds data/nba_shots_2019_20.csv for the SCORE module from the raw
## basketball-reference shot charts used in "Space Jammed" (same cleaning as
## Research/bball/paper_analysis.R). Instructors only: students never run this.
suppressPackageStartupMessages(library(tidyverse))
src <- "/Users/abrahamarbelaez/Library/CloudStorage/OneDrive-KansasStateUniversity/Research/bball"
raw <- read.csv(file.path(src, "shots-2019.csv"))[, -1]
m <- str_match(raw$play, "<br>(.+?) (made|missed) ([23])-pointer from (\\d+) ft")
stopifnot(!anyNA(m[, 1]))
# The raw `quarter` column restarts at 1 in overtime, so read the period from
# the play text instead: quarters 1-4, then 5, 6, ... for overtimes 1, 2, ...
per <- str_match(raw$play, "^(\\d)(?:st|nd|rd|th) (quarter|overtime)")
stopifnot(!anyNA(per[, 1]))
raw$quarter <- ifelse(per[, 3] == "quarter", 0, 4) + as.integer(per[, 2])
shots <- raw %>% transmute(game_id, team, quarter,
  player = m[, 2], made = as.integer(m[, 3] == "made"), shot_value = as.integer(m[, 4]),
  dist_pbp = as.integer(m[, 5]),
  xraw = as.numeric(sub("px", "", x)) / 10, yraw = as.numeric(sub("px", "", y)) / 10)
ok <- shots$dist_pbp < 30
rim <- optim(c(5, 25), function(p)
  sum((sqrt((shots$xraw[ok] - p[1])^2 + (shots$yraw[ok] - p[2])^2) - shots$dist_pbp[ok])^2))$par
name_fix <- c("J.J. Redick" = "JJ Redick", "Danuel House" = "Danuel House Jr.",
  "Sviatoslav Mykhailiuk" = "Svi Mykhailiuk", "James Ennis" = "James Ennis III",
  "Otto Porter" = "Otto Porter Jr.", "Marko Guduric" = "Marko Gudurić",
  "Juan Hernangómez" = "Juancho Hernangómez", "Enes Kanter" = "Enes Freedom",
  "Charlie Brown" = "Charlie Brown Jr.", "Nicolas Claxton" = "Nic Claxton",
  "Lonnie Walker" = "Lonnie Walker IV", "Wesley Iwundu" = "Wes Iwundu")
players <- read_csv(file.path(src, "players.csv"), show_col_types = FALSE) %>% select(Player, Pos)
out <- shots %>%
  mutate(x = round(yraw - rim[2], 2) + 0, y = round(xraw - rim[1], 2) + 0) %>%
  filter(y <= 41.75, abs(x) <= 25, y >= -5.25) %>%
  mutate(player_std = coalesce(name_fix[player], player)) %>%
  left_join(players, by = c("player_std" = "Player")) %>%
  transmute(game_id, team, quarter, player, position = Pos, x, y,
            distance = round(sqrt(x^2 + y^2), 2), shot_value, made)
stopifnot(!anyNA(out$position))
write_csv(out, "data/nba_shots_2019_20.csv")
cat(nrow(out), "shots;", n_distinct(out$game_id), "games\n")
