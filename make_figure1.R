## Builds images/booker_shot.png (Figure 1 of the module): Devin Booker's
## buzzer-beater against the Clippers on August 4, 2020, plotted at its
## recorded coordinates. Run from this folder: Rscript make_figure1.R
source("court_helpers.R")
shots <- read.csv("data/nba_shots_2019_20.csv")
# Booker's last field goal of the game is the game-winner
b <- shots[shots$game_id == "202008040LAC" & shots$player == "Devin Booker" &
             shots$quarter == 4, ]
b <- b[nrow(b), ]
stopifnot(b$made == 1)

png("images/booker_shot.png", width = 1000, height = 740, res = 200)
par(mar = c(0, 0, 0, 0))
new_court()
draw_court("grey35")
segments(0, 0, b$x, b$y, lty = 2, col = "grey55")
points(b$x, b$y, pch = 16, cex = 1.6, col = "#C8102E")
text(b$x - 10, b$y - 5, adj = 0, cex = 0.8,
     sprintf("x = %.1f ft, y = %.1f ft\ndistance = %.1f ft\nmade = %d",
             b$x, b$y, b$distance, b$made))
text(0, -3.4, "rim at (0, 0)", cex = 0.65, col = "grey35")
invisible(dev.off())
