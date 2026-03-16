batAvg <- c(0.303,0.3,0.283,0.259,0.248)
position <- c("third base", "first base", "right field", "second base", "short stop")
gamesPlayed <- c(160,159,82,156,160)
players <- c("Riley", "Freeman", "Acuna", "Albies", "Sawnson")
names(gamesPlayed) <- players
print(gamesPlayed)
hiAvg <- batAvg >= 0.3
names(hiAvg) <- players
print(hiAvg)
braves <- matrix(c(position, batAvg, gamesPlayed), byrow = FALSE, nrow=5)
rownames(braves) <- players
colnames(braves) <- c("Position", "Batting Average", "Games Played")
print(braves)
print(braves[gamesPlayed>=120,])
print(braves[2,])
print(braves[batAvg < 0.3, 2:3])
names(position) <- players
facPos <- factor(position, levels = c("third base", "second base", "short stop", "first base", "right field"))
print(facPos)
df <- data.frame(Player = players, Position = position)
print(df)
