install.packages("fivethirtyeight")
library(dplyr)
install.packages("stringr")
library(stringr)
library(fivethirtyeight)
?classic_rock_song_list
rock <- classic_rock_song_list
# bbq = Boston, The Beatles and Queen
attach(rock)
bbq <- filter(rock, artist == "Boston"|artist == "The Beatles"|artist == "Queen")
bbq <- rock %>%
  filter(artist == "Boston" | artist == "The Beatles" | artist == "Queen")
pcnts <- select(rock, contains("playcount"))
pcnts <- rock %>%  select(contains("playcount"))
chic <- subset(rock, artist=="Chicago")
chichNew <- arrange(chic, desc(playcount), release_year)
head(chichNew)
bunchOfDavids <- rock %>%
  filter(str_detect(artist, "David")) %>%
  arrange(desc(release_year))
head(bunchOfDavids)
plays_by_years <- rock %>%
  group_by(has_year) %>%
  summarise(avg_plays = mean(playcount, na.rm = TRUE))
head(plays_by_years)
eagles <- rock %>% filter(artist == "Eagles")
eagles_songs <- eagles %>%
  mutate(percent_of_total_plays = (playcount / sum(playcount)) * 100)
head(eagles_songs)
hist(eagles_songs$percent_of_total_plays,col = "red")
rock <- rock %>%
  mutate(play_category = cut(playcount,
                             breaks = c(0, 35, 70, 105,Inf),
                             labels = c("very little", "little", "some", "a lot"),
                             right = FALSE))
plot(factor(rock$play_category))
