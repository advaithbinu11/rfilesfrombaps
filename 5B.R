install.packages("fivethirtyeight")
library(fivethirtyeight)
library(dplyr)
?candy_rankings
cr <- candy_rankings
summarize(filter(cr, peanutyalmondy == TRUE), mean(winpercent))
summarize(filter(cr, peanutyalmondy == FALSE), mean(winpercent))
cr %>%
  group_by(peanutyalmondy) %>%
  summarize(meanPrice = mean(pricepercent, na.rm = TRUE))
peaAlm <- cr %>%
  filter(peanutyalmondy == TRUE)
plot(factor(peaAlm$nougat))
cr <- cr %>%
  mutate(sugarCat = cut(sugarpercent,
                        breaks = c(0, 0.33, 0.67, 1),
                        labels = c("low", "medium", "high")))
plot(factor(cr$sugarCat))

small <- cr %>%
  select(chocolate, caramel, peanutyalmondy, crispedricewafer, contains("percent"))
small <- small %>%
  arrange(caramel, desc(pricepercent))
crR<- select(cr, contains("Reese's"))
cr <- mutate(cr, winPctCat = cut(winpercent,
                                 breaks = c(0, 50, 100),
                                 labels = c("losers ", "winners")))
crFilP <- cr %>%
  filter(peanutyalmondy == TRUE | chocolate == TRUE)
cr %>%
  group_by(chocolate) %>%
  summarize(meanPrice = mean(pricepercent, na.rm = TRUE),
            meanSugar = mean(sugarpercent, na.rm = TRUE))
cr %>%
  group_by(fruity) %>%
  summarize(meanWin = mean(winpercent, na.rm = TRUE))


