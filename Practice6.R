library(dplyr)
library(ggplot2)
library(openintro)
mariokart <- mariokart
?mariokart
mariokart %>% head(10)
mariokart %>% ggplot(aes(x = stock_photo)) + geom_bar( fill = "lightblue")+ labs(x = "Stock Photo Present?", y = "Frequency", title = "Graph #1") +theme_minimal()+theme(plot.title = element_text(hjust=0.45))
mariokart %>% ggplot(aes(x = duration)) + geom_bar(aes(y = stat(count) / sum(count)),col = "grey", fill = "tomato")+labs(x = "Duration", y = "Percent", title = "Graph #2")+scale_x_continuous(limits = c(0,11), breaks = seq(1,12,2))+theme_minimal()+theme(plot.title = element_text(hjust=0.45))
mariokart %>%
  ggplot(aes(x = factor(cond), fill = factor(n_bids))) +
  geom_bar(col = "black", position = "fill")  +
  theme_classic() +
  theme(legend.position = "bottom") +
    labs(x = "Condition", y = "Percent", fill = "Smoking Status        ")
mariokart %>% d
  ggplot(aes(x = factor(duration), fill = factor(n_bids))) +
  geom_bar(position = "fill") +
  scale_fill_viridis_d() +
  theme_classic(base_size = 16, base_family = "Palatino") +
  theme(legend.position = "bottom",
        legend.title = element_blank()) +
  labs(x = "Duration", y = "Proportion", title = "Proportion of Total PR by Duration")
# scale_fill_manual(values = c("red", “yellow”, “blue”))
#