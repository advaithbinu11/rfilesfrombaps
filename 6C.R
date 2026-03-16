library(dplyr)
library(ggplot2)
library(openintro)
mariokart <- mariokart
mariokart %>% arrange(desc(total_pr)) %>% head(10)
mariokart %>%
  ggplot(aes(x = stock_photo)) +
  geom_bar(fill = "skyblue", col = "blue") +
  labs(title = "Stock Photo Usage in MarioKart eBay Listings",
       x = "Stock Photo Included?",
       y = "Count")
mariokart %>%
  ggplot(aes(x = cond, fill = stock_photo)) +
  geom_bar(aes(y = 100*(..count..)/sum(..count..)), fill = "red") +
  labs(title = "Stock Photo Usage by Condition of MarioKart Games",
       x = "Condition (New or Used)",
       y = "Proportion",
       fill = "Stock Photo") 
mariokart %>%
  mutate(wheels = factor(wheels)) %>%
  ggplot(aes(x = " ", fill = wheels)) +
  geom_bar(col = "black") +
  coord_polar("y") +
  labs(title = "Distribution of Wheels in MarioKart Listings",
       fill = "Number of Wheels")
mariokart %>%
  ggplot(aes(x = total_pr)) +
  geom_histogram(binwidth = 5, boundary = 0, closed = "left",
                 col = "black", fill = "green") +
  labs(title = "Total Price Paid for MarioKart Games",
       x = "Total Price ($)",
       y = "Count")
mariokart %>%
  filter(total_pr <= 100) %>%
  ggplot(aes(x = total_pr, y = cond, fill = cond)) +
  geom_boxplot() +
  labs(title = "Total Price of MarioKart Games by Condition",
       x = "Total Price ($)",
       y = "Condition")
mariokart %>%
  filter(total_pr <= 100) %>%
  ggplot(aes(x = wheels, y = total_pr, col = cond)) +
  geom_point() +
  labs(title = "Total Price vs Number of Wheels in MarioKart Listings",
       x = "Number of Wheels",
       y = "Total Price ($)",
       color = "Condition")
