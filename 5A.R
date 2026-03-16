install.packages("fivethirtyeight")
library(fivethirtyeight)
install.packages("dplyr")
library(dplyr)
?college_recent_grads
grads <- college_recent_grads
grads_small <- select(grads, rank, major, total, men, women, median, unemployment_rate)
last_three <- college_recent_grads %>%
  select(low_wage_jobs, full_time_year_round, sharewomen)
gradsLarge <- filter(grads, total > 10000)

# 11. Unemployment > 10% and more women than men
gradsLarge <- filter(unemployment_rate > 0.10, women > men)

# 12. Engineering majors
engineers <- grads %>%
  filter(str_detect(major, "Engineering"))

# Part Two

# 13. Sort ascending by unemployment rate and number of women
grads_sorted_asc <- grads %>%
  arrange(unemployment_rate, women)

# 14. Sort descending by unemployment rate and ascending by number of women
grads_sorted_desc <- grads %>%
  arrange(desc(unemployment_rate), women)

# 15. Add percent women and unemployment percent
grads <- grads %>%
  mutate(percent_women = (women / total) * 100,
         unemployment_percent = unemployment_rate * 100)

# 16. Add salary category variable
grads <- grads %>%
  mutate(salary_level = cut(median,
                            breaks = c(0, 40000, 60000, Inf),
                            labels = c("low", "medium", "high")))

# 17. Mean unemployment by salary category
grads %>%
  group_by(salary_level) %>%
  summarize(mean_unemployment = mean(unemployment_rate, na.rm = TRUE))

# Part Three

# Reassign full dataset to grads
grads <- college_recent_grads

# 18. Engineering majors with more than 10,000 graduates
eng_large <- grads %>%
  filter(str_detect(major, "Engineering"), total > 10000)

# 19. Majors with at least 5000 graduates, last three variables, sorted by low_wage_jobs
lowwage <- grads %>%
  filter(total >= 5000) %>%
  select((ncol(.)-2):ncol(.)) %>%
  arrange(low_wage_jobs)

head(lowwage, 10)  # print first 10 rows

# 20. Categorize sharewomen and mean median salary
grads %>%
  filter(!is.na(sharewomen)) %>%
  mutate(share_category = case_when(
    sharewomen <= 0.33 ~ "low",
    sharewomen <= 0.67 ~ "med",
    TRUE ~ "high"
  )) %>%
  group_by(share_category) %>%
  summarize(mean_median_salary = mean(median, na.rm = TRUE))

# 21. Example of your own question: average median salary for majors with unemployment <5% and sharewomen > 40%
grads %>%
  filter(unemployment_rate < 0.05, sharewomen > 0.40) %>%
  summarize(avg_median_salary = mean(median, na.rm = TRUE))