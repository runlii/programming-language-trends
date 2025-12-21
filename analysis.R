library(readr)
library(dplyr)
library(ggplot2)
data <- read_csv("stack_overflow_data.csv")

# calculate the percentage of R questions in 2020
r_2020 <- data %>%
  filter(year == 2020, tag == "r") %>%          
  mutate(percentage = round(num_questions / year_total * 100, 2)) 

# identify top 5 language tags by total questions (2015–2020)
top5 <- data %>%
  filter(year %in% 2015:2020) %>%
  group_by(tag) %>%
  summarise(total_questions = sum(num_questions), .groups = "drop") %>%
  arrange(desc(total_questions)) %>%
  slice_head(n = 5)

# extract tag names 
highest_tags <- top5 %>%
	pull(tag)

# visualize the top 5 tags
ggplot(top5, aes(x = reorder(tag, total_questions), y = total_questions, fill = tag)) +
  geom_col() +
  scale_fill_viridis_d(option = "D") +
  coord_flip() +
  labs(x = NULL, y = "Total questions (2015–2020)", title = "Top 5 language tags on Stack Overflow")
