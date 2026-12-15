# 7COM1079 Group 04 - dataset ds071 (fitness_class_2212.csv)
# Research question: Is there a difference in the median months as a member
#   between members who attended a booked class and members who did not attend?
# H0: There is no difference in the median months as a member between the two groups.
# H1: There is a difference in the median months as a member between the two groups.
# To run: keep fitness_class_2212.csv in the same folder as this script,
#   then run the whole script from the top. Packages used: tidyverse and base R only.

#import libraries
library(tidyverse)

#load csv file
fitness <- read_csv("fitness_class_2212.csv")

#view data
glimpse(fitness)

#added attendance column to make visualisation more intuitive
fitness <- fitness %>%
  mutate(attendance = factor(if_else(attended == 1, "Attended", "Did not attend"),
                             levels = c("Attended", "Did not attend")))

#show how many bookings are in each group
fitness %>% count(attendance)

#count missing values in months as a member and in attended
sum(is.na(fitness$months_as_member))
sum(is.na(fitness$attended))

#Descriptive Statistics
fitness %>%
  group_by(attendance) %>%
  summarise(n = n(),
            mean = mean(months_as_member),
            sd = sd(months_as_member),
            median = median(months_as_member),
            q1 = quantile(months_as_member, 0.25),
            q3 = quantile(months_as_member, 0.75),
            min = min(months_as_member),
            max = max(months_as_member))

# Boxplot of months as a member by attendance (main plot)
box_plot <- ggplot(fitness, aes(x = attendance, y = months_as_member, fill = attendance)) +
  geom_boxplot() +
  scale_y_continuous(limits = c(0, 160), breaks = seq(0, 160, 20)) +
  labs(title = "Months as a member by class attendance",
       subtitle = "Thick line in each box = group median",
       x = "Attendance at booked class",
       y = "Months as a member") +
  theme_bw() +
  theme(legend.position = "none")

box_plot
ggsave("boxplot.png", plot = box_plot, width = 7, height = 5, dpi = 300)

# Histogram of months as a member for members who attended, with normal curve
attended_data <- fitness %>% filter(attendance == "Attended")

hist_attended <- ggplot(attended_data, aes(x = months_as_member)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 4, boundary = 0,
                 fill = "grey70", colour = "black") +
  stat_function(fun = dnorm,
                args = list(mean = mean(attended_data$months_as_member),
                            sd = sd(attended_data$months_as_member)),
                colour = "red", linewidth = 1) +
  scale_x_continuous(limits = c(0, 160), breaks = seq(0, 160, 20)) +
  labs(title = "Distribution of months as a member: attended",
       subtitle = "Red line = normal curve with the group's mean and SD",
       x = "Months as a member",
       y = "Density") +
  theme_bw()

hist_attended
ggsave("hist_attended.png", plot = hist_attended, width = 7, height = 5, dpi = 300)

# Histogram of months as a member for members who did not attend, with normal curve
not_attended_data <- fitness %>% filter(attendance == "Did not attend")

hist_not_attended <- ggplot(not_attended_data, aes(x = months_as_member)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 4, boundary = 0,
                 fill = "grey70", colour = "black") +
  stat_function(fun = dnorm,
                args = list(mean = mean(not_attended_data$months_as_member),
                            sd = sd(not_attended_data$months_as_member)),
                colour = "red", linewidth = 1) +
  scale_x_continuous(limits = c(0, 160), breaks = seq(0, 160, 20)) +
  labs(title = "Distribution of months as a member: did not attend",
       subtitle = "Red line = normal curve with the group's mean and SD",
       x = "Months as a member",
       y = "Density") +
  theme_bw()

hist_not_attended
ggsave("hist_not_attended.png", plot = hist_not_attended, width = 7, height = 5, dpi = 300)

# Mann-Whitney U / Wilcoxon rank-sum test: compares medians,
# as the histograms show the data is not normally distributed.
# The two groups contain different bookings (independent), so the test is not paired.
wilcox.test(months_as_member ~ attendance, data = fitness,
            alternative = "two.sided", exact = FALSE)
# Decision: p < 0.001 is below 0.05, so reject H0 - the medians differ
# (attended median = 20 months, did not attend median = 10 months).
