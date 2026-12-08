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

#count missing valuees in month as a member 
sum(is.na(fitness$months_as_member))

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



# Histogram of months as a member for members who attended, with normal curve
attended_data <- fitness %>% filter(attendance == "Attended")

ggplot(attended_data, aes(x = months_as_member)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 4, boundary = 0,
                 fill = "grey70", colour = "black") +
  stat_function(fun = dnorm,
                args = list(mean = mean(attended_data$months_as_member),
                            sd = sd(attended_data$months_as_member)),
                colour = "red", linewidth = 1) +
  scale_x_continuous(limits = c(0, 160), breaks = seq(0, 160, 20)) +
  labs(title = "Distribution of months as a member: attended",
       subtitle = "Red line = normal curve with the group's mean and SD",
       x = "Months as a member (months)",
       y = "Density") +
  theme_bw()

ggsave("histogram.png", width = 7, height = 5, dpi = 300)


box_plot <- ggplot(fitness, aes(x = attendance, y = months_as_member, fill = attendance)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  scale_y_continuous(limits = c(0, 160), breaks = seq(0, 160, 20)) +
  labs(title = "Months as a member by class attendance",
       subtitle = "White diamond = group mean",
       x = "Attendance at booked class",
       y = "Months as a member (months)",
       fill = "Attendance") +
  theme_bw()

box_plot
ggsave("boxplot.png", plot = box_plot, width = 7, height = 5, dpi = 300)