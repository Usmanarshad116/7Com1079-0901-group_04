
library(tidyverse)

fitness_raw <- read_csv("fitness_class_2212.csv",
                        col_types = cols(.default = col_character()))

fitness_raw %>% count(attended)

fitness <- fitness_raw %>%
  mutate(attended = if_else(attended == "-0", "0", attended),
         attendance = factor(if_else(attended == "1", "Attended", "Did not attend"),
                             levels = c("Attended", "Did not attend")),
         months_as_member = as.numeric(months_as_member)) %>%
  select(booking_id, attendance, months_as_member)

fitness %>% count(attendance)
sum(is.na(fitness$months_as_member))
sum(is.na(fitness$attendance))

descriptives <- fitness %>%
  group_by(attendance) %>%
  summarise(n      = n(),
            mean   = mean(months_as_member),
            sd     = sd(months_as_member),
            median = median(months_as_member),
            q1     = quantile(months_as_member, 0.25),
            q3     = quantile(months_as_member, 0.75),
            min    = min(months_as_member),
            max    = max(months_as_member))
print(descriptives)

axis_max <- 160

box_plot <- ggplot(fitness, aes(x = attendance, y = months_as_member,
                                fill = attendance)) +
  geom_boxplot(width = 0.5, outlier.alpha = 0.4) +
  stat_summary(aes(shape = "Group mean"), fun = mean, geom = "point",
               size = 3, fill = "white", colour = "black") +
  scale_y_continuous(limits = c(0, axis_max), breaks = seq(0, axis_max, 20)) +
  scale_fill_manual(values = c("Attended" = "#4C9BE8",
                               "Did not attend" = "#F2A541")) +
  scale_shape_manual(values = c("Group mean" = 23)) +
  labs(title = "Months as a member by attendance at a booked fitness class",
       subtitle = "Box = interquartile range, line = median, points = outliers (n = 1,500 bookings)",
       x = "Attendance at booked class",
       y = "Membership length (months)",
       fill = "Attendance",
       shape = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

print(box_plot)
ggsave("figure1_boxplot.png", plot = box_plot, width = 7, height = 5, dpi = 300)

normal_curves <- descriptives %>%
  select(attendance, mean, sd) %>%
  crossing(months_as_member = seq(0, axis_max, by = 0.5)) %>%
  mutate(density = dnorm(months_as_member, mean = mean, sd = sd))

hist_plot <- ggplot(fitness, aes(x = months_as_member)) +
  geom_histogram(aes(y = after_stat(density), fill = attendance),
                 binwidth = 4, boundary = 0, colour = "black") +
  geom_line(data = normal_curves,
            aes(y = density, colour = "Normal curve (group mean and SD)"),
            linewidth = 0.9) +
  facet_wrap(~ attendance, ncol = 1) +
  scale_x_continuous(limits = c(0, axis_max), breaks = seq(0, axis_max, 20)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  scale_fill_manual(values = c("Attended" = "#4C9BE8",
                               "Did not attend" = "#F2A541")) +
  scale_colour_manual(values = c("Normal curve (group mean and SD)" = "red")) +
  labs(title = "Distribution of months as a member by attendance",
       subtitle = "Histograms in 4-month bins, one panel per group",
       x = "Membership length (months)",
       y = "Density (proportion of bookings per month)",
       fill = "Attendance",
       colour = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

print(hist_plot)
ggsave("figure2_histograms.png", plot = hist_plot, width = 7, height = 6, dpi = 300)

normality <- fitness %>%
  group_by(attendance) %>%
  summarise(shapiro_W = shapiro.test(months_as_member)$statistic,
            shapiro_p = shapiro.test(months_as_member)$p.value)
print(normality)

wilcox_result <- wilcox.test(months_as_member ~ attendance, data = fitness,
                             alternative = "two.sided", exact = FALSE)
print(wilcox_result)

n_attended     <- sum(fitness$attendance == "Attended")
n_not_attended <- sum(fitness$attendance == "Did not attend")
prob_superiority <- unname(wilcox_result$statistic) / (n_attended * n_not_attended)
round(prob_superiority, 3)
