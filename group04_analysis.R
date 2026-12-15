# =============================================================================
# 7COM1079 Team Research and Development Project - Group 04
# Data set: ds071 (fitness_class_2212.csv)
#
# Research question:
#   Is there a difference in mean membership length, in months, between
#   members who attended a booked class and members who did not attend?
# H0: There is no difference in the mean of months as a member between
#     members who attended a booked class and members who did not attend.
# H1: There is a difference in the mean of months as a member between
#     members who attended a booked class and members who did not attend.
#
# Method (lecturer's flowchart): comparison of two groups -> histogram and
# boxplot -> data does not appear normally distributed -> wilcox.test().
#
# Packages: tidyverse and base R only.
# Run from the folder that contains fitness_class_2212.csv.
# =============================================================================

library(tidyverse)

# -----------------------------------------------------------------------------
# 1. Load and prepare the data
# -----------------------------------------------------------------------------

# Read the raw file; every column is read as text first so that odd codes
# (such as "-0" in attended) can be inspected before conversion
fitness_raw <- read_csv("fitness_class_2212.csv",
                        col_types = cols(.default = col_character()))

# Show the raw attendance codes: 1 = attended, 0 and "-0" = did not attend
fitness_raw %>% count(attended)

# Keep the two variables used by the research question and clean them:
# - "-0" is recoded to "0" (a no-show), then attendance becomes a labelled factor
# - months_as_member is converted to a number
fitness <- fitness_raw %>%
  mutate(attended = if_else(attended == "-0", "0", attended),
         attendance = factor(if_else(attended == "1", "Attended", "Did not attend"),
                             levels = c("Attended", "Did not attend")),
         months_as_member = as.numeric(months_as_member)) %>%
  select(booking_id, attendance, months_as_member)

# Check the cleaned data: group sizes and missing values
fitness %>% count(attendance)
sum(is.na(fitness$months_as_member))
sum(is.na(fitness$attendance))

# -----------------------------------------------------------------------------
# 2. Descriptive statistics by group
# -----------------------------------------------------------------------------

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

# Shared x-axis range for all plots, extended beyond the data (1 to 148 months)
axis_max <- 160

# -----------------------------------------------------------------------------
# 3. Main plot: boxplot of months as a member by attendance
# -----------------------------------------------------------------------------

box_plot <- ggplot(fitness, aes(x = attendance, y = months_as_member,
                                fill = attendance)) +
  geom_boxplot(width = 0.5, outlier.alpha = 0.4) +
  scale_y_continuous(limits = c(0, axis_max), breaks = seq(0, axis_max, 20)) +
  scale_fill_manual(values = c("Attended" = "#4C9BE8",
                               "Did not attend" = "#F2A541")) +
  labs(title = "Months as a member by attendance at a booked fitness class",
       subtitle = "Box = interquartile range, line = median, points = outliers (n = 1,500 bookings)",
       x = "Attendance at booked class",
       y = "Membership length (months)",
       fill = "Attendance") +
  theme_bw() +
  theme(legend.position = "bottom")

print(box_plot)
ggsave("figure1_boxplot.png", plot = box_plot, width = 7, height = 5, dpi = 300)

# -----------------------------------------------------------------------------
# 4. Supplementary plot: histograms with normal curves, one panel per group
# -----------------------------------------------------------------------------

# Normal curve for each group, using that group's own mean and SD
normal_curves <- descriptives %>%
  select(attendance, mean, sd) %>%
  crossing(months_as_member = seq(0, axis_max, by = 0.5)) %>%
  mutate(density = dnorm(months_as_member, mean = mean, sd = sd))

hist_plot <- ggplot(fitness, aes(x = months_as_member)) +
  # Histogram on a density scale so it can be compared with the normal curve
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

# -----------------------------------------------------------------------------
# 5. Hypothesis test
# -----------------------------------------------------------------------------

# Choice of test, following the lecturer's flowchart:
# - There are exactly two groups (attended and did not attend).
# - The histograms in figure 2 show that months as a member does NOT appear
#   normally distributed in either group: both are strongly right-skewed,
#   with long tails of long-standing members, and the red normal curves do
#   not fit the bars. Each group's mean is also well above its median
#   (25.2 vs 20 months and 11.5 vs 10 months), which confirms the skew.
# So the taught test is the Wilcoxon rank-sum (Mann-Whitney U) test,
# wilcox.test(), rather than the t-test. Two-sided to match H1; alpha = 0.05.
# The result is reported with W, the p-value and the two group medians.
wilcox_result <- wilcox.test(months_as_member ~ attendance, data = fitness,
                             alternative = "two.sided", exact = FALSE)
print(wilcox_result)

