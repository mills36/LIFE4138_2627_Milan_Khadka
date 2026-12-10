# R translation of plot_growth.py
# This script reads the growth data (Control vs Pesticide),
# calculates the mean, SD, n and SEM of length for each group on each day,
# prints the summary, then plots each individual's growth with the group mean ± SEM
# and saves the plot as translated_growth_plot.png
# Author: Milan Khadka
# Date: 04/12/2026

# 1. Setting up

#loading tidyverse
library(tidyverse)

#declaring objects and paths
input_csv <- "./growth_data.csv"
output_png <- "translated_growth_plot.png"

# 2. reading the data and sorting rows by group, followed by individual, and time
df <- read.csv(input_csv)
df <- df %>%
  arrange(group, individual, time)

# 3. summary statistics
#mean, SD, n and SEM
summary_df <- df %>%
  group_by(group, time) %>%
  summarise(mean = mean(length, na.rm = TRUE),
            sd = sd(length, na.rm = TRUE),
            n = n(),
            sem = sd / sqrt(n))

print("Summary statistics:")
print(summary_df, n = 30)

## 4. Creating plots
growth_plot <- ggplot(aes(x = time, y = mean, colour = group), data = summary_df) +
  geom_line() + geom_point() +
  geom_errorbar(aes(ymin = mean - sem, ymax = mean + sem), width = 0.3) +
  labs(x = "Time (days)",
       y = "Length (mm)",
       colour = "Group (mean ± SEM)")

print(growth_plot)

#saving the plot
ggsave(output_png, plot = growth_plot, width = 11, height = 7, dpi = 300)
print(paste("Figure saved as:", output_png))