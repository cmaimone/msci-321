# Creates images/boxplot_anatomy.png, the annotated box plot used in week 6.
# Run from the project root (msci-321/).

library(tidyverse)

healthdata <- read_csv("data/nhanes.csv", show_col_types = FALSE)
chol <- na.omit(healthdata$cholesterol)

q <- quantile(chol, c(0.25, 0.5, 0.75))
iqr <- q[3] - q[1]
lower_fence <- q[1] - 1.5 * iqr
upper_fence <- q[3] + 1.5 * iqr
whisker_low <- min(chol[chol >= lower_fence])
whisker_high <- max(chol[chol <= upper_fence])

set.seed(321)
points <- tibble(cholesterol = chol, y = runif(length(chol), -0.95, -0.65))

label_y <- 0.55
labels <- tibble(
  x = c(whisker_low, q[1], q[2], q[3], whisker_high, max(chol)),
  label = c(
    "Lower whisker:\nsmallest value within\n1.5 × IQR of the box",
    "Q1\n(25th percentile)",
    "Median\n(50th percentile)",
    "Q3\n(75th percentile)",
    "Upper whisker:\nlargest value within\n1.5 × IQR of the box",
    "Points beyond the whiskers:\nflagged by the rule,\nnot necessarily errors"
  ),
  y = c(label_y, label_y + 0.45, label_y + 0.9, label_y + 0.45, label_y, label_y + 0.45),
  hjust = c(0, 0.5, 0.5, 0.5, 0.5, 1)
)

p <- ggplot() +
  geom_point(data = points, aes(x = cholesterol, y = y),
             alpha = 0.25, size = 0.9, color = "grey40") +
  geom_boxplot(aes(x = chol, y = 0), width = 0.5, fill = "#cfe3f2",
               outlier.size = 2, outlier.color = "#b2182b") +
  geom_segment(data = labels, aes(x = x, xend = x, y = 0.28, yend = y - 0.12),
               color = "grey50", linewidth = 0.3) +
  geom_text(data = labels, aes(x = x, y = y, label = label, hjust = hjust),
            size = 3.1, lineheight = 0.9, vjust = 0) +
  annotate("segment", x = q[1], xend = q[3], y = -0.4, yend = -0.4,
           arrow = arrow(ends = "both", length = unit(0.08, "inches"))) +
  annotate("text", x = q[2], y = -0.5,
           label = "Box = middle 50% of observations (IQR = Q3 - Q1)", size = 3.1) +
  annotate("text", x = min(chol), y = -1.08, hjust = 0, size = 2.9, color = "grey40",
           label = "Each dot is one person (vertical position is random so the dots don't overlap)") +
  scale_y_continuous(limits = c(-1.15, 2.1)) +
  scale_x_continuous(breaks = 2:9, expand = expansion(mult = 0.04)) +
  labs(x = "Total cholesterol (mmol/L)", y = NULL,
       title = "Reading a box plot",
       subtitle = paste0("NHANES sample, n = ", length(chol),
                         " (", sum(is.na(healthdata$cholesterol)), " missing values excluded)")) +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())

ggsave("images/boxplot_anatomy.png", p, width = 9, height = 5.5, dpi = 150, bg = "white")
