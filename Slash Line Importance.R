library(tidyverse)
library(car)
library(ggplot2)
library(dplyr)
library(relaimpo)

AAA <- read.csv("D:/Baseball/AAAbatting24.csv")
View(AAA)
names(AAA)
head(AAA)

# Comparing to see which slash line stat matters most

# 1. Fit Regression Model
model_compare <- lm(wRC. ~ AVG + SLG + OBP, data = AAA)
summary(model_compare)

# 2. Use Standarized Coefficients
model_std <- lm(scale(wRC.) ~ scale(AVG) + scale(SLG) + scale(OBP), data = AAA)
summary(model_std)

# 3. Relative Importance Metrics
rel_importance <- calc.relimp(model_compare, type = "lmg")
rel_importance

# 4. Visualizing the Findings
importance_df <- data.frame(
  Stat = names(rel_importance$lmg),
  Importance = rel_importance$lmg
)

r2_val <- round(summary(model_compare)$r.squared * 100, 1)

ggplot(importance_df, aes(x = reorder(Stat, Importance), y = Importance, fill = Stat)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(round(Importance * 100, 1), "%")),
            hjust = -0.1, size = 5) +
  coord_flip() +
  labs(
    title = "Relative Importance of AVG, SLG, and OBP in Predicting wRC+",
    subtitle = paste("Overall model R² =", r2_val, "%"),
    x = "Stat",
    y = "Proportion of Variance Explained (LMG)"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none") +
  ylim(0, max(importance_df$Importance) * 1.15)

# # Captioning the Findings
# The analysis shows that wRC+ is driven primarily by on-base ability and power
# (OBP and SLG, ~37% each), while batting average contributes less (~24%), 
# confirming that modern run creation is explained better by overall offensive 
# value than by batting average alone.
