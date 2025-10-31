# Exploratory Data Analysis (EDA) example in R using mtcars
# Run this script in R / RStudio. Install packages if not present:
# install.packages(c("tidyverse", "GGally", "patchwork", "skimr"))

library(tidyverse)
library(GGally)    # for ggpairs
library(patchwork) # for combining ggplots
library(skimr)     # optional: detailed summary

# 1. Load data
data("mtcars")
df <- mtcars
df <- rownames_to_column(df, var = "car")  # keep rownames as a column

# 2. Quick structure & sampling
cat("Dimensions:", dim(df), "\n")
glimpse(df)
head(df, 8)

# 3. Missingness check
cat("\nMissing values per column:\n")
colSums(is.na(df))

# 4. Univariate summaries
cat("\nNumeric summary (base):\n")
summary(select(df, -car))

cat("\nDetailed skim:\n")
print(skim(df))

# 5. Univariate plots for selected variables
p1 <- ggplot(df, aes(x = mpg)) +
  geom_histogram(binwidth = 2, fill = "#2b8cbe", color = "white") +
  labs(title = "Distribution of mpg", x = "mpg")

p2 <- ggplot(df, aes(y = mpg)) +
  geom_boxplot(fill = "#7bccc4") +
  labs(title = "Boxplot of mpg", y = "mpg")

p1 + p2

# 6. Categorical-like exploration: treat cyl, gear, vs, am as factors
df2 <- df %>%
  mutate(across(c(cyl, vs, am, gear, carb), as.factor))

# counts
cat("\nCounts for factor variables:\n")
map(df2 %>% select(cyl, vs, am, gear, carb), ~summary(.x))

# barplot example: mpg by cyl (boxplot)
ggplot(df2, aes(x = cyl, y = mpg, fill = cyl)) +
  geom_boxplot() +
  labs(title = "mpg by number of cylinders", x = "cyl", y = "mpg") +
  theme(legend.position = "none")

# 7. Bivariate exploration: scatterplots
ggplot(df, aes(x = wt, y = mpg)) +
  geom_point(aes(size = hp, color = factor(cyl)), alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "mpg vs weight (wt)", x = "Weight (1000 lbs)", y = "mpg")

# 8. Pairwise plot for selected variables
selected_vars <- df2 %>% select(mpg, wt, hp, qsec, cyl)
ggpairs(selected_vars, mapping = aes(color = cyl, alpha = 0.6),
        upper = list(continuous = "cor")) +
  ggtitle("Pairwise plots and correlations")

# 9. Correlation matrix (numeric only)
num_df <- df %>% select(where(is.numeric))
cor_mat <- cor(num_df)
print(round(cor_mat, 2))

# Visual correlation heatmap
library(reshape2)
melted <- reshape2::melt(cor_mat)
ggplot(melted, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  geom_text(aes(label = round(value, 2)), size = 3) +
  theme_minimal() +
  labs(title = "Correlation matrix")

# 10. Outlier detection: simple z-score method for mpg
z_mpg <- (df$mpg - mean(df$mpg)) / sd(df$mpg)
outliers_mpg <- df$car[abs(z_mpg) > 2]
cat("\nPotential outliers (|z|>2) for mpg:\n")
print(outliers_mpg)

# 11. Investigate relationships using linear model diagnostics
fit <- lm(mpg ~ wt + hp + factor(cyl), data = df)
summary(fit)

# standard diagnostic plots
par(mfrow = c(2,2))
plot(fit)
par(mfrow = c(1,1))

# 12. Save a small report plot grid
p_a <- ggplot(df, aes(x = mpg)) + geom_histogram(binwidth = 2, fill = "#2b8cbe") + labs(title="mpg hist")
p_b <- ggplot(df, aes(x = wt, y = mpg)) + geom_point() + geom_smooth(method="lm")
p_c <- ggplot(df2, aes(x = cyl, y = mpg, fill = cyl)) + geom_boxplot() + theme(legend.position="none")
(p_a | p_b) / p_c

# End of script
cat("\nEDA script finished. Review plots and model output.\n")