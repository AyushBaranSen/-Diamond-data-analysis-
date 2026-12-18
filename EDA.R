
 
#  EXPLORATORY DATA ANALYSIS
 

#   LOAD PACKAGES
 

packages <- c("ggplot2", "dplyr", "tidyr", "readr", "corrplot")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(corrplot)


#  LOAD DATA
 

 

diamonds_raw <- read.csv("C:/Users/MIT/Downloads/diamonds.csv/diamonds.csv")
 
print(dim(diamonds_raw))

 
print(names(diamonds_raw))

# Create output folders
if (!dir.exists("figures")) {
  dir.create("figures")
}

if (!dir.exists("results")) {
  dir.create("results")
}


#   INITIAL DATA CHECKS
 
 
str(diamonds_raw)

 
print(colSums(is.na(diamonds_raw)))

 
print(sum(duplicated(diamonds_raw)))

# Remove exact duplicate records for the primary EDA
diamonds <- diamonds_raw %>%
  distinct()

 
print(dim(diamonds))


#   CHECK PHYSICAL DIMENSIONS
 

zero_dimension <- diamonds %>%
  filter(x == 0 | y == 0 | z == 0)

 
print(nrow(zero_dimension))

print(zero_dimension)

 
# Examine unusually large physical measurements
 

print(
  diamonds %>%
    arrange(desc(y)) %>%
    select(carat, price, x, y, z) %>%
    head(10)
)

print(
  diamonds %>%
    arrange(desc(z)) %>%
    select(carat, price, x, y, z) %>%
    head(10)
)


#   CREATE LOG-PRICE VARIABLE
 

stopifnot(all(diamonds$price > 0))

diamonds <- diamonds %>%
  mutate(
    log_price = log(price),
    cut = factor(cut),
    color = factor(color),
    clarity = factor(clarity)
  )

 
# Numerical variables
numeric_data <- diamonds %>%
  select(where(is.numeric))

# Function to calculate skewness
calculate_skewness <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) < 3 || sd(x) == 0) {
    return(NA_real_)
  }
  
  mean((x - mean(x))^3) / sd(x)^3
}

descriptive_stats <- data.frame(
  Variable = names(numeric_data),
  Mean = sapply(numeric_data, mean, na.rm = TRUE),
  Median = sapply(numeric_data, median, na.rm = TRUE),
  SD = sapply(numeric_data, sd, na.rm = TRUE),
  Minimum = sapply(numeric_data, min, na.rm = TRUE),
  Maximum = sapply(numeric_data, max, na.rm = TRUE),
  Skewness = sapply(numeric_data, calculate_skewness)
)

 
print(descriptive_stats)

 


# 7. DISTRIBUTION OF PRICE
 

p1 <- ggplot(diamonds, aes(x = price)) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution of Diamond Price",
    x = "Price",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 13)

print(p1)

 


#   DISTRIBUTION OF LOG-PRICE
 

p2 <- ggplot(diamonds, aes(x = log_price)) +
  geom_histogram(
    bins = 50,
    fill = "darkgreen",
    color = "white"
  ) +
  labs(
    title = "Distribution of Logarithmically Transformed Price",
    x = "Log(Price)",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 13)

print(p2)

 

#   NUMERICAL PREDICTORS AGAINST PRICE
 

numerical_predictors <- c(
  "carat", "depth", "table", "x", "y", "z"
)

scatter_data <- diamonds %>%
  select(price, all_of(numerical_predictors)) %>%
  pivot_longer(
    cols = all_of(numerical_predictors),
    names_to = "Predictor",
    values_to = "Value"
  )

p3 <- ggplot(
  scatter_data,
  aes(x = Value, y = price)
) +
  geom_point(alpha = 0.12, size = 0.5) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "red"
  ) +
  facet_wrap(
    ~ Predictor,
    scales = "free_x"
  ) +
  labs(
    title = "Relationships Between Numerical Predictors and Price",
    x = "Predictor Value",
    y = "Diamond Price"
  ) +
  theme_minimal(base_size = 12)

print(p3)
 

#   PRICE BY CUT
 

p4 <- ggplot(
  diamonds,
  aes(x = cut, y = price)
) +
  geom_boxplot(fill = "skyblue", outlier.alpha = 0.15) +
  scale_y_log10() +
  labs(
    title = "Diamond Price Across Cut Categories",
    x = "Cut",
    y = "Price (logarithmic scale)"
  ) +
  theme_minimal(base_size = 13)

print(p4)

 

#   PRICE BY COLOR
 
p5 <- ggplot(
  diamonds,
  aes(x = color, y = price)
) +
  geom_boxplot(fill = "lightgreen", outlier.alpha = 0.15) +
  scale_y_log10() +
  labs(
    title = "Diamond Price Across Color Categories",
    x = "Color",
    y = "Price (logarithmic scale)"
  ) +
  theme_minimal(base_size = 13)

print(p5)

 

#  PRICE BY CLARITY
 

p6 <- ggplot(
  diamonds,
  aes(x = clarity, y = price)
) +
  geom_boxplot(fill = "lightcoral", outlier.alpha = 0.15) +
  scale_y_log10() +
  labs(
    title = "Diamond Price Across Clarity Categories",
    x = "Clarity",
    y = "Price (logarithmic scale)"
  ) +
  theme_minimal(base_size = 13)

print(p6)

 

# CORRELATION ANALYSIS

 
 
print(table(diamonds$cut))

 
print(table(diamonds$color))
 
print(table(diamonds$clarity))


 
