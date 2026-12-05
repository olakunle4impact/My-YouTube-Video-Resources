## Setting working directory
getwd()
list.files()

## Reading in the csv file
fruit <- read.csv("fruit-prices-2023.csv", stringsAsFactors = FALSE)

# readr
library(tidyverse)
fruit <- read_csv("fruit-prices-2023.csv")

fruit <- read_csv(file.choose()) ## pick and choose appraoch


## Initial Data Exploration
dim(fruit)
names(fruit)
str(fruit) or ## glimpse(fruit)
head(fruit)
summary(fruit)
colSums(is.na(fruit))

######

# Pose the question: What does it cost to eat healthy?
# Source: USDA Economic Research Service (ERS), 150+ fresh and processed fruits and vegetables.

# Explain the two price types: retail price (per pound or pint) and price per edible cup equivalent, which is the unit used in Federal dietary guidelines.

# Explain the yield factor: a banana is 0.64 edible (the peel is removed), while frozen berries are 1.0.

# AveragePricePerCupEquivalent, because you can show where it comes from:

# Price per cup = Retail price ÷ Yield factor × Cup size
# Apples: 1.86 ÷ 0.9 × 0.2425 = 0.50 ✓

# That works as a hook: "Why is a pound of cantaloupe cheap, but a cup of cherries in syrup so expensive?"


####### 
## Explain variable types: categorical (Fruit, Form) vs numeric (everything else).

# Clean up for easier work
fruit$Form <- as.factor(fruit$Form)
table(fruit$Form) # how many of each form?
prop.table(table(fruit$Form)) # as proportions

## Measure of centrality
price <- fruit$AveragePricePerCupEquivalent

mean(price)
median(price)

# R has no built-in statistical mode, so make one
get_mode <- function(x) {
  ux <- unique(round(x, 1))
  ux[which.max(tabulate(match(round(x, 1), ux)))]
}
get_mode(price)

## if the mean is greater than the median, the data is right-skewed. A few expensive items (like canned cherries at $4.28) pull the mean up.


#####

# Resistant vs. sensitive to outliers
mean(price, trim = 0.1)     # trimmed mean
mean(price[price < 4])      # mean without the extreme item
median(price[price < 4])    # median barely moves

## Rule of thumb for viewers: use the mean for symmetric data and the median for skewed data.

# 1. Histogram
hist(price,
     breaks = 20,
     col = "#F28E2B", border = "white",
     main = "Distribution of Fruit Prices per Cup Equivalent",
     xlab = "Price per cup equivalent (USD)")
abline(v = mean(price),   col = "firebrick", lwd = 3, lty = 2)
abline(v = median(price), col = "darkgreen", lwd = 3, lty = 2)
legend("topright", legend = c("Mean", "Median"),
       col = c("firebrick", "darkgreen"), lty = 2, lwd = 3, bty = "n")

# 2. Boxplot by form
par(mar = c(5, 8, 4, 2))
boxplot(AveragePricePerCupEquivalent ~ Form, data = fruit,
        horizontal = TRUE, las = 1,
        col = c("#4E79A7", "#F28E2B", "#59A14F", "#E15759", "#B07AA1"),
        main = "Price per Cup by Form",
        xlab = "USD per cup equivalent", ylab = "")

# 3. Bar chart: 10 most expensive
top10 <- head(fruit[order(-fruit$AveragePricePerCupEquivalent), ], 10)
par(mar = c(5, 14, 4, 2))
barplot(rev(top10$AveragePricePerCupEquivalent),
        names.arg = rev(paste(top10$Fruit, "-", top10$Form)),
        horiz = TRUE, las = 1, col = "tomato",
        main = "Top 10 Most Expensive Fruits (per cup)")



### Part 2

## Segment 1: Quick recap and why centrality isn't enough (1 min)

## Example: two groups can both have a median of $1.00, but one ranges from $0.90 to $1.10 and the other from $0.20 to $4.00.


range(price)
diff(range(price))
var(price)
sd(price)
IQR(price)
quantile(price, c(0.25, 0.5, 0.75))
fivenum(price)              # min, Q1, median, Q3, max
summary(price)


# Explain each in plain language:

# Range: simple but sensitive to extremes.
# Variance: average squared distance from the mean, in squared units (dollars²), which is hard to interpret.
# Standard deviation: the square root of variance, back in dollars.
# IQR: the spread of the middle 50%, resistant to outliers.


# Outlier detection with the 1.5 x IQR rule
q <- quantile(price, c(0.25, 0.75))
upper <- q[2] + 1.5 * IQR(price)
lower <- q[1] - 1.5 * IQR(price)
fruit[price > upper | price < lower, c("Fruit", "Form", "AveragePricePerCupEquivalent")]


# CV = (standard deviation ÷ mean) × 100%

# It is a unit-free measure of relative variability, which lets you compare things measured on different scales.

cv <- function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100

cv(price)

# Compare spread of two different variables fairly
cv(fruit$AverageRetailPrice)
cv(fruit$AveragePricePerCupEquivalent)
cv(fruit$PreparationYieldFactor)
cv(fruit$SizeOfACupEquivalent)

### Why not just compare SDs? A retail price SD of 2.0 dollars and a yield SD of 0.2 are different units on different scales, so you can't compare them directly. CV puts them on the same footing.

## Caveats to mention: CV only makes sense for ratio-scale data (a true zero, all positive values), and it becomes unstable when the mean is near zero.


####
# Group summary with dplyr
fruit %>%
  group_by(Form) %>%
  summarise(
    n      = n(),
    mean   = mean(AveragePricePerCupEquivalent),
    median = median(AveragePricePerCupEquivalent),
    sd     = sd(AveragePricePerCupEquivalent),
    IQR    = IQR(AveragePricePerCupEquivalent),
    CV_pct = sd / mean * 100
  ) %>%
  arrange(desc(CV_pct))


library(tidyverse)
library(scales)

theme_set(theme_minimal(base_size = 14))
pal <- c("Fresh" = "#59A14F", "Frozen" = "#4E79A7", "Canned" = "#E15759",
         "Dried" = "#F28E2B", "Juice" = "#B07AA1")

# 1. Histogram + density with mean/median lines
ggplot(fruit, aes(AveragePricePerCupEquivalent)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20,
                 fill = "#F28E2B", color = "white", alpha = 0.8) +
  geom_density(color = "#2E2E2E", linewidth = 1) +
  geom_vline(xintercept = mean(price),   color = "firebrick", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = median(price), color = "darkgreen", linetype = "dashed", linewidth = 1) +
  scale_x_continuous(labels = dollar) +
  labs(title = "Most Fruit Costs Under $1 per Cup",
       subtitle = "Right-skewed: the mean (red) sits above the median (green)",
       x = "Price per cup equivalent", y = "Density",
       caption = "Source: USDA Economic Research Service")

# 2. Boxplot + jittered points by form
ggplot(fruit, aes(reorder(Form, AveragePricePerCupEquivalent, median),
                  AveragePricePerCupEquivalent, fill = Form)) +
  geom_boxplot(alpha = 0.6, outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 2) +
  scale_fill_manual(values = pal) +
  scale_y_continuous(labels = dollar) +
  coord_flip() +
  labs(title = "Price per Cup by Form", x = NULL, y = "USD per cup equivalent") +
  theme(legend.position = "none")

# 3. Lollipop chart: top 10 most expensive
fruit %>%
  slice_max(AveragePricePerCupEquivalent, n = 10) %>%
  mutate(label = paste0(Fruit, " (", Form, ")")) %>%
  ggplot(aes(AveragePricePerCupEquivalent, reorder(label, AveragePricePerCupEquivalent))) +
  geom_segment(aes(x = 0, xend = AveragePricePerCupEquivalent, yend = label),
               color = "grey60") +
  geom_point(aes(color = Form), size = 5) +
  scale_color_manual(values = pal) +
  scale_x_continuous(labels = dollar) +
  labs(title = "The 10 Most Expensive Fruits per Cup", x = NULL, y = NULL)

# 4. Retail price vs. price per cup (shows the yield-factor effect)
ggplot(fruit, aes(AverageRetailPrice, AveragePricePerCupEquivalent,
                  color = Form, size = PreparationYieldFactor)) +
  geom_point(alpha = 0.7) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "black", linewidth = 0.8, show.legend = FALSE) +
  scale_color_manual(values = pal) +
  labs(title = "Retail Price vs. Price per Cup",
       subtitle = "Yield factor explains much of the gap",
       x = "Average retail price (USD)", y = "Price per cup equivalent (USD)")

# 5. CV by form (ties back to the main concept)
fruit %>%
  group_by(Form) %>%
  filter(n() > 1) %>%
  summarise(CV = sd(AveragePricePerCupEquivalent) /
              mean(AveragePricePerCupEquivalent) * 100) %>%
  ggplot(aes(reorder(Form, CV), CV, fill = Form)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(CV, 1)), hjust = -0.2, fontface = "bold") +
  scale_fill_manual(values = pal) +
  coord_flip() +
  labs(title = "Which Form Has the Most Price Variability?",
       x = NULL, y = "Coefficient of variation (%)") +
  theme(legend.position = "none")


cor(fruit$AverageRetailPrice, fruit$AveragePricePerCupEquivalent)
cor(fruit$PreparationYieldFactor, fruit$AveragePricePerCupEquivalent)

# Explain: correlation is not causation, it ranges from -1 to 1, and it only captures linear relationships.