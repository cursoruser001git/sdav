# Problem 1: Data Frame with Student Names, Marks, Grades
student_data <- data.frame(
  Name = c("John", "Alice", "Bob", "Emma", "David", "Sarah", "Michael", "Lisa"),
  Marks = c(82, 68, 91, 78, 55, 89, 72, 95),
  Grade = c("A", "B", "A", "B", "C", "A", "B", "A")
)
print("Original Data Frame:")
print(student_data)

high_scorers <- subset(student_data, Marks > 75)
cat("\nStudents scoring above 75:\n")
print(high_scorers)

# Problem 2: Install and Load ggplot2, Create Scatter Plot
if (!require("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
  library(ggplot2)
}

ggplot(student_data, aes(x = Name, y = Marks, color = Grade)) +
  geom_point(size = 3) +
  labs(title = "Student Marks Scatter Plot", x = "Student Name", y = "Marks") +
  theme_minimal()

# Problem 3: Read Airline Delays Dataset
airline_data <- read.csv("airline_delays.csv")
cat("\nAirline Delays Dataset Structure:\n")
str(airline_data)
cat("\nSummary:\n")
print(summary(airline_data))

# Problem 4: Compute Mean, Median, Mode
dataset <- c(12, 15, 18, 22, 25, 27, 30, 32, 35, 40, 42, 45)
mean_val <- mean(dataset)
median_val <- median(dataset)
mode_val <- as.numeric(names(table(dataset))[which.max(table(dataset))])
cat("\nMean:", mean_val, "\nMedian:", median_val, "\nMode:", mode_val, "\n")

# Problem 5: Read E-commerce Dataset
ecommerce_data <- read.csv("ecommerce.csv")
cat("\nE-commerce Dataset Structure:\n")
str(ecommerce_data)
cat("\nSummary:\n")
print(summary(ecommerce_data))

# Problem 6: Standard Deviation, Variance, Coefficient of Variation
price_data <- ecommerce_data$Price
sd_val <- sd(price_data)
var_val <- var(price_data)
cv_val <- (sd_val / mean(price_data)) * 100
cat("\nStandard Deviation:", sd_val, "\nVariance:", var_val, "\nCoefficient of Variation:", cv_val, "%\n")

# Problem 7: Merchandise Sales Dataset - Histogram, Boxplot, Stem-and-Leaf
merchandise_data <- read.csv("merchandise_sales.csv")
sales_data <- merchandise_data$Sales

hist(sales_data, main = "Sales Histogram", xlab = "Sales", col = "lightblue", border = "black")

boxplot(sales_data, main = "Sales Box and Whisker Plot", ylab = "Sales", col = "lightgreen")

cat("\nStem and Leaf Display:\n")
stem(sales_data)

# Problem 8: One-Sample t-test
pop_mean <- 15000
t_result <- t.test(sales_data, mu = pop_mean)
cat("\nOne-Sample t-test Results:\n")
print(t_result)

# Problem 9: One-Way ANOVA (using airline delays)
airline_data$Delay_Group <- cut(airline_data$Delay_Minutes, breaks = c(-1, 20, 50, 100), labels = c("Low", "Medium", "High"))
anova_result <- aov(Delay_Minutes ~ Delay_Group, data = airline_data)
cat("\nOne-Way ANOVA Results:\n")
summary(anova_result)

# Problem 10: Poisson Distribution
lambda_val <- mean(sales_data) / 1000
pois_probs <- dpois(0:10, lambda = lambda_val)
cat("\nPoisson Distribution Probabilities (lambda =", lambda_val, "):\n")
print(pois_probs)

# Problem 11: Chi-Square Distribution
delay_counts <- table(airline_data$Delay_Minutes > 30)
chi_sq <- sum((delay_counts - mean(delay_counts))^2 / mean(delay_counts))
cat("\nChi-Square Value:", chi_sq, "\n")
cat("Chi-Square Distribution (df =", length(delay_counts) - 1, "):\n")
print(pchisq(chi_sq, df = length(delay_counts) - 1, lower.tail = FALSE))

# Problem 12: F-Test (Compare Variances)
sales_var <- var(sales_data)
price_var <- var(ecommerce_data$Price)
f_stat <- sales_var / price_var
cat("\nF-test: Variance of Merchandise Sales vs E-commerce Prices\n")
cat("Variance 1 (Sales):", sales_var, "\nVariance 2 (Prices):", price_var, "\nF-statistic:", f_stat, "\n")

# Problem 13: Chi-Square Test for Independence
contingency_table <- table(ecommerce_data$Category, ecommerce_data$Shipping_Mode)
chi_test <- chisq.test(contingency_table)
cat("\nChi-Square Test for Independence:\n")
print(chi_test)

# Problem 14: Custom Functions
compute_average <- function(vec) {
  return(sum(vec) / length(vec))
}
test_vec <- c(10, 20, 30, 40, 50)
cat("\nCustom Average Function Test:", compute_average(test_vec), "\n")

classify_number <- function(num) {
  if (num > 0) {
    return("Positive")
  } else if (num < 0) {
    return("Negative")
  } else {
    return("Zero")
  }
}
cat("Classification of 5:", classify_number(5), "\n")
cat("Classification of -3:", classify_number(-3), "\n")
cat("Classification of 0:", classify_number(0), "\n")