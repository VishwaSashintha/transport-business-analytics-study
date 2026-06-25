#TASK 03


# Set working directory 
setwd("C:\\Users\\User\\Desktop\\rworks")

install.packages(c("ggplot2", "psych", "dplyr"))
install.packages("readr")


library(readr)
library(ggplot2)
library(psych)
library(dplyr)


# Load dataset
auto_data <- read_csv("auto_info.csv")


# Central Tendency Summary
describe(select(auto_data, engine_size, horsepower, curb_weight, price))

# Bell Curve Function
plot_bell <- function(var, label) {
  ggplot(auto_data, aes_string(x = var)) +
    geom_density(fill = "lightblue", alpha = 0.6) +
    geom_vline(aes_string(xintercept = paste0("mean(", var, ", na.rm=TRUE)")),
               color = "red", linetype = "dashed", size = 1) +
    labs(title = paste("Bell Curve for", label),
         x = label, y = "Density") +
    theme_minimal()
}

# Plots
plot_bell("engine_size", "Engine Size (L)")
plot_bell("horsepower", "Horsepower (hp)")
plot_bell("curb_weight", "Curb Weight (lbs)")
plot_bell("price", "Price (USD)")




#TASK 04
# Perform One-way ANOVA
anova_result <- aov(price ~ vehicle_type, data = auto_data)
summary(anova_result)

# OPTIONAL: Tukey Post-hoc Test
TukeyHSD(anova_result)

# Boxplot with custom colours
library(ggplot2)

ggplot(auto_data, aes(x = vehicle_type, y = price, fill = vehicle_type)) +
  geom_boxplot() +
  scale_fill_manual(values = c(
    "Convertible" = "#FF6F61",  # coral red
    "Coupe"       = "#6B5B95",  # muted purple
    "Hatchback"   = "#88B04B",  # olive green
    "Sedan"       = "#F7CAC9",  # soft pink
    "SUV"         = "#92A8D1",  # light blue
    "Truck"       = "#F4A300"   # golden yellow
  )) +
  labs(
    title = "Price Distribution by Vehicle Type",
    x = "Vehicle Type",
    y = "Vehicle Price (USD)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"  # hides legend if not needed
  )

# Save ANOVA summary to text file
capture.output(summary(anova_result), file = "anova_result.txt")





# 📁 Load dataset
auto_data <- read.csv("auto_info.csv")

# 🧪 1. Shapiro-Wilk Normality Test
shapiro.test(auto_data$price)
shapiro.test(auto_data$engine_size)
shapiro.test(auto_data$horsepower)
shapiro.test(auto_data$curb_weight)
shapiro.test(auto_data$age)

# 🔗 2. Pearson Correlation Tests
cat("Pearson Correlation - Price vs Engine Size\n")
print(cor.test(auto_data$price, auto_data$engine_size))

cat("\nPearson Correlation - Price vs Horsepower\n")
print(cor.test(auto_data$price, auto_data$horsepower))

cat("\nPearson Correlation - Price vs Curb Weight\n")
print(cor.test(auto_data$price, auto_data$curb_weight))

cat("\nPearson Correlation - Price vs Age\n")
print(cor.test(auto_data$price, auto_data$age))

# 📈 3. Linear Regression Models
model1 <- lm(price ~ engine_size, data = auto_data)
cat("\nRegression - Price ~ Engine Size\n")
summary(model1)

model2 <- lm(price ~ horsepower, data = auto_data)
cat("\nRegression - Price ~ Horsepower\n")
summary(model2)

model3 <- lm(price ~ curb_weight, data = auto_data)
cat("\nRegression - Price ~ Curb Weight\n")
summary(model3)

model4 <- lm(price ~ age, data = auto_data)
cat("\nRegression - Price ~ Age\n")
summary(model4)

# 📊 4. Scatterplots with Regression Lines
ggplot(auto_data, aes(x = engine_size, y = price)) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Figure 6: Price vs Engine Size", x = "Engine Size (L)", y = "Price (USD)") +
  theme_minimal()

ggplot(auto_data, aes(x = horsepower, y = price)) +
  geom_point(color = "darkgreen") +
  geom_smooth(method = "lm", color = "blue") +
  labs(title = "Figure 7: Price vs Horsepower", x = "Horsepower", y = "Price (USD)") +
  theme_minimal()

ggplot(auto_data, aes(x = curb_weight, y = price)) +
  geom_point(color = "darkorange") +
  geom_smooth(method = "lm", color = "green") +
  labs(title = "Figure 8: Price vs Curb Weight", x = "Curb Weight (lbs)", y = "Price (USD)") +
  theme_minimal()

ggplot(auto_data, aes(x = age, y = price)) +
  geom_point(color = "purple") +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Figure 9: Price vs Age", x = "Age (Years)", y = "Price (USD)") +
  theme_minimal()



# Load required libraries
library(ggplot2)

# Load the dataset
auto_data <- read.csv("auto_info.csv")

# Create  Price vs Engine Size
p_engine <- ggplot(auto_data, aes(x = engine_size, y = price)) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Figure 6: Price vs Engine Size",
       x = "Engine Size (L)",
       y = "Price (USD)") +
  theme_minimal()

# Save Figure 6
ggsave("Figure6_Price_vs_EngineSize.png", plot = p_engine, width = 6, height = 4, dpi = 300)

# Create Figure 7: Price vs Horsepower
p_hp <- ggplot(auto_data, aes(x = horsepower, y = price)) +
  geom_point(color = "darkgreen") +
  geom_smooth(method = "lm", color = "blue") +
  labs(title = "Figure 7: Price vs Horsepower",
       x = "Horsepower",
       y = "Price (USD)") +
  theme_minimal()

# Save Figure 7
ggsave("Figure7_Price_vs_Horsepower.png", plot = p_hp, width = 6, height = 4, dpi = 300)

# Create Figure 8: Price vs Curb Weight
p_weight <- ggplot(auto_data, aes(x = curb_weight, y = price)) +
  geom_point(color = "darkorange") +
  geom_smooth(method = "lm", color = "green") +
  labs(title = "Figure 8: Price vs Curb Weight",
       x = "Curb Weight (lbs)",
       y = "Price (USD)") +
  theme_minimal()

# Save Figure 8
ggsave("Figure8_Price_vs_CurbWeight.png", plot = p_weight, width = 6, height = 4, dpi = 300)

# Create Figure 9: Price vs Age
p_age <- ggplot(auto_data, aes(x = age, y = price)) +
  geom_point(color = "purple") +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Figure 9: Price vs Age",
       x = "Age (Years)",
       y = "Price (USD)") +
  theme_minimal()

# Save Figure 9
ggsave("Figure9_Price_vs_Age.png", plot = p_age, width = 6, height = 4, dpi = 300)