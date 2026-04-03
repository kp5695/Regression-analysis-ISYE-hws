setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# Load necessary libraries
library(ggplot2)

# Read the data using read.csv
sales_data = read.csv("6414-hw6-s26-Shop.csv")

ggplot(sales_data, aes(x = Month, y = Sales)) +
  geom_line(color = "blue") +
  geom_point(color = "red") +
  labs(title = "Monthly Sales of Shop", x = "Month", y = "Sales") +
  theme_minimal()

# Create log of Sales
sales_data$ln_Sales <- log(sales_data$Sales)

# Create time index t
sales_data$t <- 1:nrow(sales_data)

# Create t^2 for quadratic trend
sales_data$t2 <- sales_data$t^2

# Create month factor — ensure January is base level
sales_data$Month <- factor(sales_data$Month, levels = c("Jan","Feb","Mar","Apr",
                                            "May","Jun","Jul","Aug",
                                            "Sep","Oct","Nov","Dec"))

# === Fit the Time Series Regression Model ===
# ln(Yt) = β0 + β1*t + β2*t^2 + β3*M2 + β4*M3 + ... + β13*M12 + ε
model_ts <- lm(ln_Sales ~ t + t2 + Month, data = sales_data)
summary(model_ts)


new_data <- data.frame(
  t = c(85, 87),
  t2 = c(85^2, 87^2),
  Month = factor(c("Jan", "Mar"),
                 levels = c("Jan","Feb","Mar","Apr","May","Jun",
                            "Jul","Aug","Sep","Oct","Nov","Dec"))
)

# Predict log sales, then convert back
pred_log <- predict(model_ts, newdata = new_data)
pred_sales <- exp(pred_log)

pred_sales
