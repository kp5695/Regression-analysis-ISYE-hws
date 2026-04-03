setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# Set colors
gtblue = rgb(0, 48, 87, maxColorValue = 255)
techgold = rgb(179, 163, 105, maxColorValue = 255)
buzzgold = rgb(234, 170, 0, maxColorValue = 255)
bobbyjones = rgb(55, 113, 23, maxColorValue = 255)



# Read the data using read.csv
data = read.csv("6414-hw6-s26-Hospital.csv")
# Show the number of observations
obs = nrow(data)
cat("There are", obs, "observations in the data")

# Check the distribution of the response, cnt
hist(data$Hours,
     main="",
     xlab="Monthly labor hours required",
     border=buzzgold,
     col=gtblue)


model <- lm(Hours ~ Xray + BedDays + Length, data = data)
summary(model)


# Standardized residuals
std_resid <- rstandard(model)
fitted_vals <- fitted(model)

plot(fitted_vals, std_resid,
     xlab = "Fitted Values",
     ylab = "Standardized Residuals",
     main = "Standardized Residuals vs Fitted Values",
     pch = 19,
     col = gtblue)

abline(h = 0, col = buzzgold, lwd = 2)
abline(h = c(-2,2), col = techgold, lty = 2)

# Cook's Distance
cooks_d <- cooks.distance(model)

# Plot Cook's Distance
plot(cooks_d,
     type = "h",               # vertical lines
     ylab = "Cook's Distance",
     xlab = "Observation",
     main = "Cook's Distance for Each Observation",
     col = gtblue,
     lwd = 2)

# Add threshold line: 4/n
abline(h = 4/obs, col = techgold, lty = 2)

# Create a table of diagnostics
diagnostics <- data.frame(
  Observation = 1:nrow(data),
  Std_Residual = std_resid,
  Cooks_Distance = cooks_d
)

# View table
print(diagnostics)

# Install package if needed
# install.packages("car")
library(car)

# Compute VIF
vif(model)
