## Setting the working directory and reading file
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
data = read.csv("S26-HW3-baseball.csv",header=TRUE)

Y_Wins<-data$W
X_BA<-data$BA

## 1.Construct a scatter plot of y versus x
plot(X_BA,Y_Wins,ylab="Number of Wins",xlab="Team Batting Averages",
     main="Wins vs. Batting Averages")

cor(Y_Wins,X_BA)
model = lm(Y_Wins~X_BA)
summary(model)
coef(model)

confint(model, "X_BA", level = 0.95)
qt(0.995, df = 28)

# New Batting Average
new_BA <- data.frame(X_BA = 0.254)

# 1. Point estimate of expected Wins
point_estimate <- predict(model, newdata = new_BA)
point_estimate

# 2. 95% Confidence Interval for the mean Wins
conf_int <- predict(model, newdata = new_BA, interval = "confidence", level = 0.95)
conf_int

# 1. 95% Prediction Interval for a new observation
pred_int <- predict(model, newdata = new_BA, interval = "prediction", level = 0.95)
pred_int

# 2. Compare half-lengths
conf_half_length <- (conf_int[,"upr"] - conf_int[,"fit"] )
pred_half_length <- (pred_int[,"upr"] - pred_int[,"fit"] )

cat("CI half-length:", conf_half_length, "\n")
cat("PI half-length:", pred_half_length, "\n")



# New Batting Average
new_BA2 <- data.frame(X_BA = 0.222)

# Point estimate of expected Wins
point_estimate2 <- predict(model, newdata = new_BA2)
point_estimate2

# 95% Confidence Interval for the mean Wins
conf_int2 <- predict(model, newdata = new_BA2, interval = "confidence", level = 0.95)
conf_int2

# Compare half-lengths with previous CI (BA = 0.254)
conf_half_length2 <- (conf_int2[,"upr"] - conf_int2[,"fit"] )
conf_half_length_prev <- conf_half_length  # from BA = 0.254

cat("CI half-length at BA=0.222:", conf_half_length2, "\n")
cat("CI half-length at BA=0.254:", conf_half_length_prev, "\n")



# Predicted Wins
Y_hat <- predict(model)

# Total sum of squares
Syy <- sum((Y_Wins - mean(Y_Wins))^2)

# Regression sum of squares
SSR <- sum((Y_hat - mean(Y_Wins))^2)

# Error sum of squares
SSE <- sum((Y_Wins - Y_hat)^2)

# R-squared
R2 <- SSR / Syy * 100  # as percentage

cat("Total sum of squares (Syy):", Syy, "\n")
cat("Regression sum of squares (SSR):", SSR, "\n")
cat("Error sum of squares (SSE):", SSE, "\n")
cat("Percent variability explained (R^2):", R2, "%\n")





# Residuals
res <- residuals(model)
fitted_vals <- fitted(model)

# 1. Q-Q plot for normality of residuals
qqnorm(res, main = "Normal Q-Q Plot of Residuals")
qqline(res, col = "red")

# 2. Histogram of residuals
hist(res, breaks = 10, main = "Histogram of Residuals", xlab = "Residuals", col = "lightblue")

# 3. Residuals vs. Fitted values (checking constant variance / homoscedasticity)
plot(fitted_vals, res,
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residuals vs. Fitted Values",
     pch = 19, col = "blue")
abline(h = 0, col = "red", lwd = 2)

# 4. Residuals vs. Batting Average (X_BA) (another check for pattern)
plot(X_BA, res,
     xlab = "Batting Average",
     ylab = "Residuals",
     main = "Residuals vs. Batting Average",
     pch = 19, col = "darkgreen")
abline(h = 0, col = "red", lwd = 2)


