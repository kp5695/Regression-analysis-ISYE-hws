## Setting the working directory and reading file
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

## Load data
data = read.csv("6414-hw7-s26-Baseball-Hits.csv", header = TRUE)

# Check structure
str(data)

# Fit logistic regression model
model <- glm(HIT ~ PITCHQ + EXP + RIGHT, 
             data = data, 
             family = binomial)

# View results
summary(model)



# Null model (intercept only)
model_null <- glm(HIT ~ 1, data = data, family = binomial)

# Likelihood Ratio Test
anova(model_null, model, test = "Chisq")

summary(model)$coefficients

# Extract coefficient and SE for EXP
beta_exp <- coef(summary(model))["EXP", "Estimate"]
se_exp   <- coef(summary(model))["EXP", "Std. Error"]

# Compute CI manually
lower <- beta_exp - 1.96 * se_exp
upper <- beta_exp + 1.96 * se_exp

c(lower, upper)

## -----------------------------
## CASE 1: High Quality Pitcher (PITCHQ=3)
## -----------------------------
new_high <- data.frame(PITCHQ = 3, EXP = 8, RIGHT = 0)

predict(model, newdata = new_high, type = "response")

## ------------------------------
## CASE 2: Low Quality Pitcher (PITCHQ=1)
## ------------------------------
new_low <- data.frame(PITCHQ = 1, EXP = 8, RIGHT = 0)

predict(model, newdata = new_low, type = "response")

## ----------------------------------
## Log odds ratio vs odds ratio
## ----------------------------------
coef(model)["EXP"]

exp(coef(model)["EXP"])
