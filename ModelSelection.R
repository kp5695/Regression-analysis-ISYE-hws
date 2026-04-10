## Setting the working directory and reading file
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# Install and load leaps library
# install.packages("leaps")
library(leaps)


## --------------------------------------------------
## VARIABLE SELECTION
## --------------------------------------------------
# Loading the Data
data = read.csv("6414-hw7-s26-Select.csv", header = TRUE)

y <- data$y
x <- data[,c("x1","x2","x3","x4","x5","x6")]

# Compare all subsets using Mallows Cp
out <- leaps(x, y, method="Cp")

# Display models and Cp
cbind(as.matrix(out$which), out$Cp)

# Best model (minimum Cp)
best.model <- which(out$Cp == min(out$Cp))
cbind(as.matrix(out$which), out$Cp)[best.model,]


## ----------------------------------------------------
## FORWARD STEPWISE SELECTION
## ----------------------------------------------------
full <- lm(y ~ x1 + x2 + x3 + x4 + x5 + x6, data=data)
null <- lm(y ~ 1, data=data)

forward.model <- step(null,
                      scope=list(lower=null, upper=full),
                      direction="forward")

summary(forward.model)


## ----------------------------------------------------
## BACKWARD STEPWISE REGRESSION
## ----------------------------------------------------
full <- lm(y ~ x1 + x2 + x3 + x4 + x5 + x6, data=data)

backward.model <- step(full, direction="backward")

summary(backward.model)


## ---------------------------------------------------
## VIF (for full model)
## ---------------------------------------------------
library(car)
full.model <- lm(y ~ x1 + x2 + x3 + x4 + x5 + x6, data=data)
vif(full.model)


