## Setting the working directory and reading file
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

## Read the data using the 'read.table()' R command because it is an ASCII file
salary_data = read.csv("hw4-s26-Salary-MLR.csv", header = TRUE)
dim(salary_data)

Y_Salary<-salary_data$Salary / 10000
X_Years<-salary_data$YearsExperience

plot(X_Years,Y_Salary,ylab="Salary in 10,000s",xlab="Years of Experience",
     main="Salary by Years of Experience")

model = lm(Y_Salary~X_Years)
summary(model)

X_Ratings<-salary_data$Rating
MLRmodel = lm(Y_Salary~X_Years+X_Ratings)
summary(MLRmodel)