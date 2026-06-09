#######################################
#Author - Siddharth Pachpor
#Customer Churn Case Study
#Licenced Under Creative Commons 4,0 (Before using - Please inform the author)
#Date : 9 June 2026
########################################
#Set Path for the data set to get loaded

setwd("use your path")

#Read in the data set
QWE= read.csv("DATASET2.csv",sep = ",", header = T)

#Summary of the data set
summary(QWE)

#general visualization to understand the data set
hist(QWE$CustomerAge, main = "Customer Age Distribution", xlab = "Customer Age", ylab = "Frequency")

boxplot(QWE$CustomerAge, main = "Customer Age", ylab = "months")
#table since it barplot() needs a count and draws bars

barplot(table(QWE$Churn), main = "Churn Distribution", xlab = "Churn", ylab = "Frequency")

CSum = aggregate(Churn ~ CustomerAge, data = QWE, FUN = sum)
barplot(CSum$Churn, xlab = "Customer Age", 
        ylab = "Churn sums", main = "Churn Sums")
axis(1, at = CSum$CustomerAge)

#Testing for relationship between Churn and Customer Age

model1 = glm(Churn ~ CustomerAge, data = QWE, family = "binomial")

summary(model1)
exp(coef(model1)) #odds ratios

# Findings
#CustomerAge is statistically significant (p = 0.0163).
#The relationship is positive.
#Older customers have slightly higher churn odds.
#The effect is relatively small.
#Odds ratio ≈ 1.012.

#AIC = 2551.6 (used later for model comparison).
#CustomerAge improves prediction compared to a model with no predictors.
# CustomeAge has significance with the Churn.
#Business interpretation:
#Every additional month increases churn odds by about 1.2%.(calculated from odds ratio)

model2 =glm(Churn ~ CustomerAge + CHI0, data = QWE, family = "binomial")
summary(model2)

#Findings
#CustomerAge is significant.
#Each additional month increases churn odds by about 2.3%.
#CHI0 is highly significant.
#Higher customer happiness reduces churn.
#Each additional CHI point decreases churn odds by about 0.8%.
#Model 2 performs better than Model 1 because AIC decreased from 2551.6 to 2491.
#Both variables should be kept in the model
#Complete model

#Complete Model (best method after finding two relationships in model 1 and model 2)
model3 = glm(Churn ~ . -Customer_ID, data = QWE, family = "binomial")
summary(model3)

model4 = step(model3)
summary(model4)

exp(coef(model4))

############################################
##########For business decisions############
#Managers usually care about:
#Is it significant? (p-value)
#If yes, how big is the effect? (odds ratio)
############################################