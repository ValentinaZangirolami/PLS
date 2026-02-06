## ----setup, include=FALSE----------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ----------------------------------------------------------------------------------
2 + 3


## ----------------------------------------------------------------------------------
result <- 2 + 3 

result


## ----------------------------------------------------------------------------------

setwd("G:\\Il mio Drive\\XXXVII ciclo\\PLS\\Lab\\final")



## ----------------------------------------------------------------------------------
telco <- read.csv(file = "telco_churndata_pls.csv", header = TRUE, sep = ",")


## ----------------------------------------------------------------------------------
str(telco)


## ----------------------------------------------------------------------------------
head(telco)


## ----------------------------------------------------------------------------------
telco$Tenure


## ----------------------------------------------------------------------------------
telco$ChurnLabel


## ----------------------------------------------------------------------------------
summary(telco$Tenure)


## ----------------------------------------------------------------------------------
boxplot(telco$Tenure)


## ----------------------------------------------------------------------------------
table(telco$ChurnLabel)


## ----------------------------------------------------------------------------------
col_churn <- ifelse(telco$ChurnLabel == "Yes", "black",adjustcolor("lightblue", alpha.f = 0.3))
plot(telco$Longitude, telco$Latitude, col = col_churn, pch = 16,xlab = "Longitudine",ylab = "Latitudine",main = "Mappa geografica dei clienti")


## ----------------------------------------------------------------------------------
boxplot(Tenure ~ ChurnLabel, data = telco)


## ----------------------------------------------------------------------------------
boxplot(AvgMonthlyGBDownload ~ ChurnLabel, data = telco)


## ----------------------------------------------------------------------------------
boxplot(TotalCharges ~ ChurnLabel, data = telco)


## ----------------------------------------------------------------------------------
boxplot(MonthlyCharges ~ ChurnLabel, data = telco)


## ----------------------------------------------------------------------------------
wine.url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/wine-quality/winequality-white.csv"

wine <- read.csv(wine.url, header = TRUE, sep = ";")


## ----------------------------------------------------------------------------------
str(wine)


## ----------------------------------------------------------------------------------
library(rpart)
library(rpart.plot)


## ----------------------------------------------------------------------------------
wine$quality <- as.factor(ifelse(wine$quality < 6, 0, 1))


## ----------------------------------------------------------------------------------
fit.tree <- rpart(quality ~ alcohol, data = wine)
rpart.plot(fit.tree, type = 5, branch = 1, under = TRUE, extra=0, 
           box.palette="Reds")


## ----------------------------------------------------------------------------------
library(caret)


## ----------------------------------------------------------------------------------
install.packages("timechange", repos = "https://cran.mirror.garr.it/CRAN/")


## ----------------------------------------------------------------------------------
cm1 <- confusionMatrix(predict(fit.tree, type="class"), wine$quality)
cm1$table


## ----------------------------------------------------------------------------------
diag(cm1$table)


## ----------------------------------------------------------------------------------
sum(diag(cm1$table))


## ----------------------------------------------------------------------------------
accuracy1 <- sum(diag(cm1$table)) / sum(cm1$table)
accuracy1


## ----------------------------------------------------------------------------------
cols <- ifelse(wine$quality==0, "blue", "red")

# vediamo che rispetto ad una singola variabile, ? difficile distinguere tra
# le due classi, ovvero tra vini di buona e cattiva qualit?
plot(wine$density, wine$alcohol, col=cols, pch=20, 
     ylab="Alcohol", xlab="Densita'")
legend("bottomright", c("bad quality", "good quality"), pch=20, col=c("blue", "red"), bty="n")



## ----------------------------------------------------------------------------------
fit.tree.2v <- rpart(quality ~ alcohol + volatile.acidity, data=wine)
rpart.plot(fit.tree.2v, type = 5, clip.right.labs = TRUE, branch = 1, under = TRUE, extra=0)


## ----------------------------------------------------------------------------------
cm2 <- confusionMatrix(predict(fit.tree.2v, type="class"), wine$quality)
cm2$table 
accuracy2 <- sum(diag(cm2$table)) / sum(cm2$table)
accuracy2


## ----------------------------------------------------------------------------------
fit.tree.3v <- rpart(quality ~ ., data=wine)
rpart.plot(fit.tree.3v, type = 5, clip.right.labs = TRUE, branch = 1, under = TRUE, extra=0)


## ----------------------------------------------------------------------------------
cm3 <- confusionMatrix(predict(fit.tree.3v, type="class"),wine$quality)
cm3$table
accuracy3 <- sum(diag(cm3$table)) / sum(cm3$table)
accuracy3


## ----------------------------------------------------------------------------------
barplot(fit.tree.3v$variable.importance, col = 10)


## ----------------------------------------------------------------------------------
fit.tree.4v <- rpart(quality ~ alcohol + density + volatile.acidity, data=wine)
rpart.plot(fit.tree.4v, type = 5, clip.right.labs = TRUE, branch = 1, under = TRUE, extra=0)


## ----------------------------------------------------------------------------------
cm4 <- confusionMatrix(predict(fit.tree.4v, type="class"),wine$quality)
cm4$table
accuracy3 <- sum(diag(cm4$table)) / sum(cm4$table)
accuracy3

