#Program 7: Linear and Multiple Regression Analysis with Interaction Terms
library(MASS)
library(caret)
library(pROC)
library(corrplot)

cat("Missing values:", sum(is.na(Boston)), "\n")
print(head(Boston))

boxplot(Boston$medv, main="Boxplot of Median Home Value (medv)",
        col="lightblue", horizontal=TRUE)

Boston <- subset(Boston, medv < 50)
cat("Rows after removing medv = 50:", nrow(Boston), "\n")

c <- cor(Boston)
corrplot(c, method="circle", tl.cex=0.8)
print(round(sort(c[,"medv"]), 3))

m1 <- lm(medv ~ lstat, data=Boston)
m2 <- lm(medv ~ lstat * rm, data=Boston)

print(summary(m1))
print(summary(m2))

print(data.frame(
  Model=c("medv ~ lstat", "medv ~ lstat * rm"),
  Adj_R2=c(summary(m1)$adj.r.squared, summary(m2)$adj.r.squared),
  AIC=c(AIC(m1), AIC(m2)),
  BIC=c(BIC(m1), BIC(m2))
))

par(mfrow=c(1,2))
plot(m2, which=1)
plot(m2, which=2)
par(mfrow=c(1,1))

set.seed(123)

cv <- train(medv ~ lstat * rm, data=Boston, method="lm",
            trControl=trainControl(method="cv", number=10))

print(cv)

Boston$medv_class <- ifelse(Boston$medv >= 25, 1, 0)

m3 <- glm(medv_class ~ lstat * rm, data=Boston, family="binomial")

r <- roc(Boston$medv_class, predict(m3, type="response"), quiet=TRUE)

plot(r, main="ROC Curve - Logistic Regression", col="blue", lwd=2)

cat("AUC:", round(auc(r), 4), "\n")
