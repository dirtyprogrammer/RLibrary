library(MASS)
## Warning: package 'MASS' was built under R version 4.4.3
library(ggplot2)
## Warning: package 'ggplot2' was built under R version 4.4.3
library(caret)
## Warning: package 'caret' was built under R version 4.4.3
## Loading required package: lattice
library(car)
## Warning: package 'car' was built under R version 4.4.3
## Loading required package: carData
## Warning: package 'carData' was built under R version 4.4.2
library(pROC)
## Warning: package 'pROC' was built under R version 4.4.3
## Type 'citation("pROC")' for a citation.
##
## Attaching package: 'pROC'
## The following objects are masked from 'package:stats':
##
## cov, smooth, var
library(dplyr)
## Warning: package 'dplyr' was built under R version 4.4.3
##
## Attaching package: 'dplyr'
## The following object is masked from 'package:car':
##
## recode

## The following object is masked from 'package:MASS':
##
## select
## The following objects are masked from 'package:stats':
##
## filter, lag
## The following objects are masked from 'package:base':
##
## intersect, setdiff, setequal, union
library(corrplot)
## Warning: package 'corrplot' was built under R version 4.4.3
## corrplot 0.95 loaded
data("Boston")
head("Boston")
## [1] "Boston"
sum(is.na(Boston))
## [1] 0
summary(Boston)
## crim zn indus chas
## Min. : 0.00632 Min. : 0.00 Min. : 0.46 Min. :0.00000
## 1st Qu.: 0.08205 1st Qu.: 0.00 1st Qu.: 5.19 1st Qu.:0.00000
## Median : 0.25651 Median : 0.00 Median : 9.69 Median :0.00000
## Mean : 3.61352 Mean : 11.36 Mean :11.14 Mean :0.06917
## 3rd Qu.: 3.67708 3rd Qu.: 12.50 3rd Qu.:18.10 3rd Qu.:0.00000
## Max. :88.97620 Max. :100.00 Max. :27.74 Max. :1.00000
## nox rm age dis
## Min. :0.3850 Min. :3.561 Min. : 2.90 Min. : 1.130
## 1st Qu.:0.4490 1st Qu.:5.886 1st Qu.: 45.02 1st Qu.: 2.100
## Median :0.5380 Median :6.208 Median : 77.50 Median : 3.207
## Mean :0.5547 Mean :6.285 Mean : 68.57 Mean : 3.795
## 3rd Qu.:0.6240 3rd Qu.:6.623 3rd Qu.: 94.08 3rd Qu.: 5.188
## Max. :0.8710 Max. :8.780 Max. :100.00 Max. :12.127
## rad tax ptratio black
## Min. : 1.000 Min. :187.0 Min. :12.60 Min. : 0.32
## 1st Qu.: 4.000 1st Qu.:279.0 1st Qu.:17.40 1st Qu.:375.38
## Median : 5.000 Median :330.0 Median :19.05 Median :391.44
## Mean : 9.549 Mean :408.2 Mean :18.46 Mean :356.67
## 3rd Qu.:24.000 3rd Qu.:666.0 3rd Qu.:20.20 3rd Qu.:396.23
## Max. :24.000 Max. :711.0 Max. :22.00 Max. :396.90
## lstat medv
## Min. : 1.73 Min. : 5.00

## 1st Qu.: 6.95 1st Qu.:17.02
## Median :11.36 Median :21.20
## Mean :12.65 Mean :22.53
## 3rd Qu.:16.95 3rd Qu.:25.00
## Max. :37.97 Max. :50.00
boxplot(Boston$medv,
        main= "Boxplot of Median Value of Homes (medv)")

Boston<- Boston %>% filter(medv<50)
cor_matrix <- cor(Boston)
corrplot(cor_matrix, method= "circle")

#Simple Linear Regression
simple_model <- lm(medv~lstat, data= Boston)
#Display model summary
summary(simple_model)
##
## Call:
## lm(formula = medv ~ lstat, data = Boston)
##
## Residuals:
## Min 1Q Median 3Q Max
## -13.992 -3.313 -0.941 1.914 21.246
##
## Coefficients:
## Estimate Std. Error t value Pr(>|t|)
## (Intercept) 32.54041 0.48150 67.58 <2e-16 ***
## lstat -0.84374 0.03268 -25.82 <2e-16 ***
## ---
## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
##
## Residual standard error: 5.119 on 488 degrees of freedom
## Multiple R-squared: 0.5774, Adjusted R-squared: 0.5765
## F-statistic: 666.6 on 1 and 488 DF, p-value: < 2.2e-16
#Multiple regression model
multiple_model <- lm(medv~ lstat*rm, data=Boston)

#Display model summary
summary(multiple_model)
##
## Call:
## lm(formula = medv ~ lstat * rm, data = Boston)
##
## Residuals:
## Min 1Q Median 3Q Max
## -21.3064 -2.4982 -0.3056 1.8635 18.4779
##
## Coefficients:
## Estimate Std. Error t value Pr(>|t|)
## (Intercept) -25.99970 3.07045 -8.468 2.98e-16 ***
## lstat 1.97178 0.17761 11.102 < 2e-16 ***
## rm 9.01216 0.46519 19.373 < 2e-16 ***
## lstat:rm -0.43817 0.02976 -14.723 < 2e-16 ***
## ---
## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
##
## Residual standard error: 3.845 on 486 degrees of freedom
## Multiple R-squared: 0.7625, Adjusted R-squared: 0.761
## F-statistic: 520 on 3 and 486 DF, p-value: < 2.2e-16
# MOdel Performance Evaluation
adjusted_R2 <- summary(multiple_model)$adj.r.squared
AIC_value <- AIC(multiple_model)
BIC_value <-BIC(multiple_model)
cat("Adjusted R^2:",adjusted_R2, "\n")
## Adjusted R^2: 0.7609872
cat("AIC",AIC_value,"\n")
## AIC 2716.448
cat("BIC",BIC_value,"\n")
## BIC 2737.42
plot(multiple_model,
     which=1,
     main="Residuals vs Fitted Plot")

#REsidual Vs Fitted Plot
plot(multiple_model,
     which=1,
     main="Residuals vs Fitted Plot")

#Q-Q PLOT
plot(multiple_model,
     which=2,
     main="Normal Q-Q plot")

#Cross Validation
set.seed(123)
train_control <- trainControl(
  method = "cv",
  number=10
)
cv_model <- train(
  medv ~ lstat *rm,
  data = Boston,
  method= "lm",
  trControl= train_control
)
#Display cross-validation
print(cv_model)
## Linear Regression
##
## 490 samples
## 2 predictor
##
## No pre-processing
## Resampling: Cross-Validated (10 fold)
## Summary of sample sizes: 441, 441, 442, 441, 441, 440, ...
## Resampling results:
##
## RMSE Rsquared MAE
## 3.855714 0.7597212 2.868657

##
## Tuning parameter 'intercept' was held constant at a value of TRUE
#Convert medv into binary classification
Boston$medv_class <- ifelse(Boston$medv >=25,1,0)
#Fit logistic regression model
logistic_model <- glm(
  medv_class ~ lstat * rm,
  data = Boston,
  family = "binomial"
)
#Display model summary
summary(logistic_model)
##
## Call:
## glm(formula = medv_class ~ lstat * rm, family = "binomial", data = Boston)
##
## Coefficients:
## Estimate Std. Error z value Pr(>|z|)
## (Intercept) -19.80238 7.45022 -2.658 0.00786 **
## lstat -0.02301 0.75334 -0.031 0.97563
## rm 3.29921 1.12727 2.927 0.00343 **
## lstat:rm -0.03989 0.11492 -0.347 0.72851
## ---
## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
##
## (Dispersion parameter for binomial family taken to be 1)
##
## Null deviance: 536.34 on 489 degrees of freedom
## Residual deviance: 254.70 on 486 degrees of freedom
## AIC: 262.7
##
## Number of Fisher Scoring iterations: 8
#Predict probabilities
pred_probs <- predict(
  logistic_model,
  type="response"
)
#compute ROC curve
roc_curve <- roc(
  Boston$medv_class,
  pred_probs
)
## Setting levels: control = 0, case = 1
## Setting direction: controls < cases

#plot Roc Curve
plot(
  roc_curve,
  main="ROC Curve for Logistic Regression Model",
  col="blue"
)
abline(a=0,b=1,lty=2,col="red")

#Display Auc
cat("AUC:",auc(roc_curve),"\n")
## AUC: 0.9392864