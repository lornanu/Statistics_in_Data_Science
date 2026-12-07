data <- read.csv("diabetes.csv")
library(leaps)
library(caret)
# ------ EDA ------------
'1.	Look at the first six rows of the data. What do you notice about the values for age, sex, 
BMI, and average blood pressure?'
head(data)
#it looks like the predictors were transformed to have a column mean of zero (when rounded to 9dp)

'2.	Check that each of the 10 predictor variables has been standardised to have the properties described above.'
round(colMeans(data),9)
#yep. and response variable is normal

'3.	Use the plot function to create an 11 x 11 grid showing scatter diagrams which compare every combination of
the 11 variables. Are there any possible issues with multicollinearity?'
plot(data)

'4.	Use the cor function to find which two predictor variables have the strongest correlation between them.'
#tch x hdl = -0.7384927
#ldl x tc = 0.8966630
    

# ------ Full Model ------
'5. Fit the full model using the code below:'

lsq_fit <- lm(dis ~ ., data=data)

'Generate the summary of the lsq_fit model. '
summary(lsq_fit)
'6. Consider the column of Pr(>|t|)values in the model summary. Each value in that column represents the p-value for a hypothesis test. 
For a given row, the null hypothesis is that the value of β_j for the corresponding predictor variable is actually zero.
Are there any predictor variables these p-values suggest might be worth removing from the model, to see what heppens?'
#Yes, the highest p values are worth investigating.
#p(age) = 0.87, p(hdl) = 0.63


'7.The R^2 value is 0.5177, and the adjusted-R^2 value is 0.5066. How can we interpret these two values?'
#around 51% of the variance is explained by the model. It's okay but not great
'R can calculate the estimates the full model would give us for each of the data points we have in the diabetes data set. Find these values by using the code below:'

yhat <- predict(lsq_fit, data)

'8. Compare these values to the true values of the response variable in the data. Does our model seem to be making good estimates? '
diff <- (data$dis - yhat) #prediction vs actual
diff
#it's quite far off for some of the variables

'9.Use the yhat values to calculate SSE, the error sum of squares, and MSE, the mean sum of squares error. We also sometimes refer to this latter 
alue as the training error, because it is a measurement of the amount of error our model displays when predicting the same values used to train 
that model.'
SSE <- sum((diff)^2) #sum of (squared differences)
SSE

MSE <-SSE/nrow(data) #SSE/n
MSE #AKA training error

# -------- Best Subset Selection --------
pnum <- 10 
#number of predictor variables
#nvmax = consider this number of variables for the model
#"exaustive" is what makes it best subset selection, as other methods can be used in this function
bss_fit <- regsubsets(dis ~., data=data, method="exhaustive",nvmax=pnum)
summary(bss_fit)
'10.	What happens if you reduce the value of nvmax in the code?'
#bss_fit <- regsubsets(dis ~., data=data, method="exhaustive",nvmax=5)
#summary(bss_fit)
bss_summary <- summary(bss_fit)
#it just considers up to that many predictor variables


'11.	What is the role of the input “dis ~ .” ? What happens if you put in a different linear model?'
#dis is the response variable and the . represents every other variable not mentioned in the equation, i.e. all 10 predictors
#if you only specify e.g. bmi and age, then the lm will just include those

'12.Which of the 10 models is judged best according to:
Adjusted-R^2?
Mallow’s C_p?
The Bayesian Information Criterion (BIC)?'
best_adjr2 <- which.max(bss_summary$adjr2) #8 vars is highest, but not by a lot.
best_cp <- which.min(bss_summary$cp) #6 vars is the lowest aka best by this metric.
best_bic <- which.min(bss_summary$bic) #5 vars according to BIC.
best_adjr2
best_cp
best_bic

## Create multi-panel plotting device
par(mfrow=c(2,2))
## Produce plots, highlighting optimal value of k
plot(1:pnum, bss_summary$adjr2, xlab="Number of predictors", ylab="Adjusted Rsq", type="b")
points(best_adjr2, bss_summary$adjr2[best_adjr2], col="red", pch=16)
plot(1:pnum, bss_summary$cp, xlab="Number of predictors", ylab="Cp", type="b")
points(best_cp, bss_summary$cp[best_cp], col="red", pch=16)
plot(1:pnum, bss_summary$bic, xlab="Number of predictors", ylab="BIC", type="b")
points(best_bic, bss_summary$bic[best_bic], col="red", pch=16)



#6 variables seems pretty optimal for all 3 measurements
#vars = sex, bmi, map, tc, ldl ltg

# ------- k-fold Cross Validation ---------
approach <- trainControl(method="cv", number=10)
#folds = 10

model_kfold= train(dis~.,data=data, method="lm", trControl = approach)

'13.	Generate the summary of the 10-fold cross validation process for the diabetes data.'
print(model_kfold)

'14.	Find the 10 values of RMSE for the 10-fold cross-validation process on the diabetes data, 
and confirm their mean value is the one given by the summary for the process. 
Do the same for the R^2 values and MAE values.'
colMeans(model_kfold$resample[,1:3])
#they are the same

'15.Create a model model_kfold2 by rerunning the Section 4 code without setting the seed, 
and compare the 10-fold cross-validation summary you obtain with the one for model_kfold '
model_kfold2= train(dis~.,data=data, method="lm", trControl = approach)
print(model_kfold2)
#they are different because no seed was set and the folds are pseudo-randomly generated

'Now create models model_kfold3 and model_kfold4 by rerunning the Section 4 code, but this time set the 
seed to 1 before re-running the code each time. 
Compare the 10-fold cross-validation summaries you obtain for these two models, and with those 
for model_kfold and model_kfold2.'
set.seed(1)
model_kfold3= train(dis~.,data=data, method="lm", trControl = approach)
print(model_kfold3)

set.seed(1)
model_kfold4= train(dis~.,data=data, method="lm", trControl = approach)
print(model_kfold4)
#same as model 3 because set the seed.


#------ Putting It Together -----------
'16. 	Perform cross validation on each of the three models identified in Section 3 as being the best model in terms of 
i) adjusted-R^2, 
ii) BIC, and 
iii) Mallow’s C_p.

Which of these three models is best overall according to
	The average root mean square error?
	The average R^2 value?
	The average mean absolute error?'

set.seed(1)
mod1= train(dis~.-hdl-age,data=data, method="lm", trControl = approach)
set.seed(1)
mod2= train(dis~.-hdl-age-tch-glu,data=data, method="lm", trControl = approach)
set.seed(1)
mod3= train(dis~.-tch-age-tc-glu-ldl,data=data, method="lm", trControl = approach)


print(mod1)
print(mod2) #best RMSE, Best R2, Best MAE
print(mod3)

'Do these metrics, applied using cross-fold validation, suggest the same model or models as being “best” as those suggested in Section 3?
(Hint: Set the seed to 1 each time, to ensure the comparisons are made using the same training/test sets each time (and so you can check your answers with mine!)'
#Yes, we decided 6 was best and indeed in this case 6 has the best scores.

'Why do you think the approach to k-fold cross-validation introduced here calculatesan average R^2 value, 
rather than an average adjusted-R^2 value? Is this a limitation in the approach?'
#It's not a limitation - R^2adj is best for in-sample validation. K-fold uses out-sample validation so it's not needed
#the cross validation process already penalises over-fitting so R^2adj is not necessary on top of that.
