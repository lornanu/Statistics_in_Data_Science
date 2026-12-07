library(ISLR)
library(leaps) #need leaps for bestglm
library(bestglm)
data(Weekly)
#|--------------------------------------------------------------------------------|
#| Variable  | Description                                            | Data Type |
#|--------------------------------------------------------------------------------|
#| Year      | Year data point recorded                               | Numerical |
#|--------------------------------------------------------------------------------|
#| Lag1      | Percentage return one week ago                         | Numerical |
#|--------------------------------------------------------------------------------|
#| Lag2      | Percentage return two weeks ago                        | Numerical |
#|--------------------------------------------------------------------------------|
#| Lag3      | Percentage return three weeks ago                      | Numerical |
#|--------------------------------------------------------------------------------|
#| Lag4      | Percentage return four weeks ago                       | Numerical |
#|--------------------------------------------------------------------------------|
#| Lag5      | Percentage return five weeks ago                       | Numerical |
#|--------------------------------------------------------------------------------|
#| Volume    | Average no. of shares traded (in billions) that week   | Numerical |
#|--------------------------------------------------------------------------------|
#| Today     | Percentage return that week                            | Numerical |
#|--------------------------------------------------------------------------------|
#| Direction | Direction of market return that week                   | Binary    |
#|--------------------------------------------------------------------------------|
'

#------  Data Preparation -------
data <- Weekly #remove today variable

data <- data[, -which(names(data) == "Today")]

data$Direction<-as.numeric(data$Direction)-1 #-1 otherwise we get 1's and 2's

#-------- Exploratory Data Analysis -----------
table(data$Direction)
mean(data$Direction ==1)*100
#stocks were up slightly more than down overall

pairs(data[1:7],col=data[,8]+1) 
#obvious relationship between volume and year, volume of traded shares is increasing over time
#no variable pair is clearly separated which indicates no obvious relationship with Direction
#+1 is the colour scheme

#--------- Logistic Regression ------------
logistic_full <- glm(Direction ~ .,data=data,family="binomial")
#binomial is for when there is just two outcomes, "up" or "down"

summary(logistic_full)

#an increase in Lag2 and Volume are associated with "Up"
#an increase in Year, ;Lag 1,3,4,5 associated with lower probability of "Up"

#only lag2 is significant, so the rest do not greatly contribute to the model

# ------- Best Subset Selection --------------

bss_fit_AIC = bestglm(data, family=binomial, IC="AIC")
bss_fit_AIC$Subsets
best_AIC <- (bss_fit_AIC$ModelReport$Bestk)
#best according to AIC is 2 predictors, Lag1 and Lag2

bss_fit_BIC <-bestglm(data, family=binomial, IC="BIC")
bss_fit_BIC$Subsets
best_BIC <- (bss_fit_BIC$ModelReport$Bestk)
#best according to BIC is 0 predictors, just the intercept


#best subset plot
pnum <-7
par(mfrow=c(1,2))
plot(0:pnum, bss_fit_AIC$Subsets$AIC, xlab="Number of predictors", ylab="AIC", type="b")
points(best_AIC, bss_fit_AIC$Subsets$AIC[best_AIC+1], col="hotpink", pch=16)

plot(0:pnum, bss_fit_BIC$Subsets$BIC, xlab="Number of predictors", ylab="BIC", type="b")
points(best_BIC, bss_fit_BIC$Subsets$BIC[best_BIC+1], col="hotpink", pch=16)


#--------- k-fold Cross-Validation -------------
set.seed(5)
nfolds<-10
n <-nrow(data)
fold_index<-sample(nfolds,n,replace=TRUE)
head(fold_index)

#function that returns the number of times the training set gets a prediction incorrect for the test
logistic_reg_fold_error <- function(X, y, test_data) {
  Xy = data.frame(X, y=y)
  if(ncol(Xy)>1) tmp_fit = glm(y ~ ., data=Xy[!test_data,], family="binomial")
  else tmp_fit = glm(y ~ 1, data=Xy[!test_data,,drop=FALSE], family="binomial")
  phat <- predict(tmp_fit, Xy[test_data,,drop=FALSE], type="response")
  yhat <- ifelse(phat > 0.5, 1, 0) 
  yobs <- y[test_data]
  test_error <- 1 - mean(yobs == yhat)
  return(test_error)
}

fold1 <- fold_index==1 #vector of values corresponding to whether it is in fold1 or not
X <- data[,1:7]
y <- data$Direction
logistic_reg_fold_error(X,y,fold1) #the function automatically excludes the test set from training


#this function is to apply the previous function but to rotate it across 10 folds
general_cv = function(X, y, fold_index, logistic_reg_fold_error) {
  p <- ncol(X) #number of predictors
  Xy <- cbind(X, y=y) #combines x and y into a dataset
  nfolds <- max(fold_index)
  if(!all.equal(sort(unique(fold_index)), 1:nfolds)) {
    stop("Invalid fold partition.")}
  fold_errors <- numeric(nfolds)
  

  for(fold in 1:nfolds) {
  fold_errors[fold] <- logistic_reg_fold_error(X, y, fold_index==fold)
  } #training and testing the 10 folds

  fold_sizes <- numeric(nfolds) #how many data points in each fold
  for(fold in 1:nfolds){
   fold_sizes[fold] <- length(which(fold_index==fold))}
   test_error <- weighted.mean(fold_errors, w=fold_sizes) #accounts for size of folds
   return(test_error)
}

result <- general_cv(X,y,fold_index,logistic_reg_fold_error)   
print(result)
#value of 0.454. not very useful; null classifier is more useful at 50/50!

  