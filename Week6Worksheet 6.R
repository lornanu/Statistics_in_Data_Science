library(lmtest)

'1.	Are there outliers in either the Height or Hand.Span columns? Generate boxplots to check. 
Do these outliers suggest erroneous measurements? If so, you can (and should) 
remove them before continuing.'
ISDS2026cleaned <- read.csv('./ISDS2026cleaned3.csv')
boxplot(ISDS2026cleaned$Height, main="Height", ylab="cm", col='lightblue')
boxplot(ISDS2026cleaned$Hand_span, main="Hand Span", ylab="cm",col='lightgreen')
#boxplot(ISDS2026cleaned$UK_shoe_size) # with outliers in EU that we will convert to UK size
ISDS2026cleaned$UK_shoe_size[which(ISDS2026cleaned$UK_shoe_size=="39")]<-6
ISDS2026cleaned$UK_shoe_size[which(ISDS2026cleaned$UK_shoe_size=="41")]<-7.5
boxplot(ISDS2026cleaned$UK_shoe_size, main="UK Shoe Size", col='plum')

'2.	To save typing later, let’s extract the columns into two variables. 
Create a vector He that contains the vector of heights, and a second vector 
HS that contains the hand spans.'
He <- ISDS2026cleaned$Height
HS <- ISDS2026cleaned$Hand_span

### CORRELATION ###

'3.	Plot the hand span values (y-axis) against the height values (x-axis). 
Is there evidence of a linear relationship? 
Use the cor function to assess the strength of that linear relationship.
Hint: Missing values here will mean you will need to include the 
command use=”complete.obs” within the cor function. 
As always, you may need to type that directly into RStudio, 
rather than copying and pasting from this document.'

plot(HS ~ He,main="plot of hand span against height", col='maroon')
cor(HS, He, use="complete.obs") #0.347. not very strong

'4.	Is the cor function what we want to use here? 
Check if the values in each of the two variables are normally distributed.'
shapiro.test(HS) #Normal
shapiro.test(He) #Normal

'5.	Use the method=‘‘spearman’’ argument inside the cor function to generate the rho rank correlation coefficient.'
cor(HS,He, use="complete.obs",method="spearman") #0.369. still not very strong


'6.	Find the Kendall’s tau correlation coefficient.
(Note that here we are considering correlation as a way of checking whether there is any point to applying simple linear regression at all. 
Next week, when we consider multiple linear regressions, we tend to look at pairs of predictor variables using a scatter diagram, hoping we don’t see much in the way of a linear relationship between predictor variables.)'
cor(HS,He, use="complete.obs",method="kendall") #0.266. weak



### REGRESSION ###
#HS=B0 +B1He + e
'7. Use lm to fit hand span HS as a linear function of height He. Save the result of the
regression function to model.'
ISDSmodel <- lm(HS~He)

'8. Note the values of the coefficients (the y-intercept and gradient given). What
meaning can be taken from these values, given the meaning of the predictor and
response variables?'
#the gradient is 0.1145, which means that for every cm height increases, hand span increases by 0.1145. this is a small positive increase
#the intercept is -0.7337. this means that when height is zero, hand span is in the negatives. this isn't particularly useful as hand span cannot be negative, and height cannot be zero. 
#we didn't (couldn't) measure anyone shorter than 158cm so it would be extrapolation.

'9. Use the coef function to extract the coefficients of the fitted linear regression model
as a vector'
coeff <- coef(ISDSmodel)
fitted(ISDSmodel)
resid(ISDSmodel)

'10. Extract the vector of residuals from model, and then use this to compute the sum of
squares of the residuals as lsq.Q.'
lsq.q <- sum(resid(ISDSmodel)^2) #residual sum of squares/SSE

'11. Apply the summary function to model to produce the regression summary for our
example'
summ <- summary(ISDSmodel)

'12. Use the summary output to find the coefficient estimates, the residual standard
error, and the coefficient of determination R^2'
summ

#Rsquared = 0.1203
#RSE = 3.048
'13. Extract the value of R^2 from the summary output as a new variable. What does the
value of R^2 here tell us about the fitted linear model?'
rsquared <- summ$r.squared #0.12. weak

'14. Enter your model into the plot function.'

plot(ISDSmodel)

'15. Evaluate assumptions one, two and four using the first three plots.'
#Q-Q plot shows it's linear-ish and normal
#residual plot shows no pattern so no sign of heteroscedasticity
shapiro.test(resid(ISDSmodel)) #normal double checked


'16. Identify which points have high influence using the fourth plot. Try removing these
points from the data and recalculating the model. Does this make any difference to
a) the performance of the model, b) the extent to which you believe the model
assumptions hold?'
#the plot doesn't show any data point close to cook's distance which suggests no influential points.
length(which(cooks.distance(ISDSmodel)>1)) #and indeed confirming no data point is above cook's d of 1
#thus no need to remove any influential cases.

'17. Evaluate assumption three by calculating the autocorrelation of the residuals for
model. Does our assumption of independence hold?'

# Perform Durbin-Watson test
dw_test <- dwtest(ISDSmodel)
print(dw_test) #IF DW is close to 2, suggests no autocorrelation. ours is 2.35, p=0.87. so suggests that independence holds



