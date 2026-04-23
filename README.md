# Stepwise-Model-Building
Use a for loop that goes from 1 to 100 (L=100).  #Q2 In how many cases do you find a type 1 error associated with the  # global F-statistic if you change K to be N-2? To do this you need to store the  # p value associated with the F-statistic at every iteration of the loop.  
# Model Selection & Predictive Performance Analysis (R)

## Overview
This project evaluates the effectiveness of statistical model selection techniques using simulation-based analysis. It compares AIC and BIC selection methods while analyzing predictive performance on unseen data.

## Problem
Selecting the best regression model is critical for both inference and prediction. However, traditional methods like stepwise selection may lead to overfitting or misleading conclusions.

## Approach
- Simulated datasets with 200 observations and multiple predictors
- Built full linear regression models using all variables
- Evaluated global F-statistic to measure Type I error rates
- Applied backward stepwise selection using:
  - AIC (Akaike Information Criterion)
  - BIC (Bayesian Information Criterion)
- Split data into training and test sets (70/30)
- Compared predictive performance using Mean Absolute Error (MAE)
- Benchmarked against a baseline model (mean prediction)

## Tools & Technologies
- R Studio
- Linear Regression
- Stepwise Model Selection (AIC & BIC)
- ggplot2 (data visualization)
- tidyr (data transformation)

## Results
- Observed frequency of Type I errors across simulations
- Compared R² vs Adjusted R² distributions
- Found differences in predictive accuracy between AIC and BIC models
- Demonstrated that simpler models (BIC) can outperform more complex ones in prediction

## Key Takeaways
- Stepwise selection can be unreliable for inference due to multiple testing bias
- AIC tends to select more complex models, while BIC favors simpler models
- Model performance should be evaluated using out-of-sample prediction, not just fit statistics
- Reinforced the importance of train/test validation in model evaluation


#For these libraries to work you need to install the programs first.
# These are only needed for the plots after the loop. If you are using any other
# packages you are not doing what we have done. 
library(ggplot2)
library(tidyr)
library(ggh4x)
library(ggplot2)
library(tidyr)
library(ggh4x)
library(MASS) 

#Q1 Instructions: Finish the code in order to answer the questions on the homework.
# You will be showing the finished code as you explain your script to do the tasks 
# described below.

# The code is part of what we went over in class 4/7/26 at 9:30 am.
# In order to answer the questions asked on the homework you need to complete the code. You can
# find the full code in the class lecture or figure it out on your own without using any
# additional packages. 

# Use a for loop that goes from 1 to 100 (L=100). 
#Q2 In how many cases do you find a type 1 error associated with the 
# global F-statistic if you change K to be N-2? To do this you need to store the 
# p value associated with the F-statistic at every iteration of the loop. 
# Execute the command in the console to find the number of times you committed type-1 error within 100 iterations in the console.
# Let alpha = 0.05 

# Store r^2 and adjusted r^2 for all the iterations of the loop. 
#Q3 Show where these objects are in the loop 

# Use the step AIC and BIC to choose the best model via the backward stepwise
# selection method starting from the regression model fitted with K-2 independent variables. 
#Q4 Show where these objects are in the loop 

#Q5 What is the problem of stepwise method for inferential problems?
# This was discussed in class, you can give the same example I have given or come up with your own.

# In each iteration of the loop select the "best model" using stepAIC via AIC and then BIC index (2 seperate lines). This model have identified the statistically significant coefficients.
#Q6 Show where these objects are in the loop 

# In each iteration of the loop create training and test dataset, train your model and predict values in the test dataset.
#Q7 Show where these objects are in the loop 

#codes for these are given after the loop: show/run ggplot of r2 and adjusted r2, talk about what you see here
#codes for these are given after the loop: show/run  ggplot MAE of test Y based on AIC selected BIC selected and mean value of Y from training dataset predicting test dataset, talk about what you see here.
#Q8 Give an overview of what you learn looking at these plots, as we have done this in class,


# Q1 Instructions: Finish the code in order to answer the questions on the homework.

# Packages used in class
library(MASS)      # for stepAIC
library(tidyr)     # for pivot_longer
library(ggplot2)   # for ggplot
library(ggh4x)   # for facetted_pos_scales

N=200
K=N-2
L=100

global_p=array(dim=c(L))
rsq=array(dim=c(L))
rad=array(dim=c(L))
mae_AIC=array(dim=c(L))
mae_BIC=array(dim=c(L))
mae_mean=array(dim=c(L))

for(i in 1:L){
  
  
  Y=rnorm(N)
  indep_data=matrix(nrow=N,ncol=K,data=rnorm(N*K))
  all_data=as.data.frame(cbind(Y,indep_data))
  names(all_data)[1]="Y"
  
  model=lm(Y~.,data=all_data)
  summary_model=summary(model)
  
  # Q2: store p-value of global F test
  global_p[i]=1-pf(summary_model$fstatistic[1],
                   summary_model$fstatistic[2],
                   summary_model$fstatistic[3])
  
  # Q3: store R^2 and adjusted R^2
  rsq[i]=summary_model$r.squared
  rad[i]=summary_model$adj.r.squared
  
  # Q4: backward stepwise using AIC and BIC
  step.model_backward_AIC <- stepAIC(model, direction="backward", trace=FALSE)
  step.model_backward_BIC <- stepAIC(model, direction="backward", trace=FALSE, k=log(N))
  
  # Q7: train/test split
  Row_Id <- sample(N, floor(0.7*N))
  train  <- all_data[Row_Id, ]
  test   <- all_data[-Row_Id, ]
  
  # Q6 + Q7: fit selected models on training data
  model_backward_train_AIC <- lm(formula(step.model_backward_AIC), data=train)
  model_backward_train_BIC <- lm(formula(step.model_backward_BIC), data=train)
  
  # Q7: predict on test data
  pred_backward_AIC <- predict(model_backward_train_AIC, newdata=test)
  pred_backward_BIC <- predict(model_backward_train_BIC, newdata=test)
  
  # benchmark model: predict test set using mean of training Y
  pred_mean <- rep(mean(train$Y), nrow(test))
  
  # store MAE
  mae_AIC[i]  <- mean(abs(test$Y - pred_backward_AIC))
  mae_BIC[i]  <- mean(abs(test$Y - pred_backward_BIC))
  mae_mean[i] <- mean(abs(test$Y - pred_mean))
}

# Q2: number of type 1 errors out of 100 iterations
sum(global_p < 0.05, na.rm = TRUE)

#######################################################
# Plot R^2 and Adjusted R^2

rs=as.data.frame(cbind(rsq,rad))
names(rs)=c("rsq","rad")

df_long <- pivot_longer(rs, cols=c(rsq,rad),
                        names_to="Variable", values_to="Value")

scales <- list(
  scale_x_continuous(breaks=c(round(min(rad),0), 0, 1)),
  scale_x_continuous(breaks=c(round(min(rsq),0), 1))
)

ggplot(df_long, aes(x=Value, fill=Variable)) +
  geom_density(alpha=0.5) +
  facet_wrap(~ Variable, scales="free") +
  facetted_pos_scales(x=scales) +
  theme_minimal()

#######################################################
# Plot MAE for AIC, BIC, and mean model

MAE=as.data.frame(cbind(mae_AIC,mae_BIC,mae_mean))
names(MAE)=c("AIC","BIC","mean")

df_long <- pivot_longer(MAE, cols=c(AIC,BIC,mean),
                        names_to="Variable", values_to="Value")

ggplot(df_long, aes(x=Value, fill=Variable)) +
  geom_density(alpha=0.5) +
  facet_wrap(~ Variable, scales="free") +
  theme_minimal()

# Comparison counts
sum(mae_mean > mae_BIC, na.rm = TRUE)
sum(mae_mean > mae_AIC, na.rm = TRUE)
sum(mae_BIC > mae_AIC, na.rm = TRUE)
