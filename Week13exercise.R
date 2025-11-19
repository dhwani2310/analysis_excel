
########################### Two sample t-test#######################
library(dplyr)
library(ggplot2)
setwd("D:/UNH/SEMESTER 1/BA/pracs")

# The test procedure is very similar to one sample tests: we use a t-test. 

# PAIRED T-TEST
# We use a paired t test when we use the same set of subjects, such as patients, and
# apply two different treatments on them (such as Pill-A and Pill-B on the same patient),
# to see which treatment is more effective.
# We investigate if there is any overall difference between each treatment:
# No difference, or some difference.
# The difference is mu1 - mu2

# H0: diff = 0
# Ha: diff != 0

# Alternatively:
# H0: mu1 - mu2 = 0
# Ha: mu1 - mu2 != 0

# Alternatively:
# H0: mu1 = mu2
# Ha: mu1 != mu2


# To test these hypotheses, we can use a t test using t.test().

# After constructing the hypothesis, we follow the standard procedure applying a t-test.
# This will be a two sided test.

# t.test(datasetA, datasetB, paired=TRUE)



# Example1
# 12 people used 2 different software for an analytics problem. Their evaluations of the software performances are given below. 
# Test if the performance of the two software (as perceived by the people)
# are different in terms of the evaluations at significance level alpha = 5%.
# NOTE: 5-Excellent, 1-Poor

# Data:
software_a=c(5,3,4,4,3,3,4,4,4,5,3,4)
software_b=c(4,4,3,2,5,4,4,3,3,2,3,4)
#1. build hypothesis
#HO:mu1=mu2
#HA:mu1!=mu2
t.test(software_a, software_b, paired=TRUE)

#conclusion: Since pvalue (0.3177). we failed to reject HO
#these two software perform similarly at the 95% conf. level





# Example2:
# We are investigating if textbook prices are the same at the bookstore and on the Internet.		
# To figure this out, we collected data from our bookstore and from Amazon.com for the same		
# exact titles. Data is given below. Confidence level is 90%.
# Test if the average book prices are the same at both places.

bookstore = c(55,160,65,140,120,99,190,65,90,100)
Amazon = c(40,145,55,135,115,60,200,60,80,90)
#1. build hypothesis
#HO:mu1=mu2
#HA:mu1!=mu2
t.test(bookstore, Amazon, paired=TRUE)

#conclusion: since pvalue (0.02558)<alpha(0.1) ,we reject HO
#these sellers are different in terms of book prices at conf. level 90%





# Example-3

# To answer this question, use ncbirths.csv data. This is about data on 
# smoking and non smoking mothers. 

nc <- read.csv("ncbirths.csv", header=TRUE, sep=",")



# Using ncbirths dataset, test if mean baby weights are different between smoking and non-smoking
# mothers. Use alpha 10%. 
#NOTE: You can use "function" notation with a tilde '~' character since these are categorical data.
##### Conduct a hypothesis test evaluating whether the average weight gained by 
# younger mothers is different from the average weight gained by mature mothers.
# alpha = 10%

# a) Write the hypotheses
#HO:mu1=mu2 baby weights are same for both mature and younger moms
#HA:mu1!=mu2 baby weights are different for mature and younger moms


# b) Do the test
t.test(nc$gained~nc$mature ,conf.level=0.90)
# c) Write your conclusion
#conclusion: since pvalue(0.1704)>alpha(0.10) we failed to reject null hypothesis
#weight gained during pregnancy is not different on avg for younger and mature mothers at conf.level 90%



#### Test if there is any difference in terms of pregancy weeks between smoker and nonsmoker mothers?
# Conf.level = 95% 

# a) Write the hypotheses
#HO:mu1=mu2 pregnancy weeks are same for both smokers and non smokers 
#HA:mu1!=mu2 pregnancy weeks are different for smokers and non smokers 

# b) Do the test
t.test(nc$weeks~nc$habit ,conf.level=0.95)

# c) Write your conclusion
#conclusion: since pvalue(0.6044)>alpha(0.05), we fail to reject null hypothesis
#no.of.weeks of pregnancy are not different in avg for both smoking and non smoking mothers at 95% conf,level





######################### Two Categorical Variables and Chi-Square Test############################
# When we have two categorical variables under study, we usually
# investigate if there are any relationship between these 
# two variables. For example, we test if the customer satisfaction
# (Happy, Unhappy) is related to product color (Red, Green, Blue).
# In other words, we wonder if the change in color is associated with
# change in customer satisfaction.

# For this purpose, we summarize the data
# using a two-way table describing counts for combinations of 
# outcomes for the two variables. In this case, we often would
# like to know: are these variables related in any way?
# That is, are they dependent, or independent?
# Dependent means they are somehow related.
# Independent means they are not related.

# We apply Chi-Square Test of Independence.
# Procedure:
# 1) Construct your hypotheses:
#      H0: The variables are independent (i.e. They are unrelated) 
#      Ha: The variables are dependent (They are related somehow)

#      H0: The variables are independent (i.e. They are unrelated) 
#      Ha: The variables are NOT INdependent (They are related somehow)





# 2) We need to calculate p-value. Chi-Square distribution
# is used. It looks like a right skewed normal distribution
# with ALL the values are positive. Create a summary table first.

# 3) We use R function chisq.test() and look at the p-value.
# If p<alpha, reject H0 (meaning the variables are dependent, related)
#    Otherwise, reject Ha (meaning the variables are independent, unrelated)



# Example 1
# A survey was conducted at two hotels if customers are satisfied 
# with the service they received. Surveys were analyzed and 
# a summary table is constructed and shown below:

# The two variables are:
# Satisfied: YES, NO
# Hotels: HOTEL1, HOTEL2

#     Hotel1   Hotel2
# yes   163     154
# no     64     108

# Question: Is there any difference between these two hotels
# in terms of guest satisfaction?
# Test it at alpha = 5%
 
chisq_data<- data.frame(Hotel1=c(163,64), Hotel2=c(154,108))
rownames(chisq_data)=c("yes","no")

#1. build hypothesis
#HO:the 2 variables (hotel1,hotel2)are independent
#HA:the 2 variables (hotel1,hotel2)are not independent
#2run the test 
chisq.test(chisq_data)
##conclusion: since pvalue(0.00357)<alpha(0.05) we reject HO
#the hotel variable is dependent on the satisfaction variable or vice versa
# in other words, as the hotel brand changes, the satisfaction changes too at 95% conflevel


# Example 2
# ncbirths dataset


# Is there a difference between marital status
# in terms of smoking habit? # Test it at alpha = 5%
#build hypothesis
#HO: the 2 variables (maritial,habit) are independent
#HA: the 2 variables (maritial,habit) are not independent

#run the test
chisq.test(nc$marital, nc$habit)

##conclusion: since pvalue(0.009981)<aplha(0.05)we reject HO
#these 2 variables(maritial, habit) are not independent


# Example 3
# is there any difference between mother's maturity
# in terms of premature birth? Test it at alpha 10% level.

#build hypothesis
#HO: the 2 variables (maritial,prenie) are independent
#HA: the 2 variables (maritial,premie) are not independent
#run the test
chisq.test(nc$mature, nc$premie)

#conclusion: pvalue(0.5333)>alpha(0.1) we can not reject HO
#these 2 variables (mature, prmie)are independent


#################################Measures of Association and Linear Regression###################################
#########Correlation##########
temperature <- c(78,79,80, 80,82,83,85,86, 87, 87, 88, 88, 90, 92)
sales <- c(23,22,24,22,24,26,27,25, 28, 26, 29,30,31,31)

library(tidyverse)
library(dplyr)
sales_df<-data.frame(temperature,sales)
ggplot(sales_df, aes(x=temperature, y=sales))+geom_point(color="blue")
cov(temperature, sales)

cor(temperature,sales)
#if calculates cor, coeff is close to 1 there is a strong and positive relationship between variance 
#if calculates cor, coeff is close to -1 there is a strong and negative relationship between variance 


#### simple linear regression ####
advertising_df<-read.csv("advertising.csv", header=T ,sep=",")

#visualize
ggplot(advertising_df, aes(x=advertising, y=sales))+geom_point(color="green")+ geom_smooth(method = lm)

#correlation
cor(advertising_df$advertising, advertising_df$sales)
#calculate correlation coefficient is 0.9525315
#indicates that there is a strong and positive relation between advertising and sales.

#build a model
adv_model<-lm(sales~advertising, data=advertising_df)
summary(adv_model)

#p value for advertising is very small so we reject HO and 
#claim that there is a relation between variables
#formula or function f(x) sales(y) = 8.376 + 11.196*advertising

#lets calculate $150k on advertising and estimate the sales
sales<- 8.376 + 11.196*150
#baesd on the data we have if we spend 150k usd the sales will be 1687.776k


#### multiple linear regression ####
marketing_df<-read.csv("marketing.csv", header=T ,sep=",")
ggplot(marketing_df, aes(x=youtube, y=sales))+geom_point(color="orange")+ geom_smooth(method = lm)#0.78
ggplot(marketing_df, aes(x=facebook, y=sales))+geom_point(color="pink")+ geom_smooth(method = lm)#0.57
ggplot(marketing_df, aes(x=newspaper, y=sales))+geom_point(color="brown")+ geom_smooth(method = lm)#0.22


cor(marketing_df$youtube, marketing_df$sales)
cor(marketing_df$facebook, marketing_df$sales)
cor(marketing_df$newspaper, marketing_df$sales)

predicted_sales<-lm(sales~youtube+facebook+newspaper, data=marketing_df)
summary(predicted_sales)
#pvalue for newspaper is very high and it is recommended that newspaper should be exluded.

#rebuild the model
predicted_sales<-lm(sales~youtube+facebook, data=marketing_df)
summary(predicted_sales)

#predicted_sales= 3.50532+ 0.04575*youtube + 0.18799*facebook
