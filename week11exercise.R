# Now that we have some experience with Normal distribution, let's focus on
# predicting population mean from the sample mean. One way to do this is called
# constructing Confidence Intervals.
library(tidyverse)
library(dplyr)
library(ggplot2)
setwd("D:/UNH/SEMESTER 1/BA/pracs")



# Confidence Interval for population mean:

# xbar - z.s/SQRT(n) < mu < xbar + z.s/SQRT(n)

# xbar: sample mean
# z: a value corresponding to confidence level chosen by us
# s: sample's standard deviation
# mu: population mean that is predicted
# n: sample size
# z.s/SQRT(n) : Margin of error

# [ xbar - z.s/SQRT(n), xbar + z.s/SQRT(n)]


# Before constructing your interval, we have to set a confidence level.
# Conclusion will sound like: I am 90% confident that population mean is inside
# the interval.
# for 90% confidence level, z value would be : z = 1.65
# find the cutoff value corresponding to 5% on the left tail. Ignore the negative sign.

abs(qnorm((1-0.9)/2))


# for 95% confidence level, z value would be : z = 1.96
abs(qnorm((1-0.95)/2))

# for 99% confidence level, z value would be : z = 2.58
abs(qnorm((1-0.99)/2))


##### Let's use the body dimensions dataset
bdims<-read.csv("bdims.csv", header=T, sep=",")



# Create a confidence interval at confidence level 99% for variable height.
# Assume that the dataset is a sample. We want to make a prediction on the actual mean height
# of the population. 

# [ xbar - z.s/SQRT(n), xbar + z*s/sqrt(n)]

xbar<-mean(bdims$hgt)
s<-sd(bdims$hgt)
n<-nrow(bdims)
z<-abs(qnorm((1-0.99)/2))

lowerLimit<-xbar - z*s/sqrt(n)
upperLimit<-xbar + z*s/sqrt(n)
#conclusion: i am 99% confident that the population mean/avg height is between 170.07 and 172.22.
## OR 
errorMargin<-z*s/sqrt(n)
##the avg population hgt is 171.14+/- 1.07 in the 99% confident level


# Create a confidence interval at confidence level 90% for variable weight.
xbar2<-mean(bdims$wgt)
s2<-sd(bdims$wgt)
z2<-abs(qnorm((1-0.90)/2))

lowerLimit2<-xbar2 - z2*s2/sqrt(n)
upperLimit2<-xbar2 + z2*s2/sqrt(n)
#conclusion: we are 90% confident that the population mean/avg wgt is between 68.17 and 70.12. 
errorMargin2<-z2*s2/sqrt(n)
##the avg population wgt is 69.14+/- 0.97 in the 90% confident level

