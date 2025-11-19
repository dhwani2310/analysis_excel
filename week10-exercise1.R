setwd("D:/UNH/SEMESTER 1/BA/pracs")
library(dplyr)
library(ggplot2)
die<-c(1,2,3,4,5,6)

?sample()
sample_of_5<-sample(die,5,replace=T)
mean(sample_of_5)
sample(die,5,replace=T)%>%mean()
#repeat the process about 1000 times:
#roll the die 5 times and take the mean
sample_means<-replicate(1000,sample(die,5,replace=T)%>%mean())
sample_mean<-data.frame(sample_means)
ggplot(sample_mean, aes(x=sample_means))+geom_histogram()
#base R
hist(sample_mean$sample_means)
#another example
population<-runif(1000,min=0,max=1)
hist(population)

sample_size<-20
num_sample<-500

sample_mean<-replicate(num_sample,sample(population,sample_size,replace=T)%>%mean())
sample_mean<-data.frame(sample_mean)
ggplot(sample_mean,aes(x=sample_mean))+geom_histogram()
mean(sample_mean$sample_mean)
mean(population)

