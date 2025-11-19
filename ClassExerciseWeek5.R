#### Week 5 Class Exercise 1

library(readxl)
data1<-read_excel("ClassExercise_Week5.xlsx", sheet="count_freq", col_names = TRUE)
View(data1)
mean(data1$Data)
median(data1$Data)
var(data1$Data)
sqrt(var(data1$Data))
sd(data1$Data)
min(data1$Data)
max(data1$Data)
range(data1$Data)
max(data1$Data)-min(data1$Data)
summary(data1$Data)
table(data1$Data)

data2<-data.frame(table(data1$Data))
View(data2)
names(data2)
names(data2)[names(data2)=="Var1"]<-"Values"
names(data2)
View(data2)


#### Week 5 Class Exercise 2
# install.packages ("tidyverse")
library(tidyverse)
# If you cannot install tidyverse, install dplyr 
# install.packages("dplyr") 
# library(dplyr) 

# Both dplyr and tidyverse packages have some datasets embedded in them.
# We will be using mtcars dataset









