setwd("D:/UNH/SEMESTER 1/BA/pracs")
list.files()
library(readxl)
library(tidyverse)
library(dplyr)
library(ggplot2)

##box-plot
houseprice<-read_excel("week9data.xlsx", sheet="houseprice", col_names=TRUE)
summary_price<-summary(houseprice$price)
ggplot(houseprice,aes(y=price))+geom_boxplot()
ggplot(houseprice,aes(y=price))+geom_boxplot(color="red",fill="green")+
  theme_classic()+scale_y_continuous(breaks=seq(100000,500000,by=50000))
Q1<-summary_price[2]
Q3<-summary_price[5]
lowerbound<-Q1-1.5*IQR(houseprice$price)
upperbound<-Q3+1.5*IQR(houseprice$price)

##multiple boxplots
mpg_data<-read_excel("week9data.xlsx", sheet="mpg", col_names=TRUE)
ggplot(mpg_data,aes(x=manufacturer,y=cty, fill=manufacturer))+geom_boxplot()+theme_dark()
ggplot(mpg_data,aes(x=as.factor(cyl),y=hwy, fill=manufacturer))+geom_boxplot()+theme_dark()
ggplot(mpg_data,aes(x=class,y=hwy, fill=manufacturer))+geom_boxplot()+theme_dark()

##stem and leaf
stemLeaf<-read_excel("week9data.xlsx", sheet="stemleaf", col_names=TRUE)
stem(stemLeaf$Data, scale=1)
stem(stemLeaf$Data, scale=2)

##histogram
mpg_histogram<-read_excel("week9data.xlsx", sheet="mpg", col_names=TRUE)
ggplot(mpg_histogram,aes(x=cty))+geom_histogram()
summary(mpg_histogram$cty)
ggplot(mpg_histogram,aes(x=cty))+geom_histogram(bins=10,color="blue",fill="pink")+theme_dark()
numberofbins<-round(sqrt(length(mpg_histogram$cty)))

ggplot(mpg_histogram,aes(x=cty))+geom_histogram(bins=numberofbins,color="blue",fill="pink")+theme_dark()

install.packages("moments")
library(moments)
kurtosis(mpg_histogram$cty)
skewness(mpg_histogram$cty)


##SCATTER PLOT
mpg_scatterplot<-read_excel("week9data.xlsx", sheet="mpg", col_names=TRUE)

ggplot(mpg_scatterplot,aes(x=displ, y=cty))+geom_point()+geom_point(color="yellow",size=2)+theme_dark() #negative relationship
ggplot(mpg_scatterplot,aes(x=hwy, y=cty))+geom_point()+geom_point(color="orange",size=2)+theme_dark() #positive relationship
sss
