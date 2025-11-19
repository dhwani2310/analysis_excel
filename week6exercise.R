#### Week 5 Class Exercise 2
setwd("D:/UNH/SEMESTER 1/BA/pracs")

# install.packages ("tidyverse")
library(tidyverse)
# If you cannot install tidyverse, install dplyr 
#install.packages("dplyr") 
# library(dplyr) 

# Both dplyr and tidyverse packages have some datasets embedded in them.
# We will be using mtcars dataset

mtcars
head(mtcars)
tail(mtcars)
cars<-mtcars
str(cars)

##Select
head(select(cars, 1:5))

head(select(cars, mpg:drat))

##Filter
filter(cars, cyl>4)
cars_f<-filter(cars, cyl>4)
cars_f2<-filter(cars, cyl>4 & gear>3)
head(select(cars_f, mpg:hp),10)

##Arrange
cars_ar<-arrange(cars, hp) # by default arrange function applies ascending order to entire dataframe with the condition given

cars_ar2<-arrange(cars,desc(hp)) # dataframe can be arranged in descending order as well

#Rename
cars_re<-rename(cars, horsepower=hp, weight=wt)

#Mutate
cars_mu<-mutate(cars, weightDiff=wt-mean(wt))
View(cars_mu)

install.packages("writexl")
library(writexl)
write_xlsx(cars,"carsData.xlsx")
list.files()


#group_by and summarize functions
# create a summary table (pivot table) displaying the cylinder type of the cars (unique values) and their corresponding average horsepower, 
# minimum weight  and maximum milage/gallon

cylinder<-group_by(cars,cyl)
pivotTable<-summarise(cylinder,horsepower=mean(hp),min_weight=min(wt),max_mpg=max(mpg))



#######################################################################################################
##Week 6 Exercise Part 2
#Cleanup the objects in the global environment
remove(list=ls())
# call library tidyverse
library(tidyverse)

#install gapminder package and call the library gapminder
install.packages("gapminder")
library(gapminder) 


############## Dplyr Functions ############################
# 1. filter 2. arrange 3. mutate 4. summarize 5. select  6.group_by
###############################################################

names(gapminder)
head(gapminder)
tail(gapminder)
#list the number of years as unique values and total number of countries
table(gapminder$year)
#list the countries as unique values and total number of years 
table(gapminder$country)

######################

# FILTER COMMAND -  extracting subset of observations
## Get the all data for year 1957
filter(gapminder,year==1957)
gapminder%>%filter(year==1957)

## Get the data for China in 1957.
gapminder%>%filter(year==1957 , country=="China")

### Find the gdpPercap of United States in 2007.
gapminder%>%filter(year==2007, country=="United States")%>%select(gdpPercap)


# Extract 2 levels in the categorical variable. Get United States data for 1952 and 2007.
gapminder%>%filter(year==1952 | year==2007 , country=="United States")
# %in% operator
gapminder%>%filter(year%in% c(1952,2007),country=="United States")

###  Get Japan data for 1997 and 2007.How Japan Gdp has changhed?
gapminder%>%filter(year%in% c(1997,2007),country=="Japan")%>%select(gdpPercap)


### Get Japan and United States data for 2007.How their Gddp and lifeExp compare?
gapminder%>%filter(year==2007,country%in%c("United States","Japan"))




##################  
# ARRANGE COMMAND - order the observations, in ascending or descending order.
gapminder%>%arrange(gdpPercap)

# descending order
gapminder%>%arrange(desc(gdpPercap))

### find the highest gdpPercap country in 2007.
gapminder%>%filter(year==2007)%>%arrange(desc(gdpPercap))


###############
# MUTATE - changes or adds variables to an existing data
# replace the population numbers with dividing the population values with 10000
gapminder%>%mutate(pop=pop/10000)


# add a new variable gdp by multiplying population and gdp per capita
gapminder%>%mutate(gdp=pop*gdpPercap)


####Find the country with the highest gdp in 2007
gapminder%>%filter(year==2007)%>%mutate(gdp=pop*gdpPercap)%>%arrange(desc(gdp))

#### change lifeExp variable to a monthly data. multiply by 12.
gapminder%>%mutate(lifeExp=lifeExp*12)

#### Find the lifeExpMonths in months and add this variable to the data. FInd which country has the highest lifeExp in 2007.
gapminder%>%mutate(lifeExpMonths=lifeExp*12)%>%arrange(desc(lifeExpMonths))%>%filter(year==2007)

###############

### SUMMARIZE  
# Summarize to find the median life expectancy
gapminder%>%summarize(median(lifeExp))

# Filter for 1957 then summarize the median life expectancy
####Find the country with the highest gdp in 2007
gapminder%>%filter(year==1957)%>%summarize(median(lifeExp))


# Filter for 1957 then summarize the median life expectancy and the maximum GDP per capita
gapminder%>%filter(year==1957)%>%summarize(MedLifeExp=median(lifeExp),MaxGDPCap=max(gdpPercap))

##########################################

### GROUP_BY
#Instead of summarizing of the entire data set, summarize within the groups.
# Summarize medianlifeExp for every year. SUMMARIZING BY YEAR
gapminder%>%group_by(year)%>%summarise(MedLifeExp=median(lifeExp))

# Summarize of mean lifeExp by each continent in 2007.
gapminder%>%filter(year==2007)%>%group_by(continent)%>%summarise(MeanLifeExp=mean(lifeExp))
print(n=20,gapminder%>%group_by(continent,year)%>%summarise(MeanLifeExp=mean(lifeExp)))

# Summarize by each continent and year to see how each continent meanlifeExp change over time.
gapminder%>%group_by(continent,year)%>%summarise(MeanLifeExp=mean(lifeExp))


#Find median life expectancy and maximum GDP per capita in each year   
gapminder%>%group_by(year)%>%summarize(MedLifeExp=median(lifeExp),MaxGDPCap=max(gdpPercap))

# Find median life expectancy and maximum GDP per capita in each continent in 1957.
gapminder%>%filter(year==1957)%>%group_by(continent)%>%summarize(MedLifeExp=median(lifeExp),MaxGDPCap=max(gdpPercap))


