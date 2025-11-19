############### MID TERM EXAM ############### 
## Enter your first name ane last name
#DHWANI PATHAK# 
setwd("D:/UNH/SEMESTER 1/BA/pracs")

### Run tidyverse or, dplyr and ggplot2 libraries ###
library(tidyverse)


## Load the dataset household.csv
household_data<-read.csv("household.csv")


# 1. Use Age column and run descriptive analytics (central tendency)
summary(household_data$Age)
Mean<-mean(household_data$Age,na.rm=T)
Median<-median(household_data$Age,na.rm=T)
Stdv<-sd(household_data$Age,na.rm=T)


# 2. Using the info you obtain in question 1, 
#create a frequency distribution using the intervals you pick and visualize it using a bar graph
household_data<-household_data%>%mutate(AgeGroup=cut(Age,breaks = seq(20,80,by=10)))
table(household_data$AgeGroup)
ggplot(household_data, aes(x=AgeGroup))+geom_bar(fill="red")+labs(title="FREQUENCY DISTRIBUTION OF AGE", x="Age Group", y="Count")


#  3. Group by Gender and calculate average Age within each group
household_data %>%group_by(Gender) %>%summarise(Average_Age = mean(Age, na.rm = TRUE))


# 4. Filter rows for U.S. Citizens and arrange by Total Annual Income 
# in descending order
household_data%>%filter(USCitizen=="Y")%>%arrange(desc(TotalAnnualIncome))


# 5. Show only Gender and Age columns for people with Age above 40, 
# and arrange by Age from youngest to oldest
household_data%>%filter(Age>40)%>%select(Gender,Age)%>%arrange(Age)


# 6. Filter the rows for Working individuals, 
# and create a new column calculating Commuting Time per Hour Worked
# Hint: Use the formula CommutingTime_minutes / HoursWorked
household_data%>%filter(Working=="Y")%>%mutate(Commute_Per_Hour=CommutingTime_minutes/HoursWorked)


# 7. Group the data by Type of Dwelling and summarize average Age and 
# Total Annual Income within each group
household_data%>%group_by(TypeDwelling)%>%summarize(Average_Age=mean(Age),Average_Income=mean(TotalAnnualIncome,na.rm=T))

# 8. Calculate the median annual earned income for each type of organization
household_data%>%group_by(TypeOrganization)%>%summarise(Median_Earned_Income=median(AnnualEarnedIncome))


# 9. Calculate the maximum number of vehicles owned by individuals 
# in each type of dwelling
household_data %>%group_by(TypeDwelling) %>%summarise(Max_Vehicles = max(Vehicles, na.rm = TRUE))


# 10. Create a bar chart showing the average age of individuals 
# by Marital Status 
household_data%>%group_by(MaritalStatus)%>%summarise(Average_Age=mean(Age))%>%ggplot(aes(x=MaritalStatus, y=Average_Age))+geom_bar(stat="identity",fill="blue")+labs(title="Average age of maritial status", x="maritial_status",y="average_age")

