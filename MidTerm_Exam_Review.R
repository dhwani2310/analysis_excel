###MidTerm Exam Review###
#run tidyverse or, dplyr and ggplot2 libraries
library(tidyverse)

### Import survey.csv file and assign it to a dataframe
survey_df<-read.csv("survey.csv",header=T, sep=",")


# 1. Focus on the age column and run descriptive analytics
mean(survey_df$age)
median(survey_df$age)
sd(survey_df$age)
var(survey_df$age)

min(survey_df$age)
max(survey_df$age)
max(survey_df$age)-min(survey_df$age)



# 2. Using the info you obtain in question 1, 
#create a frequency distribution using the intervals you pick and visualize it using a bar graph
intervals<-(table(cut(survey_df$age,breaks=c(15,35,55,75,95))))
intervals
intervals_df<-data.frame(intervals)
bar_chart<-ggplot(intervals_df, aes(x=Var1,y=Freq))+
  geom_col(width = 0.8, #width of the cars
           color ="orange",#border of the bars
           fill = "green")+ #fill colors in the bars 
  theme_classic()+ggtitle("INTERVALS")
bar_chart



# 3. Show all information on customers who feel excellent, 
#age less than 30, and have a health plan
survey_df%>%filter(genhlth=="excellent", age<30, hlthplan==1)



# 4.Show weight, age, smoke100 for customers who feel excellent,  
#age less than 30, and have a health plan
survey_df%>%filter(genhlth=="excellent", age<30, hlthplan==1)%>%select(weight,age,smoke100)



# 5 Calculate the mean weight for customers who feel excellent, 
#age less than 30, and have a health plan
SelectedData<- survey_df%>%filter(genhlth=="excellent", age<30, hlthplan==1)%>%select(weight)
mean(SelectedData$weight)


# 6 Calculate the following formula for customers who feel poor or fair 
#wratio = (weight - wtdesire)/weight and then sort the resulting dataset by wratio
survey_df%>%filter(genhlth=="poor"| genhlth=="fair")%>%mutate(wratio = (weight - wtdesire)/weight)%>%arrange(wratio)



# 7 Calculate mean of height and weight, sum of total number of smokers, 
#and count of the entire dataset (Hint: use n() for count, or length() function )
mysummary<-survey_df%>%summarize(count=n(),
                      avgHght=mean(height),
                      avgWght=mean(weight),
                      totalSmokers=sum(smoke100))





# 8 Get the summary as above for each genhlth category

mysummary2<-survey_df%>%group_by(genhlth)%>% summarize(count=n(),
                                 avgHght=mean(height),
                                 avgWght=mean(weight),
                                 totalSmokers=sum(smoke100))


mysummary2


# 9 Get the summary as above based on grouping gender and smoke100 variables
mysummary3<-survey_df%>%group_by(gender,smoke100)%>% summarize(count=n(),
                                                       avgHght=mean(height),
                                                       avgWght=mean(weight),
                                                       totalSmokers=sum(smoke100))

mysummary3
