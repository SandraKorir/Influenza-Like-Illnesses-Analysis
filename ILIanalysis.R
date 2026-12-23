Epi_Task_Data <- read.csv("C:/Users/Hello/Downloads/Epi_Task_Data.csv")
head(Epi_Task_Data)
str(Epi_Task_Data)
summary(Epi_Task_Data)

#Mean ILI percentage per county per year
library(dplyr)
mean_table<- Epi_Task_Data %>%
  group_by(county, year) %>%
  summarise(mean_ILI= mean(ili_percentage,na.rm=TRUE))%>%
  arrange(county, year)

#Plot of ILI weekly trend, identifying the peak ILI weeks across counties. 
library(ggplot2)
ggplot(Epi_Task_Data, aes(x=epi_week, y=ili_percentage, colour = county))+
  geom_line()+
  labs(
  title= "Weekly ILI Trends Across Counties",
  x="Week of the Year",
  y="ILI Percentage"
)+
  theme_minimal()
#Seasonal patterns: 
#
#
#

#To calculate the incidence rates per 100,000 Nairobi, Mombasa,and Kisumu; Incidence Rate= (No. of ILI Cases/Total population)*100,000
incidence_table<-Epi_Task_Data %>%
  filter(county %in% c("Nairobi", "Mombasa", "Kisumu")) %>%
  mutate(ili_cases=(ili_percentage/100)*population)%>%
  group_by(county) %>%
  summarise(
    total_cases = sum(ili_cases, na.rm = TRUE),
    population= sum(population, na.rm= TRUE),
    incidence_per_100k= (total_cases/population)*100000,
    .groups="drop"
  )
print(incidence_table)
  

#ANOVA
library(dplyr)
counties<- Epi_Task_Data %>%
  filter(county%in% c("Nairobi", "Mombasa", "Kisumu"))
anova_result<-aov(ili_percentage~county, data=Epi_Task_Data)
summary(anova_result)
  
#Linear regression
lm_model<- lm(ili_percentage~county, data=Epi_Task_Data)
summary(lm_model)
  
  
  
