library(readxl)
library(dplyr)

hr_data <- read_excel("C:/Users/Work/Documents/AfyaCare_HR_Analytics_Case_Study.xlsx", sheet = "Employee_Data")

View(hr_data)

dim(hr_data)

names(hr_data)

str(hr_data)
summary(hr_data)


#=========================
#DATA QUALITY CHECKS
#=========================

#MISSING VALUES PER COLUMN
colSums(is.na(hr_data))

#Duplicate records
sum(duplicated(hr_data))
sum(duplicated(hr_data$Employee_ID))

#Employee status distribution
table(hr_data$Marital_Status)

#department distribution
table(hr_data$Department)

#branch distribution
table(hr_data$Branch)

#numerical variable summaries
summary(hr_data$Monthly_Salary_KES)
summary(hr_data$Overtime_Hours)
summary(hr_data$Performance_Rating)
summary(hr_data$Training_Hours)
summary(hr_data$Absence_Days)

