#Kenyan Health data

library(readxl)
library(dplyr)
patients<-read_excel("~/patients record/patient.xlsx")
visits<-read_excel("~/visits.xlsx")
facilities<-read_excel("~/patients record/facilities.xlsx")
labs<-read_excel("~/labs.xlsx")
View(patients)
View(visits)
View(facilities)
View(labs)


