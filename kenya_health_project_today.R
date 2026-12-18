#Kenyan Health data
#data profiling
library(tidymodels)
library(caret)
library(rstanarm)
library(brms)
library(tidyverse)
conflicted::conflicts_prefer(dplyr::filter)
library(MASS)
library(sandwich)
library(lmtest)
library(readxl)
patients<-read_excel("C:/Users/PC/Downloads/patient.xlsx",na="")
visits<-read_excel("~/patients record/visits.xlsx",na="")
visits<-read.csv("C:/Users/PC/Downloads/visits.csv",na="")
facilities<-read_excel("~/patients record/facilities.xlsx",na="")
labs<-read_excel("~/patients record/labs.xlsx",na="")
View(patients)
View(visits);
View(facilities)
View(labs)

#No of rows and columns
lapply(list(patients=patients,visits=visits,labs=labs,facilities=facilities),dim)
class(labs$result)
#is visit_id unique
nrow(visits)
n_distinct(visits$visit_id)
visits<-visits|>distinct()
nrow(visits)

n_distinct(visits$visit_id)==nrow(visits)
#conclusion visits has 3025 rows but 3000 distinct values .
#25 rows are duplicates and removing them with distinct()makes them unique

#distinct values
table(patients$sex,useNA="ifany")
table(patients$county,useNA="ifany")
table(patients$insurance,useNA="ifany")
#inconsistent spellings
sum(patients$sex%in%c("female","Male"))
clean<-c("Nairobi","Kakamega","Garissa","Kisumu","Machakos","Mombasa","Nakuru","Turkana","Uasin Gishu")
sum(!patients$county%in%clean)
sum(is.na(patients$sex))
sum(is.na(patients$insurance))
n_distinct(patients$sex,na.rm=TRUE)-2
n_distinct(patients$insurance,na.rm=TRUE)-4
n_distinct(patients$county)-n_distinct(tolower(trimws(patients$county)))
#which tables are linked and how
names(patients);names(visits);names(labs);names(facilities);
anti_join(visits,patients,by="patient_id")

anti_join(visits,facilities,by="facility_id")
anti_join(labs,visits,by="visit_id")
#clinical threshholds
#visits at level 5 and 6 facilities
visits<-visits|>
  mutate(facility_id=as.integer(sub("^[A-Za-z]+","",(trimws(facility_id)))))
facilities<-facilities |>
  mutate(facility_id=as.integer(sub("^[A-Za-z]+","",(trimws(facility_id)))))
visits|>
inner_join(facilities,by="facility_id")|>
  filter(facility_id%in%c(5,6))|>
  count(facility_id)
  #confirm the answer
#visits with malaria diagnosis that ended in died
visits|>
  filter(diagnosis_code%in%c("B50.9","B50.0"),outcome=="Died")|>count(diagnosis_code)
#patients with SHA insurance who live in Turkana and Garissa
#cleaning the data to avoid duplicates
patients|>
  mutate(county_clean=case_when(tolower(trimws(county))=="turkana"~"Turkana",
tolower(trimws(county))=="garissa"~"Garissa", TRUE~county))|>
  filter(insurance=="SHA",county_clean%in%c("Turkana","Garissa"))|>
  count(county_clean)
#visits where outcome is missing
visits|>
filter(is.na(outcome))|>
  nrow()
#visits for hypertension(I10)or diabetes(E11.9)that were admitted and lasted more than 7 days
visits|>
  filter(diagnosis_code%in%c("I10","E11.9"),outcome=="Admitted",days_in_care>7)|>nrow()
  #How many missing days_in_care
visits|>
  filter(diagnosis_code%in%c("I10","E11.9"),outcome=="Admitted")|>
summarise(Admitted=n(),
          missing_days=sum(is.na(days_in_care)))
#Report 124 admitted 3 have missing days_in_care
#female patients between 18-49 in Nairobi county
patients|>
  mutate(sex_clean=case_when(tolower(trimws(sex))%in%c("female","f")~"F",
                             tolower(trimws(sex))%in%c("male","m")~"M",TRUE~NA_character_),
         county_clean=case_when(tolower(trimws(county))=="nairobi"~"Nairobi",TRUE~county))|>
  filter(sex_clean=="F",between(age,18,49),county_clean=="Nairobi")|>
  nrow()
#patients with no insurance or paying cash,aged 65 and over
patients|>
filter(is.na(insurance)|insurance=="cash",between(age,65,120))|>
  nrow()
#visits between april-june 2025
parts<-strsplit(as.character(visits$visit_date),"/")
a<-as.integer(sapply(parts,'[',1))
b<-as.integer(sapply(parts,'[',2))
sum(a>12,na.rm=TRUE)
sum(b>12,na.rm=TRUE)
sum(a<=12&b<=12,na.rm=TRUE)
visits<-visits|>
  mutate(visit_dt=coalesce(as.Date(as.character(visit_date),format="%m/%d/%Y"),
                          as.Date(as.character(visit_date),format="%d/%m/%Y"),
                          as.Date(suppressWarnings(as.numeric(as.character(visit_date))),
                           origin="1899-12-30")))

sum(is.na(visits$visit_dt))
visits_apr_jun<-visits|>
  filter(
    visit_dt>=as.Date("2025-04-01"),
         visit_dt<=as.Date("2025-06-30"))
           nrow(visits_apr_jun)

class(visits$visit_dt)
#visits that are not discharged and not missing an outcome
visits|>
filter(!outcome=="Discharged"|is.na("outcome"))|> nrow()
#glcose results where unit is missing
glucose<-labs|>
  filter(test=="Glucose")|>
  mutate(result_num=suppressWarnings(as.numeric(result)))
glucose|>
  filter(unit=="mg/dl"|is.na(unit))|>
  nrow()
glucose|>
  filter(is.na(unit),result_num>20)|>
  glimpse()
#CD4 below 200

cd4<-labs|>
  filter(test=="CD4")|>
  mutate(result_num=suppressWarnings(as.numeric(result)),
censored=grepl("^<",result))
cd4|>
  filter(result_num<200|censored)|>
  nrow()
#HbA1c results above 8.0
#finding the diabetes patients whose blood sugar control is poor
hbA1c<-labs|>
  filter(test=="HbA1c")
hba1c_num<-hbA1c|>
  mutate(result_num=suppressWarnings(as.numeric(result)))|>
  filter(!is.na(result_num))
poor_control<-hba1c_num|>
  filter(result_num>8.0)
nrow(poor_control)
#count and percentages
vd<-visits|>distinct()|>left_join(facilities,by="facility_id")
vd|>count(facility_name)|>mutate(percent=round(100*n/sum(n),1))|>arrange(desc(n))
 #distribtion of outcomes
vd|>
  mutate(outcome=ifelse(is.na(outcome),"missing",outcome))|>
  count(outcome)|>mutate(percent=round(100*n/sum(n),1))|>arrange(desc(n))
#rates and denominators
vd|>
  group_by(facility_name)|>
  summarise(visits=n(),
            with_outcome=sum(!is.na(outcome)),
            died=sum(outcome=="Died",na.rm=TRUE),
            pct_died=round(100*died/with_outcome,1))|>
  arrange(desc(pct_died))
#compare the death percentages by facility level
vd|>
  group_by(facility_id)|>
  summarise(visits=n(),
            with_outcome=sum(!is.na(outcome)),
            died=sum(outcome=="Died",na.rm=TRUE),
            excl_missing=round(100*died/with_outcome,1),
            incl_missing=round(100*died/visits,1))
#patients with malaria diagnosis that were admitted
malaria_table<-vd|>
  filter(diagnosis_code%in%c("B50.9","B50.0"))|>
  summarise(malaria=n(),with_outcome=sum(!is.na(outcome)),
            admitted=sum(outcome=="Admitted",na.rm=TRUE),
            pct=round(100*admitted/with_outcome,1))
#120 admitted out of 591 visits with an outcome.pct is 20.3
#mean,median,minimum,maximum and the number of missing values for days_in_care
vd|>
  group_by(diagnosis_code)|>
  summarise(missing=sum(is.na(days_in_care)),
            mean=mean(days_in_care,na.rm=TRUE),
            median=median(days_in_care,na.rm=TRUE),
            min=min(days_in_care,na.rm = TRUE),
            max=max(days_in_care,na.rm=TRUE)
            )
#do the mean and median differ
vd|>
  group_by(diagnosis_code)|>
  summarise(mean=mean(days_in_care,na.rm=TRUE),
            median=median(days_in_care,na.rm=TRUE),
            gap=abs(mean-median))|>
  arrange(desc(gap))
#For haemoglobin results,find the mean ,median,25th and 75th percentiles
hb<-labs|>
  filter(test=="Haemoglobin")|>
  mutate(x=suppressWarnings(as.numeric(result)))
mean(hb$x,na.rm=TRUE)
median(hb$x,na.rm=TRUE)
quantile(hb$x,c(.25,.75),na.rm=TRUE)
sum(is.na(hb$x))
#Report the mean glucose result for each unit
gl_rows<-labs|>
  filter(test=="Glucose")|>
  mutate(x=suppressWarnings(as.numeric(result)),
         unit2=ifelse(is.na(unit),"missing",unit))
  gl<-gl_rows|>
    group_by(unit2)|>
    summarise(result=n(),
              numeric=sum(!is.na(x)),
              mean=mean(x,na.rm=TRUE))
  gl_rows<-gl_rows|>
    mutate(o=tolower(trimws(unit2)),
      x_mmol=case_when(grepl("mmol",o)~x,
                            grepl("mg",o)~x/18,
                            TRUE~NA_real_))
  mean(gl_rows$x_mmol,na.rm=TRUE)
 #percentages of patients with each type of insurance
 p<- patients|>
    mutate(ins=ifelse(is.na(insurance),"missing",insurance))|>
    count(ins)|>mutate(percent=round(100*n/sum(n),1))|>
    arrange(desc(n))
 #age distribution of patients
 nrow(patients)
 class(patients$age)
 summary(patients$age)
 patients|>
   filter(age<0|age>120)
 lv<-c("0-4","5-17","18-49","50-64","65+","invalid","missing")
distribution_age<-patients|>
  mutate(age=suppressWarnings(as.numeric(age)),
    group=case_when(is.na(age)~"missing",
                         age<0|age>120~"invalid",
                         age<=5~"0-4",
                         age<=18~"5-17",
                         age<=50~"18-49",
                         age<=65~"50-64",
                         TRUE~"65+"),
group=factor(group,levels=lv))|>

  count(group,.drop=FALSE)|>
  mutate(percent_all=round(100*n/sum(n),1),
percent_valid=ifelse(group%in%c("invalid","missing"),NA,
                     round(100*n/sum(n[!group%in%c("invalid","missing")]),1)))
View(distribution_age)
#sex distribution after standardising
patients|>
  mutate(sex_clean=case_when(tolower(trimws(sex))%in%c("f","female")~"F",
                             tolower(trimws(sex))%in%c("m","male")~"M" ,
                                     TRUE~"Missing"))|>

                               count(sex_clean)|>
  mutate(percent=round(100*n/sum(n),1))
#Quality of the data itself
#for each columns sex,age,insurance,outcome and days-in-care,report the number and percentage of missing values
miss<-function(data,column,table_name=deparse(substitute(data))){
  col_vec<-data[[column]]
  data.frame(column=column,table=table_name,
             missing=sum(is.na(col_vec)),total=length(col_vec),pct_missing=round(100*mean(is.na(col_vec)),1),stringsAsFactors=FALSE)}
missing_summary<-rbind(
miss(patients, "sex"),
      miss(patients,"age"),
      miss(patients,"insurance"),
      miss(visits,"outcome","visits"),
      miss(visits,"days_in_care","visits"))
missing_summary
#Report the percentage of visits with a missing outcome for each facility
missing_outcomes_each_facility<-vd|>
  group_by(facility_name)|>
  summarise(visits=n(),missing=sum(is.na(outcome)),
            pct=round(100*missing/visits,1))|>
  arrange(desc(pct))
#Build one table of data quality indicators(duplicate visits,invalid ages,missing outcomes,text lab results,unlabelled glucose unit)
#with count and percentage for each
quality<-labs|>
  mutate(num=suppressWarnings(as.numeric(result)))
non<-is.na(quality$num)
mal<-quality$test=="Malaria RDT"
quality_data<-data.frame(
  indicator=c("duplicate visits","Invalid ages","Missing outcomes","Text lab results"," of which not malaria RDT","Glucose with no unit"),
  count=c(nrow(visits)-nrow(vd),
          sum(patients$age<0|patients$age>120,na.rm=TRUE),
          sum(is.na(vd$outcome)),
          sum(non),sum(non&!mal),
          sum(is.na(labs$unit[labs$test=="Glucose"]))),
  out_of=c(nrow(visits),nrow(patients),nrow(vd),
           nrow(quality),sum(!mal),sum(labs$test=="Glucose")))
quality_data$pct<-round(100*quality_data$count/quality_data$out_of,1)
quality_data
  #charts
#bar chart of visits by facility,with facilities ordered by size
bar_of_visits_by_facility<-vd|>
  count(facility_name)|>
  ggplot(aes(reorder(facility_name,n),n))+geom_col()+coord_flip()+labs(tittle="visits by facility",
                                                                      x="Facility",Y="Visits" )

bar_of_visits_by_facility
#bar chart of the outcome percentages for each facility level
bar_of_outcome_pct<-vd|>
  mutate(outcome=ifelse(is.na(outcome),"Missing",outcome))|>
  count(facility_id,outcome)|>group_by(facility_id)|>
  mutate(pct=100*n/sum(n))|>ggplot(aes(factor(facility_id),pct,fill=outcome))+geom_col()+labs(tittle="outcomes by facility level",x="level",y="% of visits")
bar_of_outcome_pct
#Is malaria RDT positivity different between clinically diagnosed malaria and other visits?
rdt <- labs[labs[["test"]] == "Malaria RDT", ]
rdt$pos <- rdt[["result"]] == "Positive"
visits_dx <- visits[
  !is.na(visits[["diagnosis_code"]]) &
    visits[["diagnosis_code"]] != "see comment",
]
visits_dx$malaria_dx <-
  visits_dx[["diagnosis_code"]] %in% c("B50.0", "B50.9")

# Join visit diagnoses to RDT results using visit_id
dat <- merge(
  visits_dx,
  rdt[, c("visit_id", "pos")],
  by = "visit_id"
)
malaria_table <- table(
  diagnosis = factor(
    dat[["malaria_dx"]],
    levels = c(TRUE, FALSE),
    labels = c("B50.0/B50.9", "Other diagnoses")
  ),
  RDT = factor(
    dat[["pos"]],
    levels = c(FALSE, TRUE),
    labels = c("Negative", "Positive")
  )
)
prop.test(
  x = malaria_table[, "Positive"],
  n = rowSums(malaria_table)
)$p.value
#conclusion fail to reject the null hypothesis; there isn’t sufficient evidence that RDT positivity differs between the groups.
#Time series
visits <- visits |>
  distinct(visit_id, .keep_all = TRUE) |>
  mutate(visit_dt = coalesce(
    as.Date(as.character(visit_date), format = "%m/%d/%Y"),
    as.Date(as.character(visit_date), format = "%d/%m/%Y")))
class(visits$visit_dt)
head(visits$visit_dt)
sum(is.na(visits$visit_dt))
monthly <- visits |>
  mutate(m = floor_date(visit_dt, "month")) |>
  count(m, name = "n") |>
  mutate(t = row_number(),
         post = as.integer(m >= as.Date("2024-10-01")),
         t_post = (t - 10) * post)

nrow(monthly)
m_its <- glm.nb(n ~ t + post + t_post, data = monthly)
summary(m_its)
acf(residuals(m_its, type = "pearson"))
coeftest(m_its, vcov = NeweyWest(m_its, lag = 3, prewhite = FALSE))
cf <- monthly |> filter(post == 1) |> mutate(post = 0, t_post = 0)
monthly$fit  <- predict(m_its, newdata = monthly, type = "response")
cf$counter   <- predict(m_its, newdata = cf, type = "response")
mean(monthly$fit[monthly$post == 1] / cf$counter)
#random forest
 set.seed(2026)
library(tidyverse); library(tidymodels)
conflicted::conflicts_prefer(dplyr::select)
conflicted::conflicts_prefer(dplyr::filter)
ml <- visits |>
  left_join(patients |>dplyr:: select(patient_id, age, sex, insurance), by = "patient_id") |>
  dplyr::filter(!is.na(outcome)) |>
  mutate(adverse = factor(if_else(outcome %in% c("Died", "Referred"), "adverse", "ok"),
                          levels = c("adverse", "ok")),
         age = if_else(age < 0 | age > 110, NA_real_, age),
         sex = factor(case_when(str_to_lower(sex) %in% c("m", "male") ~ "M",
                               str_to_lower(sex) %in% c("f", "female") ~ "F", TRUE ~ "Unknown")),
         insurance = factor(replace_na(as.character(insurance), "Unknown")),
         across(c(diagnosis_code, facility_id), factor)) |>
  dplyr:: select(adverse, age, sex, insurance, diagnosis_code, days_in_care, facility_id)
spl <- initial_split(ml, prop = 0.75, strata = adverse)
tr <- training(spl); te <- testing(spl)
rec <- recipe(adverse ~ ., data = tr) |>
  step_impute_median(age, days_in_care)
rf <- rand_forest(trees = 500, mtry = tune(), min_n = tune()) |>
  set_engine("ranger", importance = "permutation") |>
  set_mode("classification")
wf <- workflow() |> add_recipe(rec) |> add_model(rf)
folds <- vfold_cv(tr, v = 5, strata = adverse)
tuned <- tune_grid(wf, resamples = folds, grid = 10, metrics = metric_set(roc_auc))
show_best(tuned, metric = "roc_auc")
best <- select_best(tuned, metric = "roc_auc")
final <- finalize_workflow(wf, best) |> last_fit(spl)
collect_metrics(final)
final |> extract_fit_engine() |> pluck("variable.importance") |> sort(decreasing = TRUE)
mean(te$adverse == "ok")

spl <- initial_split(ml, prop = 0.75, strata = adverse)
tr <- training(spl); te <- testing(spl)

