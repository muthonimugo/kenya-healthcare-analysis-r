#Mother-child-healthcare
library(tidyverse)
library(survey)
library(lme4)
library(sandwich)
library(lmtest)
library(brms)
library(readxl)
anc_raw <- read.csv("data/anc_survey.csv")
View(anc)
#Number of women who miss 4 or more antennal visits
#Estimate weighted ANC4+ coverage by wealth quintile with 95% CIs.
#step 1 clean the data
anc<-anc_raw|>
  mutate(across(c(county,residence),factor),
         education = fct_relevel(factor(str_squish(education)),"No formal"),
         insurance = fct_relevel(factor(str_squish(insurance)),"Uninsured"),                  
         wealth_quintile=factor(wealth_quintile),
         psu = paste(county, cluster_id,sep="_"))
glimpse(anc)
sum(is.na(anc))
table(anc$education, useNA = "ifany")
options(survey.lonely.psu="adjust")
des<-svydesign(ids=~psu,
               weights =~survey_weight,
               data=anc)
cov_q<-svyby(~anc4plus,~wealth_quintile,des,svymean,vartype = "ci")
cov_q
ggplot(cov_q, aes(wealth_quintile, anc4plus))+
  geom_col(fill = "steelblue")+geom_errorbar(aes(ymin = ci_l, ymax = ci_u), width = 0.2) +scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Wealth quintile (1 = poorest)", y = "ANC4+ coverage")           
m_a1<-svyglm(anc4plus~wealth_quintile + education + distance_km + parity + insurance + residence,design = des, family = quasibinomial())
round(exp(cbind(OR=coef(m_a1),confint(m_a1))),2)
round(sort(abs(summary(m_a1)$coefficients[-1, "t value"]), decreasing = TRUE), 1)
anc<- anc|> mutate(dist_s = as.numeric(scale(distance_km)))
m_mix <- glmer(anc4plus ~ wealth_quintile + education + dist_s + insurance + (1 | county),
               data = anc, family = binomial)
vc <- as.data.frame(VarCorr(m_mix))
icc <- vc$vcov[1] / (vc$vcov[1] + pi^2 / 3)
round(icc, 3)
p0 <- 0.70  
or <- 2
odds1 <- or * p0 / (1 - p0) 
p1 <- odds1 / (1 + odds1) 
c(coverage_exposed = p1, risk_ratio = p1 / p0)
dir.create("outputs", showWarnings = FALSE)

overall <- svymean(~anc4plus, des)
or_df <- as.data.frame(exp(cbind(coef(m_a1), confint(m_a1)))) |>
  setNames(c("or", "lo", "hi")) |>
  rownames_to_column("term") |>
  filter(term != "(Intercept)") |>
  mutate(label = term |>
           str_replace("wealth_quintile", "Wealth quintile ") |>
           str_replace("education", "Education: ") |>
           str_replace("insurance", "Insurance: ") |>
           str_replace("residence", "Residence: ") |>
           str_replace("distance_km", "Distance (per km)") |>
           str_replace("parity", "Parity (per birth)"))
re <- ranef(m_mix)$county |>
  rownames_to_column("county") |>
  rename(shift = `(Intercept)`) |>
  mutate(low5 = rank(shift) <= 5)
saveRDS(list(overall = as.numeric(coef(overall)), cov_q = cov_q, or_df = or_df,
             icc = icc, re = re, n = nrow(anc), n_county = n_distinct(anc$county)),
        "outputs/results.rds")
