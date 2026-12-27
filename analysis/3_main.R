## Association results
setwd("THE PATH IS HIDDEN HERE FOR DATA SECURITY")

source("1_read_data.R")
source("function_sulf_ps_match.R")
source("function_fit_cox.R")

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, 
       data=psdata_sulf, condition=T)

##get person-year
sum(matched_data$svyrs)
sum(matched_data$svyrs[matched_data$metformin_grp==1])
sum(matched_data$svyrs[matched_data$metformin_grp==0])
## get mean(sd) overal and by group for survival years
mean(matched_data$svyrs)
mean(matched_data$svyrs[matched_data$metformin_grp==1])
sd(matched_data$svyrs[matched_data$metformin_grp==1])
mean(matched_data$svyrs[matched_data$metformin_grp==0])
sd(matched_data$svyrs[matched_data$metformin_grp==0])

#fit cox model without covariates (matched on sulfonylurea but analysis on metformin)
fit_cox(data=matched_data, covariates=NULL,
filename="survival_curve_missing_refilled_all_sulf.pdf",
title="Survival by Treament group with imputed data, no covariates")

#fit cox model with  age
fit_cox(data=matched_data, covariates=c("age"))

#fit cox model with gender
fit_cox(data=matched_data, covariates=c("gender"))

#fit cox model with BMI
fit_cox(data=matched_data, covariates=c("bmi"))

#fit cox model with agecdc_division
fit_cox(data=matched_data, covariates=c("cdc_division"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data, covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect","cdc_division"))

############ on complete data
matched_data_complete <- ps_match_sulf(ps_formula=ps_formula_sulf, 
       data=psdata_sulf_complete, condition=T)

##get person-year
sum(matched_data_complete$svyrs)
sum(matched_data_complete$svyrs[matched_data_complete$metformin_grp==1])
sum(matched_data_complete$svyrs[matched_data_complete$metformin_grp==0])

#fit cox model without covariates 
fit_cox(data=matched_data_complete, covariates=NULL,
filename="survival_curve_missing_removed_all_sulf.pdf",
title="Survival by Treament group with complete data, no covariates")

#fit cox model with  age
fit_cox(data=matched_data_complete, covariates=c("age"))

#fit cox model with gender
fit_cox(data=matched_data_complete, covariates=c("gender"))

#fit cox model with BMI
fit_cox(data=matched_data_complete, covariates=c("bmi"))

#fit cox model with cdc_division
fit_cox(data=matched_data_complete, covariates=c("cdc_division"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data_complete, covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data_complete, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect","cdc_division"))