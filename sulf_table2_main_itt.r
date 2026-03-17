
## For Table 2 with ITT
##source("ps_match_sulf.R")

########################################################################################
### step 1:    read/check/manipulate data                                               ###
########################################################################################
source("sulf_read_data.r")

## Read in the csv data generated from ms sql
itt_sulf <- read.csv(file="sulf_svdays4itt.csv",sep =",",header=TRUE)

matched_data_itt <- merge(matched_data_itt, itt_sulf, 
by="PatientICN", all.x=TRUE)
matched_data_itt$svdays <- matched_data$svdays_itt
matched_data$svdays_itt <- NULL
matched_data_itt$svyrs <-as.numeric(matched_data_itt$svdays/365.25)

#fit cox model without covariates (matched on sulfonylurea but analysis on metformin)
fit_cox(data=matched_data_itt, covariates=NULL,
filename="./sulf_plots/survival_curve_missing_refilled_all_sulf_itt.pdf",
title="Survival by Treament group with imputed data, no covariates")

#fit cox model with  age
fit_cox(data=matched_data_itt, covariates=c("age"))

#fit cox model with BMI
fit_cox(data=matched_data_itt, covariates=c("bmi"))

#fit cox model with agecdc_division
fit_cox(data=matched_data_itt, covariates=c("cdc_division"))

#fit cox model with gender
fit_cox(data=matched_data_itt, covariates=c("gender"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data_itt, 
covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data_itt, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect"))


############ on complete data
matched_data_complete <- ps_match_sulf(ps_formula=ps_formula_sulf, 
       data=psdata_sulf_complete, condition=T)

matched_data_complete_itt <- merge(matched_data_complete_itt, itt_sulf, 
by="PatientICN", all.x=TRUE)
matched_data_complete_itt$svdays <- matched_data_complete$svdays_itt
matched_data_complete$svdays_itt <- NULL
matched_data_complete_itt$svyrs <-
as.numeric(matched_data_complete_itt$svdays/365.25)

#fit cox model without covariates 
fit_cox(data=matched_data_complete_itt, covariates=NULL,
filename="./sulf_plots/survival_curve_missing_removed_all_sulf_itt.pdf",
title="Survival by Treament group with complete data, no covariates")

#fit cox model with  age
fit_cox(data=matched_data_complete_itt, covariates=c("age"))

#fit cox model with BMI
fit_cox(data=matched_data_complete_itt, covariates=c("bmi"))

#fit cox model with agecdc_division
fit_cox(data=matched_data_complete_itt, covariates=c("cdc_division"))

#fit cox model with gender
fit_cox(data=matched_data_complete_itt, covariates=c("gender"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data_complete_itt, 
covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data_complete_itt, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect"))