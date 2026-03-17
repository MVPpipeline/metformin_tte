
##source("nonmetformin_read_data.r")

########################################################################################
### Step 2: main analysis
########################################################################################
## logistic regression formula for PS estimation
ps_formula <- metformin_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

###--------------------------------------------------------------------------------------
### Step 2a: main analysis with filling in the missing data by mean for continuous
###          and median for categorical
###--------------------------------------------------------------------------------------

matched_data <- ps_match(ps_formula=ps_formula, data=psdata_none, condition=T)

##by metformin group for Table 1
##CreateTableOne(data=matched_data, vars=c('age', 'bmi', 'eGFR',catVars2),strata="metformin_grp", test=FALSE)
 
#fit cox model  without covariates 
fit_cox(data=matched_data, covariates=NULL,
filename="./non_sulf_plots/survial_curve_missing_refilled.pdf",
title="Survival by Treament group with imputed data, no covariates")

#fit cox model with  age
fit_cox(data=matched_data, covariates=c("age"))

#fit cox model with BMI
fit_cox(data=matched_data, covariates=c("bmi"))

#fit cox model with agecdc_division
fit_cox(data=matched_data, covariates=c("cdc_division"))

#fit cox model with gender
fit_cox(data=matched_data, covariates=c("gender"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data, covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect"))

## some extra table for 1_descriptive
#print(tapply(matched_data$svdays, matched_data$metformin_grp, mean, na.rm=TRUE))
#print(tapply(matched_data$bmi,    matched_data$metformin_grp, mean, na.rm=TRUE))
## The following is not needed
print(table(matched_data$gender, matched_data$metformin_grp))
print(table(matched_data$factor_afib, matched_data$metformin_grp))
print(table(matched_data$yes_hypertension, matched_data$metformin_grp))
print(table(matched_data$yes_cerebrovascular, matched_data$metformin_grp))
print(table(matched_data$yes_ihd, matched_data$metformin_grp))
print(table(matched_data$yes_thyroid, matched_data$metformin_grp))
print(table(matched_data$yes_hf, matched_data$metformin_grp))
print(table(matched_data$yes_sleepapnea, matched_data$metformin_grp))
print(table(matched_data$yes_phd, matched_data$metformin_grp))
print(table(matched_data$yes_tobacco, matched_data$metformin_grp))
print(table(matched_data$yes_alcohol, matched_data$metformin_grp))
print(table(matched_data$yes_betablocker, matched_data$metformin_grp))
print(table(matched_data$yes_calciumblocker, matched_data$metformin_grp))
print(table(matched_data$yes_diurect, matched_data$metformin_grp))
print(table(matched_data$cdc_division, matched_data$metformin_grp))





#fit cox model with age+gender+bmi+cdc_division using the raw data
fit_cox(data=psdata, covariates=NULL, 
filename="survival_curve_missing_refilled_crude.png")
fit_cox(data=psdata, covariates=c("age","bmi", "cdc_division","gender"))

###--------------------------------------------------------------------------------------
### Step 2b: main analysis with only use the complete data (removing any missing)
###--------------------------------------------------------------------------------------

## then do matching
matched_data_complete <- ps_match(ps_formula=ps_formula, data=psdata_complete, condition=T)
 
#fit cox model  without covariates 
fit_cox(data=matched_data_complete, covariates=NULL,
filename="survival_curve_missing_removal.png",
title="Survival by Treament group with missing data removal, no covariates")

#fit cox model with  age
fit_cox(data=matched_data_complete, covariates=c("age"))

#fit cox model with BMI
fit_cox(data=matched_data_complete, covariates=c("bmi"))

#fit cox model with agecdc_division
fit_cox(data=matched_data_complete, covariates=c("cdc_division"))

#fit cox model with gender
fit_cox(data=matched_data_complete, covariates=c("gender"))

#fit cox model with age+gender+bmi+cdc_division
fit_cox(data=matched_data_complete, covariates=c("age","bmi", "cdc_division","gender"))

#fit cox model with all
fit_cox(data=matched_data_complete, covariates=c("age","gender","bmi","yes_hypertension","
yes_cerebrovascular","yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","
yes_phd","yes_tobacco","yes_alcohol","eGFR","yes_betablocker","yes_calciumblocker",
"yes_diurect"))

