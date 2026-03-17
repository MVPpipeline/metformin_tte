## Jan 6, 2026: sub-analysis 

########################################################################################
###       sub-analysis on age with cutoff 40&70                                             ###
########################################################################################
## with refilled data
matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
condition=age>=40 & age<70)
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_refilled_LT70_sulf.pdf",
title="Survival by Treament group with refilled data for age group <70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
condition=age>=70)
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_refilled_GE70_sulf.pdf",
title="Survival by Treament group with refilled data for age group >=70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")


## with complete data
matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, 
condition=age>=40 & age<70)
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_removed_LT70_sulf.pdf",
title="Survival by Treament group with complete data for age group <70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data<- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, 
condition=age>=70)
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_removed_GE70_sulf.pdf",
title="Survival by  Treament group with complete data for age group >=70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

###--------------------------------------------------------------------------------------
###sub analysis on gender
###--------------------------------------------------------------------------------------
#remove gender before matching
ps_formula <- sulfonylurea_grp ~age+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=gender=='M')
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_refilled_male_sulf.pdf",
title="Survival by Treament group with imputed data for male")
fit_cox(data=matched_data,covariates="+age+bmi+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=gender=='F')
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_female_sulf.pdf",
title="Survival by Treament group with imputed data for female")
fit_cox(data=matched_data,covariates="+age+bmi+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, condition=gender=='M')
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_male_sulf.pdf",
title="Survival by Treament group with complete data for male")
fit_cox(data=matched_data_complete,covariates="+age+bmi+cdc_division")

matched_data_complete<- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, condition=gender=='F')
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_female_sulf.pdf",
title="Survival by Treament group with complete data for female")
fit_cox(data=matched_data_complete,covariates="+age+bmi+cdc_division")

###--------------------------------------------------------------------------------------
###sub analysis on BMI withcutoffs: 25, 27.5, 30
###--------------------------------------------------------------------------------------
ps_formula <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

#### sub analysis on bmi and on the imputed data
matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>0 & bmi<25)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_lowbmi_sulf.pdf",
title="Survival by Treament group with imputed data for BMI<25")
##fit_cox(data=matched_data,covariates="+age+gender+cdc_division")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")


matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=25 & bmi<27.5)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_normalbmi_sulf.pdf",
title="Survival by Treament group with imputed data for 25<=BMI<27.5")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=27.5 & bmi<30)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_overwt2_sulf.pdf",
title="Survival by Treament group with imputed data for 27.5<=BMI<30")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data<- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=30)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_obese_sulf.pdf",
title="Survival by Treament group with imputed data for BMI>=30")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

#### sub analysis on bmi and on the complete data
matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
 condition=bmi>0 & bmi<25)
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_lowbmi_complete_sulf.pdf",
title="Survival by Treament group with complete data for BMI<25")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
 condition=bmi>=25 & bmi<27.5)
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_normalbmi_sulf.pdf",
title="Survival by Treament group with complete data for 25<=BMI<27.5")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
 condition=bmi>=27.5 & bmi<30)
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_overwt_sulf.pdf",
title="Survival by Treament group with complete  data for 27.5<=BMI<30")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, 
condition=bmi>=30)
fit_cox(data=matched_data_complete,filename="./sulf_plots/survival_curve_missing_removed_obese_sulf.pdf",
title="Survival by Treament group with complete data for BMI>=30")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")


###--------------------------------------------------------------------------------------
###sub analysis on duration of followup: > 1 year, 5 years
###--------------------------------------------------------------------------------------

## create new data for within 1 year followup:
psdata_sulf_fuLT1yr <-psdata_sulf
psdata_sulf_fuLT1yr$svdays[psdata_sulf_fuLT1yr$svyrs>1] <- 365.25
psdata_sulf_fuLT1yr$afib[psdata_sulf_fuLT1yr$svyrs>1] <- 0
psdata_sulf_fuLT1yr$svyrs[psdata_sulf_fuLT1yr$svyrs>1] <- 1

psdata_sulf_fuLT1yr_complete <-psdata_sulf_complete
psdata_sulf_fuLT1yr_complete$svdays[psdata_sulf_fuLT1yr_complete$svyrs>1] <- 365.25
psdata_sulf_fuLT1yr_complete$afib[psdata_sulf_fuLT1yr_complete$svyrs>1] <- 0
psdata_sulf_fuLT1yr_complete$svyrs[psdata_sulf_fuLT1yr_complete$svyrs_complete>1] <- 1

## create new data for within 5 years followup:
psdata_sulf_fuLT5yr <-psdata_sulf
psdata_sulf_fuLT5yr$svdays[psdata_sulf_fuLT5yr$svyrs>5] <- 365.25*5
psdata_sulf_fuLT5yr$afib[psdata_sulf_fuLT5yr$svyrs>5] <- 0
psdata_sulf_fuLT5yr$svyrs[psdata_sulf_fuLT5yr$svyrs>5] <- 5

psdata_sulf_fuLT5yr_complete <-psdata_sulf_complete
psdata_sulf_fuLT5yr_complete$svdays[psdata_sulf_fuLT5yr_complete$svyrs>5] <- 365.25*5
psdata_sulf_fuLT5yr_complete$afib[psdata_sulf_fuLT5yr_complete$svyrs>5] <- 0
psdata_sulf_fuLT5yr_complete$svyrs[psdata_sulf_fuLT5yr_complete$svyrs>5] <- 5

matched_data <- ps_match_sulf(ps_formula=ps_formula,
 data=psdata_sulf, condition=svdays>365.25)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_fuGT1yr_sulf.pdf",
title="Survival by Treament group with imputed data for follow up >1 year")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, 
condition=svdays>365.25)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_fuGT1yr_sulf.pdf",
title="Survival by Treament group with complete data for follow up >1 year")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_fuLT1yr)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_fuLE1yr_sulf.pdf",
title="Survival by Treament group with imputed data for follow up <= 1 year",myxlim=c(0,1), myylim=c(0.95,1))
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_fuLT1yr_complete)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_fuLE1yr_sulf.pdf",
title="Survival by Treament group with complete data for follow up <= 1 year",myxlim=c(0,1), myylim=c(0.95,1))
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=svyrs>5)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_fuGT5yr_sulf.pdf",
title="Survival by Treament group with imputed data excluding the first 5 yrs")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,condition=svyrs>5)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_fuGT5yr_sulf.pdf",
title="Survival by Treament group with complete data excluding the first 5 yrs",myxlim=c(5,23), myylim=c(0.8,1))
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")


matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_fuLT5yr)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_fuLE5yr_sulf.pdf",
title="Survival by Treament group with imputed data for follow up <= 5 years",myxlim=c(0,5), myylim=c(0.8,1))
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_fuLT5yr_complete)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_fuLE5yr_sulf.pdf",
title="Survival by Treament group with complete data within first 5 yrs",myxlim=c(0,5), myylim=c(0.8,1))
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

##############################################################################
## sulfonylurea on age in decades analysis
##############################################################################

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=40 & age<50)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_4050_sulf.pdf",
title="Survival by Treament group with imputed data for age group:[40,50)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=50 & age<60)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_5060_sulf.pdf",
title="Survival by Treament group with imputed data for age group:[50,60)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=60 & age<70)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_6070_sulf.pdf",
title="Survival by Treament group with imputed data for age group:[60,70)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")
print(table(matched_data$factor_afib, matched_data$metformin_grp))

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=70 & age<80)
fit_cox(data=matched_data,
filename="./sulf_plots/survival_curve_missing_refilled_7080_sulf.pdf",
title="Survival by Treament group with imputed data for age group:[70,80)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=80)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_refilled_80plus_sulf.pdf",
title="Survival by Treament group with imputed data for age group:[80,)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")


############################use the complete data only#######################
matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=age>=40 & age<50)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_4050_sulf.pdf",
title="Survival by Treament group with complete data for age group:[40,50)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=age>=50 & age<60)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_5060_sulf.pdf",
title="Survival by Treament group with complete data for age group:[50,60)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=age>=60 & age<70)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_6070_sulf.pdf",
title="Survival by Treament group with complete data for age group:[60,70)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=age>=70 & age<80)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_7080_sulf.pdf",
title="Survival by Treament group with complete data for age group:[70,80)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=age>=80)
fit_cox(data=matched_data,filename="./sulf_plots/survival_curve_missing_removed_80plus_sulf.pdf",
title="Survival by Treament group with complete data for age group:[80,)")
fit_cox(data=matched_data,covariates="+bmi+gender+cdc_division")

