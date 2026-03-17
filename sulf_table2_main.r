
## For Table 2
##source("ps_match_sulf.R")
source("function_fit_cox.R")

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, 
       data=psdata_sulf, condition=T)

#fit cox model without covariates (matched on sulfonylurea but analysis on metformin)
fit_cox(data=matched_data, covariates=NULL,
filename="./sulf_plots/survival_curve_missing_refilled_all_sulf.pdf",
title="Survival by Treament group with imputed data, no covariates")

## The ggcoxzph plot doesn't show anything within the function fit_cox() so plot here
##title="Survival by Treament group with imputed data, no covariates")
#jpeg("ggcoxzph_missing_refilled_all_sulf.jpeg", width=5,height=5, units="in", res=300)
#ggcoxzph(tt) + labs(title="Shoenfeld Residuals for metformin Group")
#dev.off()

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


############ on complete data
matched_data_complete <- ps_match_sulf(ps_formula=ps_formula_sulf, 
       data=psdata_sulf_complete, condition=T)

#fit cox model without covariates 
fit_cox(data=matched_data_complete, covariates=NULL,
filename="./sulf_plots/survival_curve_missing_removed_all_sulf.pdf",
title="Survival by Treament group with complete data, no covariates")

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