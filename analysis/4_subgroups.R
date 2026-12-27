source("1_read_data.R")
source("function_sulf_ps_match.R")
source("function_fit_cox.R")

## Subgroup analyses

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
  yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
  yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
                              condition=age>=40 & age<70)
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_LT70_sulf.pdf",
        title="Survival by Treament group with refilled data for age group <70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
                              condition=age>=70)
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_GE70_sulf.pdf",
        title="Survival by Treament group with refilled data for age group >=70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

## with complete data
matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, 
                              condition=age>=40 & age<70)
fit_cox(data=matched_data,
        filename="survival_curve_missing_removed_LT70_sulf.pdf",
        title="Survival by Treament group with complete data for age group <70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data<- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, 
                             condition=age>=70)
fit_cox(data=matched_data,
        filename="survival_curve_missing_removed_GE70_sulf.pdf",
        title="Survival by  Treament group with complete data for age group >=70")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

###--------------------------------------------------------------------------------------
###sub analysis on gender
###--------------------------------------------------------------------------------------
#remove gender before matching
ps_formula <- sulfonylurea_grp ~age+bmi+yes_hypertension+
  yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
  yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=gender=='M')
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_male_sulf.pdf",
        title="Survival by Treament group with imputed data for male")
fit_cox(data=matched_data,covariates="+age+bmi+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=gender=='F')
fit_cox(data=matched_data,filename="survival_curve_missing_refilled_female_sulf.pdf",
        title="Survival by Treament group with imputed data for female")
fit_cox(data=matched_data,covariates="+age+bmi+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, condition=gender=='M')
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_male_sulf.pdf",
        title="Survival by Treament group with complete data for male")
fit_cox(data=matched_data_complete,covariates="+age+bmi+cdc_division")

matched_data_complete<- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, condition=gender=='F')
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_female_sulf.pdf",
        title="Survival by Treament group with complete data for female")
fit_cox(data=matched_data_complete,covariates="+age+bmi+cdc_division")

###--------------------------------------------------------------------------------------
###sub analysis on BMI withcutoffs: 25, 27.5, 30
###--------------------------------------------------------------------------------------
ps_formula <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
  yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
  yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

#### sub analysis on bmi and on the imputed data
matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>0 & bmi<25)
fit_cox(data=matched_data,filename="survival_curve_missing_refilled_lowbmi_sulf.pdf",
        title="Survival by Treament group with imputed data for BMI<25")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=25 & bmi<27.5)
fit_cox(data=matched_data,filename="survival_curve_missing_refilled_normalbmi_sulf.pdf",
        title="Survival by Treament group with imputed data for 25<=BMI<27.5")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=27.5 & bmi<30)
fit_cox(data=matched_data,filename="survival_curve_missing_refilled_overwt2_sulf.pdf",
        title="Survival by Treament group with imputed data for 27.5<=BMI<30")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data<- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf, condition=bmi>=30)
fit_cox(data=matched_data,filename="survival_curve_missing_refilled_obese_sulf.pdf",
        title="Survival by Treament group with imputed data for BMI>=30")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

#### sub analysis on bmi and on the complete data
matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
                                       condition=bmi>0 & bmi<25)
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_lowbmi_complete_sulf.pdf",
        title="Survival by Treament group with complete data for BMI<25")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
                                       condition=bmi>=25 & bmi<27.5)
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_normalbmi_sulf.pdf",
        title="Survival by Treament group with complete data for 25<=BMI<27.5")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete,
                                       condition=bmi>=27.5 & bmi<30)
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_overwt_sulf.pdf",
        title="Survival by Treament group with complete  data for 27.5<=BMI<30")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

matched_data_complete <- ps_match_sulf(ps_formula=ps_formula, data=psdata_sulf_complete, 
                                       condition=bmi>=30)
fit_cox(data=matched_data_complete,filename="survival_curve_missing_removed_obese_sulf.pdf",
        title="Survival by Treament group with complete data for BMI>=30")
fit_cox(data=matched_data_complete,covariates="+age+bmi+gender+cdc_division")

########################################################################################
###       sub-analysis on entry year in 6-year interval
### 2002-2007; 2008-2013; 2013+                                             ###
########################################################################################
## with refilled data

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf,
                              condition=grp_entry==1)
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_entry2002to2007_sulf.pdf",
        title="Survival by Treament group with refilled data entry year 2002 to 2007")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
                              condition=grp_entry==2)
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_entry2008to2013_sulf.pdf",
        title="Survival by Treament group with refilled data entry year 2008 to 2013")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, 
                              condition=grp_entry==3)
fit_cox(data=matched_data,
        filename="survival_curve_missing_refilled_entry2014orlater_sulf.pdf",
        title="Survival by Treament group with refilled data entry year from 2014")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

## with complete data
matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, 
                              condition=grp_entry==1)
fit_cox(data=matched_data,
        filename="survival_curve_missing_removed_entry2002to2007_sulf.pdf",
        title="Survival by Treament group with missing removed data entry year 2002 to 2007")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf,
                              data=psdata_sulf_complete, 
                              condition=grp_entry==2)
fit_cox(data=matched_data,
        filename="survival_curve_missing_removed_entry2008to2013_sulf.pdf",
        title="Survival by Treament group with missing removed data entry year 2008 to 2013")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, 
                              data=psdata_sulf_complete, 
                              condition=grp_entry==3)
fit_cox(data=matched_data,
        filename="survival_curve_missing_removed_entry2014orlater_sulf.pdf",
        title="Survival by Treament group with missing removed data entry year from 2014")
fit_cox(data=matched_data,covariates="+age+bmi+gender+cdc_division")