source("1_read_data.R")
source("function_sulf_ps_match.R")
source("function_plot_km.R")

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf)
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_allobs_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the all imputed data")
 
##############with complete data#####################
 
matched_complete <- ps_match_sulf(ps_formula=ps_formula_sulf,
            data=psdata_sulf_complete, condition=T)
matched_complete$metformin_grp <- factor(matched_complete$metformin_grp,
  levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_complete,
plot_title="KM plot by drug group for the complete data",
filename="./sulf_plots/km_complete_allobs_bygrp_sulf.pdf",
ylim=c(0.35,1), xlim=c(0,21)
)
 
######################################################################
########### subgroups: gender
######################################################################

ps_formula_sulf <- sulfonylurea_grp ~age+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf, 
condition=gender=="M")
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
 levels=c(1,0), labels=c("Metformin","Sulfonylurea"))
 

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_male_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the imputed male only")

## for female
matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf, 
condition=gender=="F")
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_female_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the imputed female only")
 
   
######################################################################
########### subgroups: age
######################################################################
ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=age<70)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))
plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_ageLT70_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the imputed age<70 only")


matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=age>=70)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))
 
plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_ageGE70_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the imputed age>=70 only")
 
######################################################################
########### subgroups: bmi
######################################################################
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi<25)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT25_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI <25 only")

matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=25 & bmi<27.5)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT275_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI [25, 27.5) only")
   
## between 27.5 and 30 
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=27.5 & bmi<30)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))
 

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT30_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI [27.5, 30) only")


## bmi>=30
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=30)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(1,0), labels=c("Metformin","Sulfonylurea"))

   
plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_bmiGE30_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI >30 only")








