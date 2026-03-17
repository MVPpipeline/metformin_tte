## use Elias code sent on 12/10
##install.packages("ggsurvfit")
library(survival)
library(ggplot2)
library(ggsurvfit)
library(ggsci)

source("function_plot_km.r")

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf)
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))


plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_allobs_sulf.pdf", 
plot_title="KM plot for the all imputed data", halign=1)

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_allobs_bygrp_sulf.pdf",
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the all imputed data")
 
 
##############with complete data#####################
 
matched_complete <- ps_match_sulf(ps_formula=ps_formula_sulf,
            data=psdata_sulf_complete, condition=T)
matched_complete$metformin_grp <- factor(matched_complete$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))

plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_complete,
filename="./sulf_plots/km_complete_allobs_sulf.pdf", 
plot_title="KM plot for the complete data") 

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_complete,
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the complete data",
filename="./sulf_plots/km_complete_allobs_bygrp_sulf.pdf"
)
 
######################################################################
########### subgroups: gender
######################################################################

ps_formula_sulf <- sulfonylurea_grp ~age+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf, 
condition=gender=="M")
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))

plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_male_sulf.pdf", 
plot_title="KM plot for the imputed male only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_male_bygrp_sulf.pdf",
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the imputed male only")



## for female
matched_all  <- ps_match_sulf(psdata_sulf, ps_formula=ps_formula_sulf, 
condition=gender=="F")
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_female_sulf.pdf", 
plot_title="KM plot for the imputed female only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_female_bygrp_sulf.pdf",
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the imputed female only")
 
   
######################################################################
########### subgroups: age
######################################################################
ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=age<70)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_ageLT70_sulf.pdf", 
plot_title="KM plot for the imputed age<70 only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_ageLT70_bygrp_sulf.pdf",
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the imputed age<70 only")


matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=age>=70)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_ageGE70_sulf.pdf", 
plot_title="KM plot for the imputed age>=70 only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
filename="./sulf_plots/km_imputed_ageGE70_bygrp_sulf.pdf",
group_names=c("sulfonylurea", "Metformin"),
plot_title="KM plot by drug group for the imputed age>=70 only")
 
######################################################################
########### subgroups: bmi
######################################################################
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi<25)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
   
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT25_sulf.pdf", 
plot_title="KM plotfor the imputed BMI <25 only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_bmiLT25_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI <25 only")

matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=25 & bmi<27.5)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))

plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT275_sulf.pdf", 
plot_title="KM plotfor the imputed BMI [25, 27.5) only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_bmiLT275_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI [25, 27.5) only")
   
## between 27.5 and 30 
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=27.5 & bmi<30)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_bmiLT30_sulf.pdf", 
plot_title="KM plotfor the imputed BMI [27.5, 30) only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_bmiLT30_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI [27.5, 30) only")


## bmi>=30
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=bmi>=30)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))

   
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_bmiGE30_sulf.pdf", 
plot_title="KM plot for the imputed BMI >30 only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_bmiGE30_bygrp_sulf.pdf", 
plot_title="KM plot by drug group for the imputed BMI >30 only")

######################################################################
########### subgroups: follow up time
######################################################################
matched_all  <- ps_match_sulf(psdata_sulf, 
ps_formula=ps_formula_sulf,condition=svyrs>=5)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
filename="./sulf_plots/km_imputed_fuGE5yrs_sulf.pdf",
 xlim=c(5,23),
plot_title="KM plot for the imputed followup >= 5 yrs only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_fuGE5yrs_bygrp_sulf.pdf",
xlim=c(5,23),
plot_title="KM plot by drug group for the imputed followup >= 5 yrs only")

##follow up within 5 years
## first create new data for within 5 years followup:
psdata_sulf_fuLT5yr <-psdata_sulf
psdata_sulf_fuLT5yr$svdays[psdata_sulf_fuLT5yr$svyrs>5] <- 365.25*5
psdata_sulf_fuLT5yr$afib[psdata_sulf_fuLT5yr$svyrs>5] <- 0
psdata_sulf_fuLT5yr$svyrs[psdata_sulf_fuLT5yr$svyrs>5] <- 5

matched_all  <- ps_match_sulf(psdata_sulf_fuLT5yr, 
ps_formula=ps_formula_sulf)

matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("sulfonylurea", "Metformin"))
 
plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all,
cutoffs=c(0,1,2,3,4,5), xlim=c(0,5), ylim=c(0.85,1),
filename="./sulf_plots/km_imputed_fuLT5yrs_sulf.pdf", 
plot_title="KM plot for the imputed followup < 5 yrs only")

plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
cutoffs=c(0,1,2,3,4,5), xlim=c(0,5),ylim=c(0.85,1),
group_names=c("sulfonylurea", "Metformin"),
filename="./sulf_plots/km_imputed_fuLT5yrs_bygrp_sulf.pdf",
plot_title="KM plot by drug group for the imputed followup < 5 yrs only")

  








