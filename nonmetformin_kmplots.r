### Jan 13, 2026
### to create publication quality km plots for the original
### cohort with and witout being imputed

source("function_ps_match.r")

ps_formula <- metformin_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_all  <- ps_match(psdata_none, ps_formula=ps_formula)
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("nonmetformin", "Metformin"))
 
p <- plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all)
ggsave(filename="./non_sulf_plots/km_imputed_allobs_nonemetformin.pdf", 
plot=p, width=6, height=5, dpi=300)

p<-plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("nonmetformin", "Metformin"))
ggsave(filename="./non_sulf_plots/km_imputed_allobs_bygrp_nonemetformin.pdf", 
plot=p, width=6, height=5, dpi=300)

## for complete data
matched_all  <- ps_match(psdata_none_complete, ps_formula=ps_formula)
matched_all$metformin_grp <- factor(matched_all$metformin_grp,
   levels=c(0,1), labels=c("nonmetformin", "Metformin"))
 
p <- plot_km_jama(Surv(svyrs, afib)~ 1, data=matched_all)
ggsave(filename="./non_sulf_plots/km_complete_allobs_nonemetformin.pdf", 
plot=p, width=6, height=5, dpi=300)

p<-plot_km_jama(Surv(svyrs, afib)~ metformin_grp, data=matched_all,
group_names=c("nonmetformin", "Metformin"))
ggsave(filename="./non_sulf_plots/km_complete_allobs_bygrp_nonemetformin.pdf", 
plot=p, width=6, height=5, dpi=300)
