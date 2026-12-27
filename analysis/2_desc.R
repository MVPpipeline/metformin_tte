source("1_read_data.R")
source("function_sulf_ps_match.R")

ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect+cdc_division

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf_complete, condition=T)

## Descriptive results
CreateTableOne(data=matched_data, vars=c('age', 'bmi', 'eGFR','sulfonylurea_grp',catVars2))
##by metformin group 
CreateTableOne(data=matched_data, vars=c( 'svdays','age', 'bmi', 'eGFR',
catVars2),strata="metformin_grp", test=TRUE)