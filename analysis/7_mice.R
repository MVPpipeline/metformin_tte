## all MICE functions are saved in the following file:
source("function_mice.R")

## read and prepare data
source("1_read_data.R")
psdata_sulf <- psdata_sulf_raw

## check height and weight outliers
attach(psdata_sulf)
min(height_cm, na.rm=TRUE)
max(height_cm, na.rm=TRUE)
sum(height_cm>274, na.rm=TRUE)

min(weight_kg, na.rm=TRUE)
max(weight_kg, na.rm=TRUE)
sum(weight_kg>635, na.rm=TRUE)

## set height/weight outliers to missing
psdata_sulf <- psdata_sulf %>% 
   mutate (height_cm=if_else(height_cm>274, NA_real_, height_cm),
           bmi =if_else(height_cm>274 | weight_kg>635, NA_real_, bmi),
           weight_kg=if_else(weight_kg>635, NA_real_,weight_kg)
)		   
## Nelson-Aalen cumulative hazard as imputation predictor (White & Royston 2009)
psdata_sulf$na_hazard <- mice::nelsonaalen(psdata_sulf, svyrs, afib)

attach(psdata_sulf)

## ── CONFIG ─────────────────────────────────────────────────────────────────
TREAT   <- "metformin_grp"      # 0/1; analysis treatment (vs sulfonylurea)
MATCH   <- "sulfonylurea_grp"   # matching variable (PS model LHS)
OUTCOME <- "afib"               # binary event 0/1
TIME    <- "svyrs"              # follow-up years (svdays/365.25)

## Variables to impute and their MICE methods
## height_cm / weight_kg imputed; bmi derived post-imputation
IMPUTE  <- list(height_cm="pmm", weight_kg="pmm", eGFR="pmm", gender="logreg")

## Fully observed variables (used as predictors in MICE but not imputed)
OBSERVED <- c("metformin_grp","sulfonylurea_grp","afib","svyrs","na_hazard","age",
              "yes_hypertension","yes_cerebrovascular","yes_ihd","yes_thyroid",
              "yes_hf","yes_sleepapnea","yes_phd","yes_tobacco","yes_alcohol",
              "yes_betablocker","yes_calciumblocker","yes_diurect","cdc_division","grp_entry")

## PS model
PS_VARS <- c("age","gender","bmi","yes_hypertension","yes_cerebrovascular",
             "yes_ihd","yes_thyroid","yes_hf","yes_sleepapnea","yes_phd",
             "yes_tobacco","yes_alcohol","eGFR","yes_betablocker",
             "yes_calciumblocker","yes_diurect","cdc_division")

## Cox adjustment variables for adjusted models (NULL = PSM only)
COX_ADJ <- c("age","bmi","cdc_division","gender")

## Table 1 display variables (continuous | categorical)
T1_CONT <- c("age","bmi","eGFR","svyrs")
T1_CAT  <- c("gender","yes_hypertension","yes_cerebrovascular","yes_ihd",
             "yes_thyroid","yes_hf","yes_sleepapnea","yes_phd","yes_tobacco",
             "yes_alcohol","yes_betablocker","yes_calciumblocker","yes_diurect",
             "cdc_division","afib")

## MICE / PSM settings
M    <- 50;   
SEED <- 123;   
MAXIT <- 20
CALIPER  <- 0.2;  RATIO <- 1

## Output paths for the main model with 4 covariates
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "AgeBMIGenderCDC_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "AgeBMIGenderCDC_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "AgeBMIGenderCDC.csv")

## Subgroup definitions  list(label, column, levels, drop_from_ps)
SUBGROUPS <- list(
  list(label="age",    col="age",    cuts=c(40,70,Inf),
       lvls=c("40-69","70+"),        drop_ps=NULL),
  list(label="gender", col="gender", lvls=c("M","F"), drop_ps="gender"),
  list(label="bmi",    col="bmi",    cuts=c(0,25,27.5,30,Inf),
       lvls=c("<25","[25,27.5)","[27.5,30)","30+"), drop_ps=NULL),
  list(label="entry_year",    col="grp_entry",    cuts=c(1,2,3,Inf),
       lvls=c("2002-2007","2008-2013", "2014+"), drop_ps=NULL)
)

## the original would have all the mice functions here

## ── MAIN ───────────────────────────────────────────────────────────────────
dir.create(OUT_DIR, showWarnings=FALSE, recursive=TRUE)
cat("Loading data...\n")
dat <- psdata_sulf
##rm(psdata_sulf)

## ── MICE
cat(sprintf("Running MICE (M=%d, seed=%d)...\n", M, SEED))
imp <- run_mice(dat)
n_log <- if(is.null(imp$loggedEvents) || nrow(imp$loggedEvents)==0) 0 else nrow(imp$loggedEvents)
cat(sprintf(" Logged events: %d\n", n_log))
cat("Saving diagnostic plots...\n")
save_diag_plots(imp)


## ── Export imputed dataset (.id 0=observed, 1-M=imputed)
cat("Exporting imputed dataset...\n")
long <- complete(imp, action="long", include=TRUE)
long <- long[order(long$.imp, long$.id),]
names(long)[names(long)==".imp"] <- "imp_id"  # 0=observed, 1-M=imputed
names(long)[names(long)==".id"]  <- "row_id"  # original row number
long$bmi <- long$weight_kg / (long$height_cm/100)^2
write.csv(long, IMP_FILE, row.names=FALSE)
cat(" ->", IMP_FILE, "\n")


## ── Build list of completed (imputed) datasets
imp_list <- lapply(seq_len(M), function(k) complete(imp, k))

## ── Table 1 side-by-side (needs matched data from imp 1 for post-PSM)


###############################################################
##### 1. use COX_ADJ <- c("age","bmi","cdc_division","gender")
## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")


###########################################
##### 2. use COX_ADJ <- c("bmi")
COX_ADJ <- c("bmi")
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "bmi_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "bmi_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "bmi_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")

###########################################
##### 3. use COX_ADJ <- c("age") ###,"bmi","cdc_division","gender")
COX_ADJ <- c("age")
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "ageonly_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "ageonly_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "ageonly_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

##source("make_table1_sidebyside.R")
cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")

########################################################
## 4. use COX_ADJ <- c("cdc_division")
COX_ADJ <- c("cdc_division")
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "cdc_division_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "cdc_division_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "cdc_divisiony_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

##source("make_table1_sidebyside.R")
cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")

########################################################
## 5. use COX_ADJ <- c("gender")
COX_ADJ <- c("gender")
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "gender_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "gender_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "gender_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

##source("make_table1_sidebyside.R")
cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")

#################################################
## 6.  use cox all covariate: all covariates
COX_ADJ <- c("age","bmi","eGFR","cdc_division",
             "gender","yes_hypertension","yes_cerebrovascular","yes_ihd",
             "yes_thyroid","yes_hf","yes_sleepapnea","yes_phd","yes_tobacco",
             "yes_alcohol","yes_betablocker","yes_calciumblocker",
			 "yes_diurect"
             )
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "allcovars_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "allcovar_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "allcovar_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

##source("make_table1_sidebyside.R")
cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")

#################################################
## 7.  use cox_adj: no covariates
COX_ADJ <- I(0)
## Output paths
OUT_DIR  <- "."  
T1_FILE  <- file.path(OUT_DIR, "nocovars_table1_sidebyside.csv")
IMP_FILE <- file.path(OUT_DIR, "nocovar_imputed_long.csv")
RES_FILE <- file.path(OUT_DIR, "nocovar_results.csv")

## ── Cox analyses (MICE-imputed + CCA) ──────────────────────────────────────
cat("Running Cox analyses...\n")
matched_list_out <- list()          # populated inside run_analysis_mice() via <<-
dat_cca          <- na.omit(derive_bmi(dat))  # complete cases for CCA
results_mice     <- list()
results_cca      <- list()

## Build a flat list of all analyses to run: main + every subgroup
analyses <- list(
  list(key="main", analysis="main", subgroup="", subgroup_level="",
       ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL)
)
for (sg in SUBGROUPS) {
  ps_v <- if (!is.null(sg$drop_ps)) setdiff(PS_VARS, sg$drop_ps) else PS_VARS
  if (!is.null(sg$cuts)) {
    for (i in seq_along(sg$lvls)) {
      fe <- sprintf("%s >= %g & %s < %g", sg$col, sg$cuts[i], sg$col, sg$cuts[i+1])
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,i), analysis="subgroup",
        subgroup=sg$label, subgroup_level=sg$lvls[i],
        ps_vars=ps_v, adj=COX_ADJ,filter_expr=fe)
    }
  } else {
    for (lv in sg$lvls) {
      analyses[[length(analyses)+1]] <- list(
        key=paste(sg$label,lv), analysis="subgroup",
        subgroup=sg$label, subgroup_level=lv,
        ps_vars=ps_v, adj=COX_ADJ, filter_expr=sprintf("%s == \'%s\'", sg$col, lv))
    }
  }
}

## Single loop: run MICE and CCA for every analysis
for (a in analyses) {
  results_mice[[a$key]] <- run_analysis_mice(
    imp_list, a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars,a$adj,filter_expr=a$filter_expr)	
  results_cca[[a$key]]  <- run_analysis_cca(
    dat_cca,  a$analysis, a$subgroup, a$subgroup_level,
    a$ps_vars, a$adj, filter_expr=a$filter_expr)
}


## ── Table 1 side-by-side (uses matched data captured from the main MICE run)

##source("make_table1_sidebyside.R")
cat("Building Table 1 (side-by-side)...\n")
tab1 <- make_table1_sidebyside(dat, matched_list_out)
write.csv(tab1, T1_FILE, row.names=FALSE)
cat(" ->", T1_FILE, "\n")

## Stack MICE rows then CCA rows and export
res_df <- rbind(
  do.call(rbind, results_mice[!sapply(results_mice, is.null)]),
  do.call(rbind, results_cca[!sapply(results_cca,  is.null)])
)
write.csv(res_df, RES_FILE, row.names=FALSE)
cat(" ->", RES_FILE, "\n")
cat("Done.\n")