
############## sensitive analysis for the paper ###########################
############## use non metformin as control group ########################
### Last run: 2/3/2026

## add the libararies if running in new R session

setwd("//va_brdata/mvpfs/VA_MVP_IA/rli/TTE/R_analysis/")
library(survival)
library(MatchIt)
library(survminer)
library(tableone)

library(splines)
library(scales)
library(riskRegression)
library(timeROC)
library(cmprsk)
library(ggplot2)
library(ggsci)
library(dplyr)
library(ggrepel)
#sink(file=paste0("Routput_nonmetformin_read_data", Sys.Date(), ".txt")
##sink(file="Routput_nonmetformin_read_data.txt")
########################################################################################
### step 1:        read/check/manipulate data                                               ###
########################################################################################

## Read in the csv data generated from ms sql
psdata_none <- read.csv(file="nonmetformin_data.csv",sep =",",header=TRUE)

## replace patientICN with sequential numbers
psdata_none$id <- match(psdata_none$PatientICN, unique(psdata_none$PatientICN))
#remove some columns
psdata_none$PatientICN <- NULL
psdata_none$met_secondLE90days  <- NULL
psdata_none$sulf_secondLE90days <- NULL
psdata_none$yes_death_after_afib <- NULL

## put id as the first column
psdata_none <- psdata_none[,c("id", setdiff(names(psdata_none), "id"))]

#check data types
print("check data type right after reading the data\n")
str(psdata_none)  

#correct the data types of age (int), bmi and eGFR (character)
psdata_none$age <- as.numeric(psdata_none$age)
psdata_none$bmi <- as.numeric(psdata_none$bmi)
psdata_none$eGFR <- as.numeric(psdata_none$eGFR)
psdata_none$svyrs <- as.numeric(psdata_none$svdays/365.25)

##convert gender from 0/1 to F/M
psdata_none$gender <- factor(psdata_none$gender, levels = c(0,1), labels=c("F", "M"))

## convert all other 0/1 integer/numeric columns to factor with No/Yes
yes_cols <- grep("^yes_", names(psdata_none), value=TRUE)

psdata_none[yes_cols] <- lapply(psdata_none[yes_cols], function(x) factor(x, levels=c(0,1), labels=c("No", "Yes")))
##psdata_none$metformin_grp <- factor(psdata_none$metformin_grp, levels=c(0,1), labels=c("No","Yes"))
psdata_none$sulfonylurea_grp <- factor(psdata_none$sulfonylurea_grp, levels=c(0,1), labels=c("No","Yes"))
psdata_none$factor_afib <- factor(psdata_none$afib, levels=c(0,1), labels=c("No", "Yes"))
psdata_none$cdc_division <- as.factor(psdata_none$region)

print("check all column data types after data type conversion\n")
str(psdata_none)

## check missing data
sapply(psdata_none,function(x) sum(is.na(x))/length(x) * 100)
##conclusion: only bmi (23%), eGFR (10%), gender (0.5%) have missing values

## use tableone package to get all variable names
allvar <- dput(names(psdata_none))

## categorical only
catVars <-c("metformin_grp", "gender", "yes_hypertension", "yes_cerebrovascular", "yes_ihd", 
"yes_thyroid", "yes_hf", "yes_sleepapnea", "yes_phd", "yes_tobacco", 
"yes_alcohol", "yes_betablocker", "yes_calciumblocker", 
"yes_diurect", "cdc_division")

## add afib as factor for CreaateTableOne only
catVars2 <- c("factor_afib",catVars)

## overall for each categorical variable
tab1_overall_orig<- CreateTableOne(data=psdata_none, vars=catVars2)
print("The original data table 1 for overall")
print(tab1_overall_orig, smd=TRUE)

##by metformin group
tab1_bygrp_orig<- CreateTableOne(data=psdata_none, vars=catVars2,strata="metformin_grp", test=FALSE)
print("The original data table 1 by metformin group")
print(tab1_bygrp_orig, smd=TRUE)

## by sulfonylurea group
tab1_bygrp_orig<- CreateTableOne(data=psdata_none, vars=catVars2,strata="sulfonylurea_grp", test=FALSE)
print("The original data table 1 by sulfonylurea group")
print(tab1_bygrp_orig, smd=TRUE)

################### two sets of data: complete data vs imputed data #####################
## remove those missing first
psdata_none_complete <- na.omit(psdata_none[,allvar])

## fill in the missings for imputed data
psdata_none$bmi[is.na(psdata_none$bmi)] <- mean(psdata_none$bmi, na.rm = TRUE )
psdata_none$eGFR[is.na(psdata_none$eGFR)] <- mean(psdata_none$eGFR, na.rm = TRUE )
## For categroical: most common value
psdata_none$gender[is.na(psdata_none$gender)] <- as.character(stats:: na.omit(psdata_none$gender))[which.max(table(na.omit(psdata_none$gender)))]
