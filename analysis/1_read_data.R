############# use sulfonylurea as control group ########################
### need to use 0/1 instead of yes/no for sulfonylurea_grp

setwd("THE PATH IS HIDDEN HERE FOR DATA SECURITY")

library(survival)
library(survminer)
library(tableone)
library(MatchIt)
library(scales)
library(cmprsk)
library(ggplot2)
library(ggsci)
library(dplyr)
library(ggrepel)
library(ggsurvfit)

#sink(file=paste0("Routput_sulf_read_data", Sys.Date(), ".txt")
##sink(file="Routput_sulf_read_data.txt")

########################################################################################
### step 1:        read/check/manipulate data                                        ###
########################################################################################

## Read in the csv data generated from ms sql
psdata_sulf <- read.csv(file="../Data/sulf_data.csv",sep =",",header=TRUE)

#check data types
print("check data type right after reading the data\n")
str(psdata_sulf)  

##remove svtime 0
psdata_sulf <- psdata_sulf[psdata_sulf$svdays > 0,]
#correct the data types of age (int), bmi and eGFR (character)
psdata_sulf$age <- as.numeric(psdata_sulf$age)
psdata_sulf$bmi <- as.numeric(psdata_sulf$bmi)
psdata_sulf$height <- as.numeric(psdata_sulf$height)
psdata_sulf$weight <- as.numeric(psdata_sulf$weight)
psdata_sulf$eGFR <- as.numeric(psdata_sulf$eGFR)
psdata_sulf$svyrs <- as.numeric(psdata_sulf$svdays/365.25)

##convert gender from 0/1 to F/M
psdata_sulf$gender[psdata_sulf$gender == "NULL"] <- NA 
psdata_sulf$gender <- factor(psdata_sulf$gender, levels = c(0,1), labels=c("F", "M"))
table(psdata_sulf$gender, useNA="always")

## convert all other 0/1 integer/numeric columns to factor with No/Yes
yes_cols <- grep("^yes_", names(psdata_sulf), value=TRUE)

psdata_sulf[yes_cols] <- lapply(psdata_sulf[yes_cols], function(x) factor(x, levels=c(0,1), labels=c("No", "Yes")))
psdata_sulf$sulfonylurea_grp <- factor(psdata_sulf$sulfonylurea_grp, levels=c(0,1), labels=c("No","Yes"))
psdata_sulf$factor_afib <- factor(psdata_sulf$afib, levels=c(0,1), labels=c("No", "Yes"))
psdata_sulf$cdc_division <- as.factor(psdata_sulf$region)

print("check all column data types after data type conversion\n")
str(psdata_sulf)

## check missing data
sapply(psdata_sulf,function(x) sum(is.na(x))/length(x) * 100)
##conclusion: only bmi (34%), eGFR (23%), gender (0.95%) have missing values

## use tableone package to get all variable names
allvar <- dput(names(psdata_sulf))

## categorical only
catVars <-c("metformin_grp", "gender", "yes_hypertension", "yes_cerebrovascular", "yes_ihd", 
"yes_thyroid", "yes_hf", "yes_sleepapnea", "yes_phd", "yes_tobacco", 
"yes_alcohol", "yes_betablocker", "yes_calciumblocker", 
"yes_diurect", "cdc_division")

## add afib as factor for CreaateTableOne only
catVars2 <- c("factor_afib",catVars)

## overall for each categorical variable
tab1_overall_orig<- CreateTableOne(data=psdata_sulf, vars=catVars2)
print("The original data table 1 for overall")
print(tab1_overall_orig, smd=TRUE)

##by metformin group
tab1_bygrp_orig<- CreateTableOne(data=psdata_sulf, vars=catVars2,strata="metformin_grp", test=FALSE)
print("The original data table 1 by metformin group")
print(tab1_bygrp_orig, smd=TRUE)

## by sulfonylurea group
tab1_bygrp_orig<- CreateTableOne(data=psdata_sulf, vars=catVars2,strata="sulfonylurea_grp", test=FALSE)
print("The original data table 1 by sulfonylurea group")
print(tab1_bygrp_orig, smd=TRUE)

################### two sets of data: complete data vs imputed data #####################
## remove those missing first
psdata_sulf_complete <- na.omit(psdata_sulf[,allvar])

## keep a copy with missing values for multiple imputation (7_mice.R)
psdata_sulf_raw <- psdata_sulf

## fill in the missings for imputed data
psdata_sulf$bmi[is.na(psdata_sulf$bmi)] <- mean(psdata_sulf$bmi, na.rm = TRUE )
psdata_sulf$eGFR[is.na(psdata_sulf$eGFR)] <- mean(psdata_sulf$eGFR, na.rm = TRUE )
## For categorical: most common value
psdata_sulf$gender[is.na(psdata_sulf$gender)] <- names(which.max(table(psdata_sulf$gender)))

## check data type and factor levels
factor_check <- data.frame(
Variable=names(psdata_sulf), 
Is_factor=sapply(psdata_sulf, is.factor),
N_levels=sapply(psdata_sulf, function(x) if (is.factor(x)) nlevels(x) else NA),
unique_values=sapply(psdata_sulf, function(x) if (is.factor(x)) length(unique(x)) else NA)
 )
print(factor_check)