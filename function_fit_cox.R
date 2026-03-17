
## function to run cox model and output the results
##source("function_extract_cox_results.R")
fit_cox <- function(data, svyrs=svyrs, condition=T, covariates = NULL, 
                    filename = NULL,title = NULL, myxlim=c(0,23), 
					myylim=c(0.2,1.0))
					{

##get subset
subdata <- data[eval(substitute(condition), data, parent.frame()),]
	
## model formula
rhs <- "metformin_grp"

if (!is.null(covariates)) {
rhs <- paste(c(rhs, covariates), collapse= " + ")
}

coxph_string <- paste0("Surv(",svyrs,"afib) ~ ", rhs)
coxph_formula <- as.formula(coxph_string)

## fit model		
cox_model <- coxph(coxph_formula, data=subdata)

##print("Use extract_cox_results function")
##print(extract_cox_results(cox_model, "cox model"))
##print(cox_model)

##get summary of the model	
summ <- summary(cox_model)
	
## only print out number of event, n, beta, se, and p value	
	cf <- as.matrix(summ$coefficients)
	if (is.null(colnames(cf))) {
	     colnames(cf) <- names(summ$coefficients)
		 rownames(cf) <- names(summ$coefficients)
		 }
	coef_out <-	data.frame(Coef = cf[,"coef"], 
		SE=cf[,"se(coef)"], p.value=cf[,"Pr(>|z|)"],
		event=summ$nevent, n=summ$n
		)
	
	
if (!is.null(covariates)) {	
	print("Added the following extra covariates:")
	print(covariates)	
}
    print("-------------------------------------------")
    print("The results for the beta of metformin grp:")
	print("-------------------------------------------")
	print(coef_out[1,])

#coxph_formula <- as.formula(paste0("Surv(svyrs,afib) ~ metformin_grp", covariates))
#print("cox formula")
#print(coxph_formula)
#Surv(svyrs, afib) ~ metformin_grp

##can't get it work so hard coded for the model without any extra covar.
#fit<- survfit(coxph_formula, data=subdata)

if (is.null(covariates)) {
fit <- survfit(Surv(svyrs,afib) ~ metformin_grp, data=subdata)

gplot_complete <- ggsurvplot(fit, data=subdata
, pval=TRUE, conf.int=TRUE, risk.table=TRUE, linetype="solid", 
size=0.1,xlim=myxlim,ylim=myylim,
lengend.labs=c("Sulfonylurea", "Metformin"), title=title,
ggtheme = NULL,
  tables.theme = NULL)

ggsave(filename, plot=gplot_complete$plot, width=10, height=6,dpi=300)
}



}

junk <- function(){	
#return (fit_complete)
#Schoenfeld residuals test
print("------------------------------")
print("Schoenfeld residuals test")
print("------------------------------")
ph_test <- cox.zph(cox_model, transform="km") 
#print(ph_test)	
return (ph_test)  ## will plot outside of this function

	}