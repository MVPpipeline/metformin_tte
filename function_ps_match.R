
ps_match <- function(data=NULL, condition=TRUE, ps_formula=NULL) {

## based on the condition to subset the data before matching
subdata <- data[eval(substitute(condition), data, parent.frame()),]
##print(subdata[1,])
#print(nrow(subdata))

#print("The mean and median of svdays before matching by metformin group:")
#print(mean(subdata$svdays))
#print(median(subdata$svdays))
#print(tapply(subdata$svdays, subdata$metformin_grp, mean, na.rm=TRUE))
#print(tapply(subdata$svdays, subdata$metformin_grp, median, na.rm=TRUE))

## run glm model to get propensity score and merge back to the psdata 
ps_model<-glm(ps_formula, data=subdata, family=binomial())
#print(nrow(ps_model))
#print(ps_model)

subdata$pscore<-predict(data=subdata, ps_model, type="response")
#print("the pscore is:")
#print(nrow(subdata$pscore))

## 1:1 matching using MatchIt package
match_obj <- matchit(ps_formula, data=subdata, method='nearest', ratio=1, caliper=0.2)
##print("The match_obj")
##print(match_obj)

## matched dataset 
matched_data <- match.data(match_obj)

##print("matched weights")
##print(matched_data$weights)

## TableOne before and after matching
## table 1, overall for each categorical variable
#tab1_before<- CreateTableOne(data=subdata, vars=c("svdays",catVars2))
#print("Before matching,  Table 1 for overall") 
#print(tab1_before, smd=TRUE)

#tab1_before_by_metformin<- CreateTableOne(data=subdata, vars=c("svdays",catVars2),strata="metformin_grp", test=FALSE)
#print("Before matching,  Table 1 by metformin group") 
#print(tab1_before_by_metformin, smd=TRUE)

tab1_after<- CreateTableOne(data=matched_data, vars=c("svdays",catVars2))
print("After matching,  Table 1 for overall") 
print(tab1_after, smd=TRUE)

tab1_after_by_metformin<- CreateTableOne(data=matched_data, vars=c("svdays",catVars2), 
strata="metformin_grp", test=FALSE)
print("After matching,  Table 1 by metformin group") 
print(tab1_after_by_metformin, smd=TRUE)

print("The mean and median of svdays after matching by metformin group:")
#print(mean(subdata$svdays))
#print(median(subdata$svdays))
print(tapply(matched_data$svdays, matched_data$metformin_grp, mean, na.rm=TRUE))
print(tapply(matched_data$svdays, matched_data$metformin_grp, median, na.rm=TRUE))
print(table(matched_data$factor_afib, matched_data$metformin_grp))

#print(means, medians)
return (matched_data)
}

