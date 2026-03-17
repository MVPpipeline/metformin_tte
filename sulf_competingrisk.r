
############################################################
## 4. Is there benefit to a competing risks model for death?
##############$#############################################

##set.seed(123)
##idx <- sample(seq_len(nrow(matched_data)), 100000)
##matched_data_subset <-matched_data[idx,]
ps_formula_sulf <- sulfonylurea_grp ~age+gender+bmi+yes_hypertension+
yes_cerebrovascular+yes_ihd+yes_thyroid+yes_hf+yes_sleepapnea+
yes_phd+yes_tobacco+yes_alcohol+eGFR+yes_betablocker+yes_calciumblocker+yes_diurect

matched_data <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=T)

status_cr <- with(matched_data, ifelse(afib==1,1,ifelse(death==1,2,0)))
fit_fg <-crr(ftime=matched_data$svyrs, fstatus=status_cr, 
cov1=as.matrix(matched_data["metformin_grp"]))
fit_fg

##convergence:  TRUE 
##coefficients:
##metformin_grp 
##      0.05286 
##standard errors:
##[1] 0.02134
##two-sided p-values:
##metformin_grp 
##        0.013
		
ci <- cuminc(ftime=matched_data$svyrs, fstatus=status_cr, 
group=matched_data$metformin_grp)

##use ggplot2
##remove special elements
ci_names <- names(ci)
curve_names <-ci_names[sapply(ci, function(x) is.list(x) && !is.null(x$time)&& !is.null(x$est))]
##curve_names <- ci_names[!ci_names %in% c("Tests", "Call")] #exclude non-curve elements
plot_data <- dplyr::bind_rows(
  lapply(curve_names, function(nm){
     data.frame(
	    time=ci[[nm]]$time,
		est =ci[[nm]]$est,
		group=nm
		)
		})
		)

plot_data <- plot_data %>% 
   mutate(group_label=case_when(
     group == "0 1" ~ "sulfonylurea:Afib",
	 group == "1 1" ~ "Metformin:Afib",
     group == "0 2" ~ "sulfonylurea:Death",
	 group == "1 2" ~ "Metformin:Death",
	 TRUE ~ group
))	
 
label_data <- plot_data%>%group_by(group) %>% filter(time==max(time))	
ggplot(plot_data,aes(x=time, y=est, color=group_label))+
           geom_line(size=1.2) +  			  
		   geom_text_repel(data=label_data,aes(label=group_label), nudge_x=5,direction="y")+
		   scale_color_jama() +		   

		   labs(
		      title="Competing risk (sulfonylurea as control)",
			  y="Cumulative incidence",
			  x="Time",
			  color="Group"
			  ) 	+
			  theme_minimal() 
		
ggsave("./sulf_plots/competing_risk_graph_all_sulf.pdf",
width=6, height=5, dpi=300)

#################################################################		
## For age above 70
matched_data_ge70 <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age>=70)
status_cr_ge70 <- with(matched_data_ge70, ifelse(afib==1,1,ifelse(death==1,2,0)))
fit_fg_ge70 <-crr(ftime=matched_data_ge70$svyrs, fstatus=status_cr_ge70, 
cov1=as.matrix(matched_data_ge70["metformin_grp"]))
fit_fg_ge70

ci_ge70 <- cuminc(ftime=matched_data_ge70$svyrs, fstatus=status_cr_ge70, 
group=matched_data_ge70$metformin_grp)

##use ggplot2
plot_data <- dplyr::bind_rows(
  lapply(curve_names, function(nm){
     data.frame(
	    time=ci_ge70[[nm]]$time,
		est =ci_ge70[[nm]]$est,
		group=nm
		)
		})
		)

plot_data <- plot_data %>% 
   mutate(group_label=case_when(
     group == "0 1" ~ "sulfonylurea:Afib",
	 group == "1 1" ~ "Metformin:Afib",
     group == "0 2" ~ "sulfonylurea:Death",
	 group == "1 2" ~ "Metformin:Death",
	 TRUE ~ group
))	
 
label_data <- plot_data%>%group_by(group) %>% filter(time==max(time))	
ggplot(plot_data,aes(x=time, y=est, color=group_label))+
           geom_line(size=1.2) +  			  
		   geom_text_repel(data=label_data,aes(label=group_label), nudge_x=5,direction="y")+
		   scale_color_jama() +		   

		   labs(
		      title="Competing risk with age>=70 (sulfonylurea as control)",
			  y="Cumulative incidence",
			  x="Time",
			  color="Group"
			  ) 	+
			  theme_minimal() 
ggsave("./sulf_plots/competing_risk_graph_ge70_sulf.pdf", 
          width=6, height=5, dpi=300)		


## For age < 70
matched_data_lt70 <- ps_match_sulf(ps_formula=ps_formula_sulf, data=psdata_sulf, condition=age<70)
status_cr_lt70 <- with(matched_data_lt70, ifelse(afib==1,1,ifelse(death==1,2,0)))
fit_fg_lt70 <-crr(ftime=matched_data_lt70$svyrs, fstatus=status_cr_lt70, 
cov1=as.matrix(matched_data_lt70["metformin_grp"]))
fit_fg_lt70

ci_lt70 <- cuminc(ftime=matched_data_lt70$svyrs, fstatus=status_cr_lt70, 
group=matched_data_lt70$metformin_grp)

##use ggplot2
plot_data <- dplyr::bind_rows(
  lapply(curve_names, function(nm){
     data.frame(
	    time=ci_lt70[[nm]]$time,
		est =ci_lt70[[nm]]$est,
		group=nm
		)
		})
		)

plot_data <- plot_data %>% 
   mutate(group_label=case_when(
     group == "0 1" ~ "sulfonylurea:Afib",
	 group == "1 1" ~ "Metformin:Afib",
     group == "0 2" ~ "sulfonylurea:Death",
	 group == "1 2" ~ "Metformin:Death",
	 TRUE ~ group
))	
 
label_data <- plot_data%>%group_by(group) %>% filter(time==max(time))	
ggplot(plot_data,aes(x=time, y=est, color=group_label))+
           geom_line(size=1.2) +  			  
		   geom_text_repel(data=label_data,aes(label=group_label), nudge_x=5,direction="y")+
		   scale_color_jama() +		   

		   labs(
		      title="Competing risk with age<70 (sulfonylurea as control)",
			  y="Cumulative incidence",
			  x="Time",
			  color="Group"
			  ) 	+
			  theme_minimal() 
ggsave("./sulf_plots/competing_risk_graph_lt70_sulf.pdf",
width=6, height=5, dpi=300)		











