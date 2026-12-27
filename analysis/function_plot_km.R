plot_km_jama <- function(
formula,
data,
show_p=TRUE,  ## add p value to the plot
cutoffs=c(0,5,10,15,20),
xlim=c(0,22),
ylim=c(0.5,1),
group_names=NULL,
plot_title="KM survival curve",
filename=NULL,
halign=1,  ## risk table numbers aligned: 1(right), 0(left), 0.5(default centered)
width=7.1, height=5.0, units="in", dpi=300
){

  #fit the model
  fit <- survfit2(formula, data=data)

  p <- fit %>% ggsurvfit(fit, type="survival") + 
   ##add_censor_mark() +
   (if (show_p) 
   add_pvalue(caption = "Log-rank {p.value}",
   location="annotation", x=15, y=0.9) 
    else NULL) +
   add_confidence_interval() + 
   add_risktable( 
     times=cutoffs,
     risktable_stats = c(
	 ##"n.risk",
	 "{if(n.risk < 10) '<10' else as.character(n.risk)}",	 
	 "{if(cum.event < 10) '<10' else as.character(cum.event)}"
	     ),
	 stats_label = list(
      "{if(n.risk < 10) '<10' else as.character(n.risk)}"="At risk",
      "{if(cum.event < 10) '<10' else as.character(cum.event)}" = "Atrial fibrillation"
         ), 
   hjust=halign
   )   +
   scale_ggsurvfit() +
   scale_color_jama() +
   scale_fill_jama() +
   labs(title=plot_title, x="Time (years)") +
   theme (plot.title=element_text(hjust=0.5) ) +
   scale_x_continuous(
        limits=xlim,
        breaks=cutoffs, 
        expand=expansion(mult=c(0.08,0.05)))  +
    scale_y_continuous(limits=c(0,1)) + coord_cartesian(ylim=ylim)

p_build <- ggsurvfit_build(p)
ggsave(filename, device="pdf", plot=p_build, width=width, 
height=height, dpi=dpi)
}
