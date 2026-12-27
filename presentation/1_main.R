suppressMessages(source("0_init.R"))

var_name_data <- readxl::read_excel(paste0(inputfolder,"/filled_0_mapping.xlsx"))
var_name_data$var_name <- gsub("indicator of ","", var_name_data$var_name)
var_name_data$var_name <- trimws(var_name_data$var_name)
var_name_data$var_name <- str_to_sentence(var_name_data$var_name)
var_name_data$var_name[var_name_data$var == "cdc_division"] <- "CDC geographic division"
var_name_data$var_name[var_name_data$var == "eGFR"] <- "eGFR"
var_name_data$Note <- NULL

# Ordered variables 
vars <- c("afib",
          "age",
          "gender",
          "bmi",
          "eGFR",
          "yes_tobacco",
          "yes_alcohol",
          "yes_hypertension",
          "yes_ihd",
          "yes_hf",
          "yes_cerebrovascular",
          "yes_phd",
          "yes_sleepapnea",
          "yes_thyroid",
          "yes_betablocker",
          "yes_calciumblocker",
          "yes_diurect",
          "cdc_division",
          "svdays")

# Table 1
data <- readxl::read_excel(paste0(inputfolder,"/filled_1_descriptive.xlsx"), skip = 3, sheet = "main_cohort_cca") %>% as.data.frame()
names(data) <- trimws(names(data))
names(data)[names(data) == "pvalue"] <- "p_value"
data$var_level[data$var_level=="NA"] <- "-"
data$var_level[is.na(data$var_level)] <- "-"
data$var_level <- str_to_sentence(data$var_level)
data$var_level[data$var=="cdc_division"] <- str_to_title(data$var_level[data$var=="cdc_division"])
table(data$`metformin group`)
data <- merge(data, var_name_data)
addmargins(table(data$var_type))
data <- data %>% # Give both p-value rows the same value
  group_by(var) %>%
  mutate(p_value = first(na.omit(p_value))) %>%
  ungroup() %>%
  as.data.frame()
data <- data %>%
  pivot_wider(names_from = `metformin group`,
    values_from = c(mean, sd, n_participants),
    names_glue = "{.value}_{`metformin group`}") %>% as.data.frame()
# Get % for binary/categorical variables
N_exp   <- data$n_participants_exposed[data$var == "age"]
N_unexp <- data$n_participants_unexposed[data$var == "age"]
fmt_n_pc <- function(n, N) paste0(format(n, big.mark = ",", trim = TRUE), " (", sprintf("%.1f", 100 * n / N), ")")
data$n_pc_exposed   <- fmt_n_pc(data$n_participants_exposed, N_exp)
data$n_pc_unexposed <- fmt_n_pc(data$n_participants_unexposed, N_unexp)
data$n_pc_combined  <- fmt_n_pc(data$n_participants_exposed + data$n_participants_unexposed, N_exp + N_unexp)
# Convert follow-up days to years
data$mean_exposed <- as.numeric(data$mean_exposed)
data$mean_unexposed <- as.numeric(data$mean_unexposed)
data$sd_exposed <- as.numeric(data$sd_exposed)
data$sd_unexposed <- as.numeric(data$sd_unexposed)
data$mean_exposed[data$var=="svdays"] <- data$mean_exposed[data$var=="svdays"]/365.25
data$sd_exposed[data$var=="svdays"] <- data$sd_exposed[data$var=="svdays"]/365.25
data$mean_unexposed[data$var=="svdays"] <- data$mean_unexposed[data$var=="svdays"]/365.25
data$sd_unexposed[data$var=="svdays"] <- data$sd_unexposed[data$var=="svdays"]/365.25
data$var_name[data$var=="svdays"] <- gsub("days","years",data$var_name[data$var=="svdays"])
# Combined mean (Source: https://www.cochrane.org/es/authors/handbooks-and-manuals/handbook/current/chapter-06#_Ref536445431)
data$mean_combined <- (data$n_participants_exposed*data$mean_exposed + data$n_participants_unexposed*data$mean_unexposed) / (data$n_participants_exposed + data$n_participants_unexposed)
# Combined SD (Source: https://www.cochrane.org/es/authors/handbooks-and-manuals/handbook/current/chapter-06#_Ref536445431)
data$sd_combined <- sqrt(((data$n_participants_exposed - 1)*data$sd_exposed^2 + (data$n_participants_unexposed - 1)*data$sd_unexposed^2 +
                            data$n_participants_exposed*(data$mean_exposed - data$mean_combined)^2 + data$n_participants_unexposed*(data$mean_unexposed - data$mean_combined)^2) / (data$n_participants_exposed + data$n_participants_unexposed - 1))
data$mean_sd_exposed <- paste0(format.numbers(as.numeric(data$mean_exposed), 1), " (",format.numbers(as.numeric(data$sd_exposed), 2),")")
data$mean_sd_exposed[data$var_type%in%c("binary","categorical")] <- "-"
data$mean_sd_unexposed <- paste0(format.numbers(as.numeric(data$mean_unexposed), 1), " (",format.numbers(as.numeric(data$sd_unexposed), 2),")")
data$mean_sd_unexposed[data$var_type%in%c("binary","categorical")] <- "-"
data$mean_sd_combined <- paste0(format.numbers(as.numeric(data$mean_combined), 1), " (",format.numbers(as.numeric(data$sd_combined), 2),")")
data$mean_sd_combined[data$var_type%in%c("binary","categorical")] <- "-"

# Clean up redundant variable levels
data <- data[!grepl("^Not", data$var_level),]

# # Pvalue from categorical variables
# data_cat <- data.frame()
# for(var in var_name_data$var[!var_name_data$var_type%in%c("continuous","")]){
#   #var <- "cdc_division"
#   df <- data[data$var==var,]
#   if(nrow(df)>0){
#     mat <- matrix(c(df$n_participants_exposed, df$n_participants_unexposed), ncol=2, byrow=F)
#     df$p_value <- chisq.test(mat)$p.value
#     data_cat <- rbind(data_cat, df)
#   }
#   remove(df)
# }
# # Pvalue from continuous variables
# data_con <- data.frame()
# for(var in var_name_data$var[var_name_data$var_type=="continuous"]){
#   #var <- "age"
#   df <- data[data$var==var,]
#   if(nrow(df)>0){
#     cols_to_convert <- c("mean_exposed","sd_exposed","n_participants_exposed",
#                          "mean_unexposed","sd_unexposed","n_participants_unexposed")
#     df[ , cols_to_convert] <- lapply(df[ , cols_to_convert], as.numeric)
#     result <- tsum.test(
#       mean.x = df$mean_exposed, s.x = df$sd_exposed, n.x = df$n_participants_exposed,
#       mean.y = df$mean_unexposed, s.y = df$sd_unexposed, n.y = df$n_participants_unexposed,
#       alternative = "two.sided", var.equal = FALSE)
#     df$p_value <- result$p.value
#     data_con <- rbind(data_con, df)
#     remove(result)
#   }
#   remove(df)
# }
# # Collate
# data <- rbind(data_con, data_cat)

# Format pvalues
format_pval <- function(p) {
  if (is.na(p) || p == "") return("")
  if (grepl("^<", p)) return("<.001")
  p <- as.numeric(p)
  if (p < 0.001) return("<.001")
  if (p > 0.99)  return(">.99")
  out <- if (p < 0.01) sprintf("%.3f", p) else sprintf("%.2f", p)
  sub("^0", "", out)  # drop leading zero
}
data$p_value <- vapply(as.character(data$p_value), format_pval, character(1), USE.NAMES = FALSE)

# Add variable to double check counts
new_data <- data.frame()
for(var in var_name_data$var){
  #var <- "age"
  df <- data[data$var==var,]
  if(nrow(df)>0){
    df$total_n_exposed <- sum(df$n_participants_exposed)
    df$total_n_unexposed <- sum(df$n_participants_unexposed)
    new_data <- rbind(new_data, df)
    remove(df)
  }
}
data <- new_data
remove(new_data)

# Consolidate estimates
data$estimate_exposed <- data$mean_sd_exposed
data$estimate_exposed[data$var_type%in%c("binary","categorical")] <- data$n_pc_exposed[data$var_type%in%c("binary","categorical")]
data$estimate_unexposed <- data$mean_sd_unexposed
data$estimate_unexposed[data$var_type%in%c("binary","categorical")] <- data$n_pc_unexposed[data$var_type%in%c("binary","categorical")]
data$estimate_combined <- data$mean_sd_combined
data$estimate_combined[data$var_type%in%c("binary","categorical")] <- data$n_pc_combined[data$var_type%in%c("binary","categorical")]

# Order table
data$var <- ordered(data$var, levels=vars)
data <- data[with(data, order(data$var)),]
data$var <- NULL

# Clean up redundant variable name
new_data <- data.frame()
for(var_name in unique(data$var_name)){
  #var_name <- unique(data$var_name)[1]
  df <- data[data$var_name==var_name,]
  df$var_name <- c(df$var_name[1], rep("", nrow(df)-1))
  df$p_value <- c(df$p_value[1], rep("", nrow(df)-1))
  df$total_n_exposed <- c(df$total_n_exposed[1], rep("", nrow(df)-1))
  df$total_n_unexposed <- c(df$total_n_unexposed[1], rep("", nrow(df)-1))
  new_data <- rbind(new_data, df)
  remove(df)
}
data <- new_data
remove(new_data)

# Add Total
total_df <- data[data$var_name=="Age",]
total_df$var_name <- "Total"
total_df$estimate_combined <- total_df$n_pc_combined
total_df$estimate_exposed <- total_df$n_pc_exposed
total_df$estimate_unexposed <- total_df$n_pc_unexposed
total_df$p_value <- "-"
total_df$total_n_exposed <- ""
total_df$total_n_unexposed <- ""
data <- rbind(total_df, data)
remove(total_df)

# Make table more compact
data <- data[,c("var_name","var_level",
                "estimate_combined",  # "mean_sd_combined","n_pc_combined",
                "estimate_exposed",   # "mean_sd_exposed","n_pc_exposed",
                "estimate_unexposed", # "mean_sd_unexposed","n_pc_unexposed",
                "p_value","total_n_exposed","total_n_unexposed")]

# Format column names
names(data) <- c("Variable","Level",
                 "Combined, N (%) or mean (SD)",        # "Combined, Mean (SD)","Combined, N (%)",
                 "Metformin group, N (%) or mean (SD)", # "Metformin group, Mean (SD)","Metformin group, N (%)",
                 "Control group, N (%) or mean (SD)",   # "Control group, Mean (SD)","Control group, N (%)",
                 "P-value","Check N metformin","Check N controls")

# Save
writexl::write_xlsx(data, paste0(outputfolder,"/table_1_formatted.xlsx"))


# Main plots
all_data <- data.frame()
data <- readxl::read_excel(paste0(inputfolder,"/filled_2_results.xlsx"), sheet = "metforminVSsulfonylurea_w_mice", skip = 0) %>% as.data.frame() # main_analysis
cols <- names(data)[1:15]
data <- data[,cols]
all_data <- rbind(all_data, data)
data <- readxl::read_excel(paste0(inputfolder,"/filled_2_results.xlsx"), sheet = "sub_analysis_by_sulf_w_mice", skip = 0) %>% as.data.frame() # sub_analysis
data <- data[,cols]

all_data <- rbind(all_data, data)
# Generate estimate and confidence interval  
all_data$estimate_ci <- paste0(sprintf("%.2f",round(all_data[["exp(beta)"]],2)), 
                               " (", 
                               sprintf("%.2f",round(all_data[["lower 95%CI"]],2)), "-",
                               sprintf("%.2f",round(all_data[["upper 95%CI"]],2)), 
                               ")")
all_data$cox_adjustment_label <- harmonise_model_parameters(all_data$ps_model_parameters)
all_data$cox_adjustment_label[all_data$cox_adjustment_label=="all, including ps covariates"] <- "All propensity score covariates"
all_data$subgroup <- harmonise_subgroups(all_data$subgroup)
all_data$subgroup_level <- harmonise_subgroup_levels(all_data$subgroup_level)
bmi <- all_data$subgroup == "BMI"
all_data$subgroup_level[bmi] <- dplyr::recode(all_data$subgroup_level[bmi],
                                              "[25,27.5)" = "25 to &lt;27.5",
                                              "[27.5,30)" = "27.5 to &lt;30",
                                              "30+"       = "&ge;30")
all_data$p <- format.numbers(all_data$p)

for(analysis in unique(all_data$analysis)){
  for(imputed in unique(all_data$imputed)){
    #analysis <- "subgroup"; imputed <- "yes"
    d <- all_data[all_data$analysis==analysis & all_data$imputed==imputed,]
    if(nrow(d)>0){
      d <- d[!grepl("1 Year",d$subgroup_level),]
      
      if(analysis%in%c("subgroup","subgroupmice")){
        d <- d[!(d$subgroup == "BMI" & d$cox_adjustment_label == "Age + Sex + CDC Division"), ]
        new_d <- data.frame()
        for(subgroup in unique(d$subgroup)){
          d2 <- d[d$subgroup==subgroup,]
          #d2 <- d2[d2$cox_adjustment_label == subgroup_analysis_adjustment,]
          d2 <- d2[d2$cox_adjustment_label != "No adjustment",]
          new_d <- rbind(new_d, d2)
          remove(d2)
        }
        d <- new_d
        remove(new_d)
      }
      
      # Add variable to double check counts
      new_d <- data.frame()
      for(subgroup in unique(d$subgroup)){
        d2 <- d[d$subgroup==subgroup,]
        if(nrow(d2)>0){
          d2$total_n_events <- sum(d2$n_events[!duplicated(d2$subgroup_level)])
          d2$total_n_participants <- sum(d2$n_participants[!duplicated(d2$subgroup_level)])
          new_d <- rbind(new_d,d2)
          remove(d2)
        }
      }
      d <- new_d
      remove(new_d)
      
      n_events <- format(max(d$n_events), big.mark=",")
      n_participants <- format(max(d$n_participants), big.mark=",")
      
      d$estimate_ci[is.na(d$estimate)] <- ""
      d$n_events <- trimws(format(d$n_events, nsmall=0, big.mark=","))
      
      d$subgroup <- ifelse(duplicated(d$subgroup), "", d$subgroup)
      d$subgroup_level <- ifelse(duplicated(d$subgroup_level), "", d$subgroup_level)
      d$n_participants <- trimws(format(d$n_participants, nsmall=0, big.mark=","))
      d$n_events_participants <- paste0(d$n_events,"/",d$n_participants)
      d$total_n_events_participants <- paste0(d$total_n_events,"/",d$total_n_participants)
      d$n_events_participants[d$subgroup_level==""] <- ""
      d$total_n_events_participants[d$subgroup==""] <- ""
      
      if(analysis%in%c("main","mainmice")){
        x_ticks <- c(0.70,0.80,0.90,1)
        left_vars <- c("cox_adjustment_label")
        left_labels <- c("Cox model adjustment")
        left_widths <- 3
        height <- 100
        width <- 250
        title <- paste(n_events, "events /", n_participants, "participants")
      } else if(analysis%in%c("mainnonmet")){
        x_ticks <- c(1,1.20,1.40,1.60,1.80)
        left_vars <- c("cox_adjustment_label")
        left_labels <- c("Cox model adjustment")
        left_widths <- 3
        height <- 100
        width <- 250
        title <- paste(n_events, "events /", n_participants, "participants")
      } else if(analysis%in%c("subgroup","subgroupmice")){
        x_ticks <- c(0.50,0.75,1,1.30,1.80)
        left_vars <- c("subgroup","subgroup_level","n_events_participants") # cox_adjustment_label, "total_n_events_participants"
        left_labels <- c("Subgroup","Level","Events/N") # ,"Cox model adjustment", "Checks"
        left_widths <- c(2,1.6,2.5,2,8)
        height <- 150
        width <- 250
        title <- ""
      }
      d
      g <- generate_forest_plot(data = d,
                                x_var = "exp(beta)",
                                y_var = "cox_adjustment_label",
                                x_ticks = x_ticks,
                                left_vars = left_vars,
                                left_labels = left_labels,
                                left_widths = left_widths,
                                right_vars = c("estimate_ci"),
                                right_labels = c("HR (95%CI)"),
                                right_widths = c(2.5),
                                plot_width = 5,
                                title = "")
      
      ggsave(paste0(outputfolder,"/initial_",analysis,"_imputed",imputed,".pdf"), height = height, width = width, unit = "mm", # height = 220*2.3 
             device = cairo_pdf, onefile = TRUE, plot = g)  
    }
  }
}

# Table for all ICD codes
var_name_data <- readxl::read_excel(paste0(inputfolder, "/filled_0_mapping.xlsx")) %>%
  filter(!is.na(var)) %>%
  mutate(var_name = str_to_sentence(trimws(gsub("indicator of ", "", var_name))),
         var_name = gsub("Type-2", "Type 2", var_name)) %>%
  select(var, var_name)

codes <- readxl::read_excel(paste0(inputfolder, "/filled_3_codes.xlsx"), col_types = "list") %>%
  mutate(across(everything(), ~ vapply(.x, as.character, character(1))))

# Stop if ICD-9 codes were read from numbers (e.g. "291.10000000000002")
stopifnot(!any(grepl("\\.[0-9]{3,}", codes$icdcode[codes$code_type == "ICD-9"])))

etable1 <- codes %>%
  inner_join(var_name_data, by = "var") %>%
  arrange(var_name, desc(code_type), icdcode, code_name) %>%
  select(Variable = var_name, Phecode = shortname, `Coding system` = code_type,
         Code = icdcode, Description = code_name)

stopifnot(nrow(etable1) == nrow(codes))  # every code list has a label

writexl::write_xlsx(etable1, paste0(outputfolder, "/etable_1_codes.xlsx"))