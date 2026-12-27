cat("Initialising\n")

#library(openxlsx)
suppressMessages(library(data.table))
suppressMessages(library(tidyverse))
suppressMessages(library(gridExtra))
suppressMessages(library(RColorBrewer))
suppressMessages(library(cowplot))
suppressMessages(library(scales))
suppressMessages(library(pals))
suppressMessages(library(sf))
suppressMessages(library(BSDA))
suppressMessages(library(grid))
suppressMessages(library(ggtext))
options(scipen=9999)

homefolder <- "[suppressed]"
inputfolder <- paste0(homefolder,"/input")
outputfolder <- paste0(homefolder,"/output")


# Returns pretty numbers
format.numbers <- function(number, digits=2, scientific=T, integer.digits=11, correct.small.number=F){
  debug <- F
  lower_numberthreshold <- 1/10^(digits)
  if(debug) cat(number,digits,lower_numberthreshold,"\n")
  if(debug) cat(number,"\t")
  number <- as.numeric(number)
  if(length(number)>0){
    if(!is.na(number) & !is.null(number)){
      # If N smaller than 0.001 [for digits = 3], 0.0001 [for digits = 4] etc, then use scientific notation
      if(debug) cat(number, nchar(as.character(round(number))), "\n")
      if((abs(number)<lower_numberthreshold | nchar(as.character(round(number)))>integer.digits) & scientific ==T){
        if(number==0 & correct.small.number){
          paste0("<",trimws(sprintf(paste0("%",integer.digits,".",digits,"e"),as.numeric(.Machine$double.xmin))))
        } else{
          trimws(sprintf(paste0("%",integer.digits,".",digits,"e"),as.numeric(number)))
        }
      } else{
        # Otherwise, just show first [n=digits] numbers after point
        if(number==0 & correct.small.number){
          paste0("<",trimws(sprintf(paste0("%",integer.digits,".",digits,"f"),as.numeric(number))))
        }
        trimws(sprintf(paste0("%",integer.digits,".",digits,"f"),as.numeric(number)))
      }
    } else{
      as.character(number)
    }
  } else {
    as.character(number)
  }
}
format.numbers <- Vectorize(format.numbers)

# Get pretty 95%CI from raw regression estimates, handling binary outcomes as well
# Uses z-test by default. In the future, implement t-test.
# Requires format.numbers()
get95ci <- function(beta, se, digits=2, exp=F, alpha=0.05, test="z", scientific=F){
  z <- qnorm(1-alpha/2)
  ul=beta + z*se
  ll=beta - z*se
  if(exp){
    beta <- exp(beta)
    ul <- exp(ul)
    ll <- exp(ll)
  }
  beta_formatted <- format.numbers(beta, digits, scientific=scientific)
  ul_formatted <- format.numbers(ul, digits, scientific=scientific)
  ll_formatted <- format.numbers(ll, digits, scientific=scientific)
  
  remove(beta, ul, ll)
  
  return(paste0(beta_formatted," (",ll_formatted," to ",ul_formatted,")"))
  
}
get95ci <- Vectorize(get95ci)

# Harmonise model paramaters
harmonise_model_parameters <- function(string){
  #string <- all_data$ps_model_parameters[1:10]
  string <- strsplit(string, "\\+")
  string <- unlist(lapply(string, function(x) paste(trimws(x), collapse = "+")))
  string <- gsub(" \\+ |\\+ | \\+","\\+",string)
  string <- gsub("\\+"," \\+ ",string)
  string <- gsub("0|NA|none","No adjustment",string)
  string <- gsub("age","Age",string)
  string <- gsub("gender|Gender","Sex",string)
  string <- gsub("bmi","BMI",string)
  string <- gsub("$Age \\+ Sex","Meformin group \\+ Age \\+ Sex",string)
  string <- gsub("cdc_division|cdc_divison","CDC Division",string)
  return(string)
}


# Harmonise subgroups
harmonise_subgroups <- function(string){
  string <- tools::toTitleCase(string)
  string <- gsub("Gender","Sex",string)
  return(string)
}

# Harmonise subgroup levels
harmonise_subgroup_levels <- function(string){
  string <- gsub("&","and",string)
  # Complete HTML entities solution
  string <- gsub("<=", "&le;", string)  # Less than or equal to
  string <- gsub(">=", "&ge;", string)  # Greater than or equal to
  string <- gsub("<", "&lt;", string)  # Less than
  string <- gsub(">", "&gt;", string)  # Greater than
  string <- tools::toTitleCase(string)
  string <- gsub("bmi","BMI",string)
  return(string)
}

# Generate forest plots
generate_forest_plot <- function(data, 
                                 y_var, 
                                 x_var, 
                                 conf_low_var = "lower 95%CI", 
                                 conf_high_var = "upper 95%CI",
                                 left_vars = NULL,
                                 left_labels = NULL,
                                 right_vars = NULL,
                                 right_labels = NULL,
                                 left_widths = NULL,
                                 right_widths = NULL,
                                 plot_width = 5,
                                 left_hjust = 0,
                                 right_hjust = 0.5,
                                 x_ticks = NULL,
                                 x_label = "Hazard Ratio and 95% confidence intervals",
                                 title = "",
                                 plot_margin = 0.1,
                                 vline_intercept = 1,
                                 log_transform = TRUE,
                                 point_shape = 15,
                                 point_size = 2,
                                 arrow_tol = 0.02) {
  
  # Load required libraries
  require(ggplot2)
  require(ggtext)
  
  # Capture all arguments and their values
  args_list <- as.list(environment())
  # Print them
  print(args_list)
  
  df <- data
  
  # Default to y_var if no left/right variables specified
  if(is.null(left_vars)) {
    left_vars <- y_var
    left_labels <- ""
  }

  # Ensure left_vars and right_vars are character vectors
  if (!is.character(left_vars)) left_vars <- as.character(left_vars)
  if (!is.character(right_vars)) right_vars <- as.character(right_vars)
  
  # Ensure left_labels and right_labels are character vectors
  if (!is.character(left_labels)) left_labels <- as.character(left_labels)
  if (!is.character(right_labels)) right_labels <- as.character(right_labels)
  
  # Ensure that left_vars and left_labels have the same length
  if(length(left_vars)!=length(left_labels)){
    stop("Ensure that left_vars and left_labels have the same length")
  }
  
  # Ensure that right_vars and right_labels have the same length
  if(length(right_vars)!=length(right_labels)){
    stop("Ensure that right_vars and right_labels have the same length")
  }
  
  # Set default widths if not provided
  if (is.null(left_widths)) left_widths <- rep(4, length(left_vars))
  if (is.null(right_widths)) right_widths <- rep(3, length(right_vars))
  
  # Ensure vectors are same length as variables
  if (length(left_widths) != length(left_vars)) {
    left_widths <- rep(left_widths[1], length(left_vars))
  }
  if (length(right_widths) != length(right_vars)) {
    right_widths <- rep(right_widths[1], length(right_vars))
  }
  
  # Add header
  header_df <- df[1,]
  header_df[, !names(header_df) %in% c(left_vars, right_vars)] <- NA
  for(i in seq_along(right_vars)){
    header_df[[right_vars[i]]] <- paste0("<b>",right_labels[i])
  }
  for(i in seq_along(left_vars)){
    header_df[[left_vars[i]]] <- paste0("<b>",left_labels[i])
  }
  df <- rbind(header_df, df)
  print(df)
  # Ensure CI columns are NA for header row so no line/arrow is drawn
  df[[conf_low_var]][1]  <- NA
  df[[conf_high_var]][1] <- NA
  df[[x_var]][1]         <- NA
  
  # Generate x_ticks if not provided
  if (is.null(x_ticks)) {
    x_range <- range(c(df[[x_var]], df[[conf_low_var]], df[[conf_high_var]]), na.rm = TRUE)
    x_ticks <- pretty(x_range, n = 5)
  }
  
  # Create temporary row order variable to preserve exact input order
  df$tmp_row_order <- nrow(df):1  # Reverse order so first row appears at top
  
  # Determine decimal precision from x_ticks
  decimal_places <- max(sapply(x_ticks, function(x) {
    x_str <- as.character(x)
    if (grepl("\\.", x_str)) {
      nchar(sub("^.*\\.", "", x_str))
    } else {
      0
    }
  }))
  
  # Arrows only when a CI runs clearly past the axis (more than arrow_tol of the
  # axis width); limits just past the edge are drawn as plain lines
  to_scale <- if (log_transform) log else identity
  lim_lo <- min(x_ticks); lim_hi <- max(x_ticks)
  tol <- arrow_tol * diff(to_scale(range(x_ticks)))
  past_hi <- to_scale(df[[conf_high_var]]) - to_scale(lim_hi)
  past_lo <- to_scale(lim_lo) - to_scale(df[[conf_low_var]])
  df$arrow_right <- !is.na(past_hi) & past_hi > tol
  df$arrow_left  <- !is.na(past_lo) & past_lo > tol
  # Clamp only the lines that get an arrow
  df$ci_high_clamped <- ifelse(df$arrow_right, lim_hi, df[[conf_high_var]])
  df$ci_low_clamped  <- ifelse(df$arrow_left,  lim_lo, df[[conf_low_var]])
  
  log_range <- diff(log(range(x_ticks)))   # axis width in log units
  arrow_len <- 0.04 * log_range            # under the 5% default margin, so it stays inside the panel
  
  # Middle plot (forest plot with estimates and confidence intervals)
  p_mid <- ggplot(data = df, aes(y = tmp_row_order, x = .data[[x_var]])) +
    theme_classic() +
    geom_point(shape = point_shape, size = point_size) +
    geom_errorbarh(aes(xmin = ci_low_clamped, xmax = ci_high_clamped), height = 0) +
    geom_segment(
      data = df[!is.na(df$arrow_left) & df$arrow_left, ],
      aes(x = min(x_ticks), xend = exp(log(min(x_ticks)) - arrow_len),
          y = tmp_row_order, yend = tmp_row_order),
      arrow = arrow(length = unit(0.15, "cm"), type = "open"),
      inherit.aes = FALSE
    ) +
    geom_segment(
      data = df[!is.na(df$arrow_right) & df$arrow_right, ],
      aes(x = max(x_ticks), xend = exp(log(max(x_ticks)) + arrow_len),
          y = tmp_row_order, yend = tmp_row_order),
      arrow = arrow(length = unit(0.15, "cm"), type = "open"),
      inherit.aes = FALSE
    ) +
    geom_vline(xintercept = vline_intercept, linetype = "dashed") +
    {if (log_transform) {
      scale_x_continuous(breaks = x_ticks,
                         labels = sprintf(paste0("%.", decimal_places, "f"), x_ticks),
                         transform = "log")        # <-- no limits
    } else {
      scale_x_continuous(breaks = x_ticks,
                         labels = sprintf(paste0("%.", decimal_places, "f"), x_ticks))  # <-- no limits
    }} +
    coord_cartesian(xlim = range(x_ticks), clip = "off") +  # <-- xlim here, clip off
    scale_y_continuous(breaks = nrow(df):1, labels = df[[y_var]]) +
    labs(x = x_label, y = "") +
    theme(plot.margin = unit(c(plot_margin, plot_margin, plot_margin, plot_margin), "inches"),
          axis.text.y = element_blank(),
          axis.line.y = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.y = element_blank(),
          legend.position = "none")
  
  # Create left plots
  left_plots <- list()
  for (i in seq_along(left_vars)) {
    left_plots[[i]] <- ggplot(data = df, aes(y = tmp_row_order)) +
      theme_classic() +
      geom_richtext(aes(x = 0, label = .data[[left_vars[i]]]),
                    hjust = left_hjust, fill = NA, label.color = NA) +
      scale_y_continuous(breaks = nrow(df):1, labels = df[[y_var]]) +
      coord_cartesian(xlim = c(0, left_widths[i])) +
      theme(plot.margin = unit(c(plot_margin, plot_margin, plot_margin, plot_margin), "inches"),
            axis.text = element_blank(),
            axis.line = element_blank(),
            axis.title = element_blank(),
            axis.ticks = element_blank())
  }
  
  # Create right plots
  right_plots <- list()
  for (i in seq_along(right_vars)) {
    right_plots[[i]] <- ggplot(data = df, aes(y = tmp_row_order)) +
      theme_classic() +
      geom_richtext(aes(x = right_widths[i]/2, label = .data[[right_vars[i]]]),
                    hjust = right_hjust, fill = NA, label.color = NA) +
      scale_y_continuous(breaks = nrow(df):1, labels = df[[y_var]]) +
      coord_cartesian(xlim = c(0, right_widths[i])) +
      theme(plot.margin = unit(c(plot_margin, plot_margin, plot_margin, plot_margin), "inches"),
            axis.text = element_blank(),
            axis.line = element_blank(),
            axis.title = element_blank(),
            axis.ticks = element_blank())
  }
  
  g <- egg::ggarrange(plots = c(left_plots, list(p_mid), right_plots), nrow = 1, 
                      widths = c(left_widths, plot_width, right_widths),
                      top = textGrob(title, gp=gpar(fontsize=18,font=2)))
  
  return(as_grob(g))
}