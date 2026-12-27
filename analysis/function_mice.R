library(mice)
library(MatchIt)
library(survival)
library(dplyr)
library(lattice)  # diagnostic plots

## ── MICE ───────────────────────────────────────────────────────────────────
run_mice <- function(dat) {
  vars <- unique(c(OBSERVED[OBSERVED %in% names(dat)], names(IMPUTE)))
  ini  <- mice(dat[,vars], maxit=0, print=FALSE)
  mth  <- ini$method
  for (v in names(mth)) mth[v] <- ""
  for (v in names(IMPUTE)) if (v %in% names(mth)) mth[v] <- IMPUTE[[v]]
  pred <- make.predictorMatrix(dat[,vars])
  pred[, "svyrs"] <- 0                    # follow-up enters via na_hazard
  mice(dat[,vars], m=M, maxit=MAXIT, method=mth,
       predictorMatrix=pred, seed=SEED, printFlag=FALSE)
}

## Derive bmi from height/weight after imputation
derive_bmi <- function(d) {
  if (all(c("height_cm","weight_kg") %in% names(d)))
    d$bmi <- d$weight_kg / (d$height_cm/100)^2
  d
}

## ── TABLE 1 (side-by-side pre/post) ────────────────────────────────────────
## Shared helpers
fmt_c  <- function(x) sprintf("%.1f (%.1f)", mean(x,na.rm=T), sd(x,na.rm=T))

## fmt_n: show count and % for categorical cells; suppress counts < 10
fmt_n  <- function(n, tot) {
  if (n < 10) "<10 (—)" else sprintf("%d (%.1f%%)", n, 100*n/tot)
}

## pval_f: t-test p-value for continuous variables, chi-squared for categorical
## returns formatted string; "NA" on error (e.g. empty group)
pval_f <- function(x,g) if(is.numeric(x))
  tryCatch(sprintf("%.3f",t.test(x[g],x[!g])$p.value),error=function(e)"NA") else
    tryCatch(sprintf("%.3f",chisq.test(table(g,x),correct=FALSE)$p.value),error=function(e)"NA")

## smd_c: standardised mean difference for continuous variables
## = |mean(treated) - mean(control)| / pooled SD
smd_c  <- function(x,g) {
  d <- abs(mean(x[g],na.rm=T) - mean(x[!g],na.rm=T))
  s <- sqrt((var(x[g],na.rm=T) + var(x[!g],na.rm=T)) / 2)
  if (s==0) 0 else d/s
}

## smd_b: standardised mean difference for binary/categorical variables
## uses the first factor level as the reference category
smd_b  <- function(x,g) {
  p1 <- mean(x[g] ==levels(factor(x))[1], na.rm=T)
  p0 <- mean(x[!g]==levels(factor(x))[1], na.rm=T)
  dn <- sqrt((p1*(1-p1) + p0*(1-p0)) / 2)
  if (dn==0) 0 else abs(p1-p0)/dn
}

## Build one half-table (pre or post) — returns tidy data.frame
one_side <- function(dat, grp=TREAT, tag="pre") {
  g <- dat[[grp]]==1; n_t <- sum(g); n_c <- sum(!g)
  rows <- list()
  add  <- function(...) rows[[length(rows)+1]] <<- data.frame(..., stringsAsFactors=FALSE)
  add(variable="N", level="",
      overall=nrow(dat), treated=n_t, control=n_c, smd="", pvalue="")
  for (v in T1_CONT[T1_CONT %in% names(dat)]) {
    x <- dat[[v]]
    add(variable=v, level="mean(SD)", overall=fmt_c(x),
        treated=fmt_c(x[g]), control=fmt_c(x[!g]),
        smd=sprintf("%.3f",smd_c(x,g)), pvalue=pval_f(x,g))
  }
  for (v in T1_CAT[T1_CAT %in% names(dat)]) {
    x <- factor(dat[[v]]); lv <- levels(x)
    s <- sprintf("%.3f",smd_b(x,g)); p <- pval_f(x,g)
    for (i in seq_along(lv)) {
      nt <- sum(x[g] ==lv[i],na.rm=T); nc <- sum(x[!g]==lv[i],na.rm=T)
      na <- sum(x    ==lv[i],na.rm=T)
      add(variable=if(i==1)v else "", level=lv[i],
          overall=fmt_n(na,nrow(dat)), treated=fmt_n(nt,n_t), control=fmt_n(nc,n_c),
          smd=if(i==1)s else "", pvalue=if(i==1)p else "")
    }
  }
  out <- do.call(rbind, rows)
  names(out) <- c("variable","level",
                  paste0(tag,"_overall"), paste0(tag,"_treated"),
                  paste0(tag,"_control"), paste0(tag,"_smd"), paste0(tag,"_p"))
  out
}

## ── POST-PSM TABLE: pool estimates and p-values across M matched datasets ──

## Rubin's pooled p-value for a continuous balance test across M datasets
rubin_pval_cont_post <- function(v, dats, grp) {
  M   <- length(dats)
  ds  <- sapply(dats, function(d) {
    g <- d[[grp]]==1
    mean(d[[v]][g],na.rm=T) - mean(d[[v]][!g],na.rm=T)
  })
  ses <- sapply(dats, function(d) {
    g  <- d[[grp]]==1
    tt <- tryCatch(t.test(d[[v]][g],d[[v]][!g]), error=function(e) NULL)
    if (is.null(tt)) return(NA)
    diff(tt$conf.int)/2/qt(.975, tt$parameter)
  })
  d_bar <- mean(ds,na.rm=T); W_bar <- mean(ses^2,na.rm=T); B <- var(ds,na.rm=T)
  T_tot <- W_bar + (1+1/M)*B
  r <- (1+1/M)*B/W_bar; df <- (M-1)*(1+1/r)^2
  sprintf("%.3f", 2*pt(-abs(d_bar/sqrt(T_tot)), df))
}

## D2 pooled p-value for a categorical balance test across M datasets
d2_pval_cat_post <- function(v, dats, grp) {
  res <- lapply(dats, function(d) {
    tbl <- table(d[[grp]]==1, d[[v]])
    if (any(dim(tbl)<2)) return(list(stat=NA,df=NA))
    r <- tryCatch(chisq.test(tbl,correct=FALSE), error=function(e) NULL)
    if (is.null(r)) list(stat=NA,df=NA) else list(stat=r$statistic, df=r$parameter)
  })
  chi2_bar <- mean(sapply(res,`[[`,"stat"),na.rm=T)
  df_bar   <- round(mean(sapply(res,`[[`,"df"),na.rm=T))
  sprintf("%.3f", pchisq(chi2_bar, df=df_bar, lower.tail=FALSE))
}

## Build the post-PSM half-table, averaging all estimates across M datasets
one_side_post <- function(matched_list, grp=TREAT) {
  dats <- lapply(matched_list, derive_bmi)
  dat1 <- dats[[1]]                       # structure reference
  n_t  <- round(mean(sapply(dats, function(d) sum(d[[grp]]==1))))
  n_c  <- round(mean(sapply(dats, function(d) sum(d[[grp]]==0))))
  n_all<- round(mean(sapply(dats, nrow)))
  
  ## average mean(SD) across M for a continuous variable, by group
  avg_c <- function(v, g_val)
    sprintf("%.1f (%.1f)",
            mean(sapply(dats,function(d) mean(d[[v]][d[[grp]]==g_val],na.rm=T)),na.rm=T),
            mean(sapply(dats,function(d) sd(d[[v]][d[[grp]]==g_val],na.rm=T)),na.rm=T))
  avg_c_all <- function(v)
    sprintf("%.1f (%.1f)",
            mean(sapply(dats,function(d) mean(d[[v]],na.rm=T)),na.rm=T),
            mean(sapply(dats,function(d) sd(d[[v]],na.rm=T)),na.rm=T))
  
  ## average count for a categorical level, suppress if avg < 10
  avg_n <- function(v, lv, g_val, n_denom) {
    n <- mean(sapply(dats,function(d) sum(d[[v]][d[[grp]]==g_val]==lv,na.rm=T)),na.rm=T)
    if (n<10) "<10 (—)" else sprintf("%d (%.1f%%)", round(n), 100*n/n_denom)
  }
  avg_n_all <- function(v, lv, n_denom) {
    n <- mean(sapply(dats,function(d) sum(d[[v]]==lv,na.rm=T)),na.rm=T)
    if (n<10) "<10 (—)" else sprintf("%d (%.1f%%)", round(n), 100*n/n_denom)
  }
  
  ## average SMD across M
  avg_smd_c <- function(v) mean(sapply(dats,function(d){g<-d[[grp]]==1;smd_c(d[[v]],g)}),na.rm=T)
  avg_smd_b <- function(v) mean(sapply(dats,function(d){g<-d[[grp]]==1;smd_b(factor(d[[v]]),g)}),na.rm=T)
  
  rows <- list()
  add  <- function(...) rows[[length(rows)+1]] <<- data.frame(..., stringsAsFactors=FALSE)
  
  add(variable="N", level="", overall=n_all, treated=n_t, control=n_c, smd="", pvalue="")
  
  for (v in T1_CONT[T1_CONT %in% names(dat1)])
    add(variable=v, level="mean(SD)",
        overall=avg_c_all(v), treated=avg_c(v,1), control=avg_c(v,0),
        smd=sprintf("%.3f",avg_smd_c(v)), pvalue=rubin_pval_cont_post(v,dats,grp))
  
  for (v in T1_CAT[T1_CAT %in% names(dat1)]) {
    lv <- levels(factor(dat1[[v]]))
    s  <- sprintf("%.3f",avg_smd_b(v)); p <- d2_pval_cat_post(v,dats,grp)
    for (i in seq_along(lv))
      add(variable=if(i==1)v else "", level=lv[i],
          overall=avg_n_all(v,lv[i],n_all), treated=avg_n(v,lv[i],1,n_t),
          control=avg_n(v,lv[i],0,n_c),
          smd=if(i==1)s else "", pvalue=if(i==1)p else "")
  }
  out <- do.call(rbind, rows)
  names(out) <- c("variable","level","post_overall","post_treated",
                  "post_control","post_smd","post_p")
  out
}

## Merge pre (observed) and post (pooled across M) side-by-side
make_table1_sidebyside <- function(dat_pre, matched_list, grp=TREAT) {
  pre  <- one_side(dat_pre, grp, "pre")
  post <- one_side_post(matched_list, grp)
  
  ## Forward-fill blank variable names for unambiguous join key
  ffill <- function(x){last<-x[1];for(i in seq_along(x)){
    if(is.na(x[i])||x[i]=="")x[i]<-last else last<-x[i]};x}
  pre$vf  <- ffill(pre$variable)
  post$vf <- ffill(post$variable)
  
  m <- merge(pre, post[,!names(post) %in% "post_overall"],
             by.x=c("vf","level"), by.y=c("vf","level"), all.x=TRUE, sort=FALSE)
  m <- m[match(paste(pre$vf,pre$level), paste(m$vf,m$level)),]
  m$variable <- pre$variable   # restore blank-padded display labels
  m$vf       <- NULL
  
  m$delta_smd <- suppressWarnings(
    sprintf("%+.3f", as.numeric(m$post_smd) - as.numeric(m$pre_smd)))
  m$delta_smd[is.na(suppressWarnings(as.numeric(m$post_smd)))] <- ""
  m$balanced  <- ifelse(m$post_smd=="" | is.na(m$post_smd), "",
                        ifelse(abs(suppressWarnings(as.numeric(m$post_smd)))<0.10,"Yes","No"))
  
  cols <- c("variable","level",
            "pre_overall","pre_treated","pre_control","pre_smd","pre_p",
            "post_treated","post_control","post_smd","post_p","delta_smd","balanced")
  m[, cols[cols %in% names(m)]]
}

## ── PSM + COX (one imputed dataset, optional filter) ───────────────────────
psm_cox <- function(dat, ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL) {
  dat <- derive_bmi(dat)
  if (!is.null(filter_expr)) dat <- dat[eval(parse(text=filter_expr), dat),]
  if (nrow(dat)==0 || sum(dat[[MATCH]] %in% c(1,"Yes"))<2) return(NULL)
  pf  <- as.formula(paste(MATCH,"~",paste(ps_vars[ps_vars %in% names(dat)],collapse="+")))
  mo  <- tryCatch(matchit(pf,data=dat,method="nearest",ratio=RATIO,caliper=CALIPER),
                  error=function(e)NULL)
  if (is.null(mo)) return(NULL)
  md  <- match.data(mo)
  rhs <- if(is.null(adj)) TREAT else paste(c(TREAT,adj),collapse="+")
  cf  <- as.formula(paste0("Surv(",TIME,",",OUTCOME,")~",rhs))
  fit <- tryCatch(coxph(cf,data=md), error=function(e)NULL)
  if (is.null(fit)) return(NULL)
  b   <- coef(fit)[TREAT]; se <- sqrt(diag(vcov(fit)))[TREAT]
  list(beta=b, se=se, n_events=summary(fit)$nevent, n=nrow(md),
       ps_vars=paste(ps_vars[ps_vars %in% names(dat)],collapse="+"),
       matched=md)
}

## ── RUBIN POOLING (mice) ───────────────────────────────────────────────────
pool_rubin <- function(betas, ses) {
  pr <- mice::pool.scalar(Q=betas, U=ses^2)      # Rubin's rules
  Q  <- pr$qbar; se <- sqrt(pr$t); df <- pr$df
  lo <- Q - qt(.975,df)*se
  hi <- Q + qt(.975,df)*se
  list(beta=Q, se=se, lo=lo, hi=hi, p=2*pt(-abs(Q/se),df))
}

## ── SUPPRESS SMALL COUNTS ──────────────────────────────────────────────────
sup <- function(x, threshold=10) ifelse(is.numeric(x)&x<threshold,"<10",as.character(x))

## ── RUN ONE ANALYSIS (main or subgroup) ACROSS ALL IMPUTATIONS ─────────────
run_analysis_mice <- function(imp_list, analysis, subgroup="", subgroup_level="",
                         ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL) {
  res <- lapply(imp_list, function(d)
    psm_cox(d, ps_vars=ps_vars, adj=adj, filter_expr=filter_expr))
  res <- Filter(Negate(is.null), res)
  if (length(res)==0) return(NULL)
  betas <- sapply(res,"[[","beta"); ses <- sapply(res,"[[","se")
  matched_list_out <<- lapply(res,"[[","matched")  # expose for table1
  pr    <- pool_rubin(betas, ses)
  n_ev  <- round(mean(sapply(res,"[[","n_events")))
  n_pt  <- round(mean(sapply(res,"[[","n")))
  data.frame(
    analysis=analysis, subgroup=subgroup, subgroup_level=subgroup_level,
    imputed=TRUE, ps_model_parameters=res[[1]]$ps_vars, cox_adjustment=ifelse(is.null(adj),"none",paste(adj,collapse="+")),
    beta=round(pr$beta,4), se=round(pr$se,4),
    low_ci=round(pr$lo,4), high_ci=round(pr$hi,4), p=round(pr$p,4),
    n_events=sup(n_ev), n_participants=sup(n_pt),
    exp_beta=round(exp(pr$beta),4),
    lower_95ci=round(exp(pr$lo),4), upper_95ci=round(exp(pr$hi),4),
    stringsAsFactors=FALSE)
}


## ── CCA: single-dataset version (no pooling needed) ────────────────────────
run_analysis_cca <- function(dat_cca, analysis, subgroup="", subgroup_level="",
                             ps_vars=PS_VARS, adj=COX_ADJ, filter_expr=NULL) {
  res <- psm_cox(dat_cca, ps_vars=ps_vars, adj=adj, filter_expr=filter_expr)
  if (is.null(res)) return(NULL)
  b <- res$beta; se <- res$se
  lo <- b - qnorm(.975)*se; hi <- b + qnorm(.975)*se
  p  <- 2*pnorm(-abs(b/se))
  data.frame(
    analysis=analysis, subgroup=subgroup, subgroup_level=subgroup_level,
    imputed=FALSE, ps_model_parameters=res$ps_vars, cox_adjustment=ifelse(is.null(adj),"none",paste(adj,collapse="+")),
    beta=round(b,4), se=round(se,4),
    low_ci=round(lo,4), high_ci=round(hi,4), p=round(p,4),
    n_events=sup(res$n_events), n_participants=sup(res$n),
    exp_beta=round(exp(b),4),
    lower_95ci=round(exp(lo),4), upper_95ci=round(exp(hi),4),
    stringsAsFactors=FALSE)
}

## ── DIAGNOSTIC PLOTS (mirrors 3_diagnostic_plots.R from zip) ───────────────
save_diag_plots <- function(imp, out_dir=OUT_DIR) {
  imp_vars <- names(imp$method[imp$method != ""])
  pdf(file.path(out_dir,"mice_convergence.pdf"), width=10, height=7)
  print(plot(imp, main="MICE convergence — mean and SD per iteration"))
  graphics.off()
  pdf(file.path(out_dir,"mice_plausibility.pdf"), width=10, height=5)
  for (v in imp_vars)
    tryCatch(print(stripplot(imp, as.formula(paste0(v,"~.imp")), pch=20, cex=1.2,
                             main=paste0("Plausibility: ",v," (blue=observed, red=imputed)"))),
             error=function(e) NULL)
  graphics.off()
  cat(sprintf(" -> %s/mice_convergence.pdf
 -> %s/mice_plausibility.pdf
",
              out_dir, out_dir))
}
