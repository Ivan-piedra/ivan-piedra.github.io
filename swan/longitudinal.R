# SWAN | Longitudinal modeling · Shiyu Guo · individual coursework, UCLA M236
# Code adapted from my final R Markdown analysis. Read README.md before use.
# Run locally with authorized ICPSR files. Results can contain sensitive information.
project_dir <- Sys.getenv("SWAN_ROOT")
if (!nzchar(project_dir)) stop("Set SWAN_ROOT to the folder containing data/raw and data/extracted.")
project_dir <- normalizePath(project_dir, mustWork = TRUE)

# Setup
library(nlme)
library(ggplot2)
show_table <- function(x, digits = 3) invisible(x)
output_dir <- Sys.getenv("SWAN_OUTPUT_DIR", file.path(project_dir,"local-results"))
dir.create(output_dir, recursive=TRUE, showWarnings=FALSE)
write_table <- function(x,name) write.csv(x,file.path(output_dir,paste0(name,'.csv')),row.names=FALSE)
save_plot <- function(p,name,width=9,height=5) {
  ggsave(file.path(output_dir,paste0(name,'.png')),p,width=width,height=height,dpi=180)
  p
}

# Data paths
# check SWAN data
raw_dir <- file.path(project_dir, 'data/raw')
extract_dir <- file.path(project_dir, 'data/extracted')
processed_dir <- file.path(project_dir, 'data/processed')
manifest <- data.frame(visit=c(0,1,3,4,5,6,7), study=c(28762,29221,29701,30142,30501,31181,31901))
numcode <- function(x) {if(is.factor(x)) as.numeric(sub('^\\(([-0-9.]+)\\).*$', '\\1', as.character(x))) else as.numeric(x)}
getv <- function(d,n) if(n %in% names(d)) d[[n]] else rep(NA_real_,nrow(d))
quant <- function(x) {x<-x[is.finite(x)];if(!length(x))return(rep(NA_real_,5));unname(quantile(x,c(0,.25,.5,.75,1)))}

show_table(manifest)

# Read data
raw <- list(); dictionary <- list(); long <- list()
for (j in seq_len(nrow(manifest))) {
 sid<-manifest$study[j]; v<-manifest$visit[j]
 zip<-list.files(raw_dir,pattern=paste0('^ICPSR_',sid,'-.*[.]zip$'),full.names=TRUE)
 if (length(zip) != 1L) stop('Expected one release archive for ICPSR ',sid)
 f<-list.files(file.path(extract_dir,paste0('ICPSR_',sid)),pattern='[.]rda$',recursive=TRUE,full.names=TRUE)
 stopifnot(length(f)==1)
 e<-new.env();objects<-load(f,e);d<-e[[objects[1]]]
 stopifnot(is.data.frame(d),!anyNA(d$SWANID),!anyDuplicated(d$SWANID))
 raw[[as.character(v)]]<-d
 labs<-attr(d,'variable.labels')
 dictionary[[j]]<-data.frame(visit=v,variable=names(d),label=labs,missing=sapply(d,function(x)sum(is.na(x))),records=nrow(d))
}
show_table(data.frame(visit = names(raw), records = sapply(raw, nrow)))

# Outcome and medication
long <- list()
for (j in seq_len(nrow(manifest))) {
 v <- manifest$visit[j]
 d <- raw[[as.character(v)]]
 g<-getv(d,paste0('GLUCRES',v)); i<-getv(d,paste0('INSURES',v))
 stopifnot(is.numeric(g),is.numeric(i), all(is.na(g) | g > 0), all(is.na(i) | i > 0))
 # medication use since the last visit
 if(v==0) {med<-numcode(d$INSULIN0)} else {
 m1<-numcode(getv(d,paste0('INSULN1',v)));m2<-numcode(getv(d,paste0('INSULN2',v)))
 med<-ifelse(m1==2 | (!is.na(m2)&m2==2),2,ifelse(m1==1,1,NA))
 }
 z<-data.frame(id=d$SWANID,visit=v,glucose_mg_dl=g,insulin_uIU_ml=i,
 lab_day=numcode(getv(d,paste0('CVRDAY',v))), interview_day=numcode(getv(d,paste0('INTDAY',v))),
 eat_drink_code=numcode(getv(d,paste0('EATDRIN',v))),glucose_medication_code=med,
 interval_diabetes_code=numcode(getv(d,paste0('DIABETE',v))))
 # calculate HOMA-IR
 z$valid_pair<-is.finite(g)&is.finite(i)&g>0&i>0
 z$homa1_ir<-ifelse(z$valid_pair,g*i/405,NA_real_)
 z$log_homa1_ir<-log(z$homa1_ir)
 long[[j]]<-z
}
audit_long<-do.call(rbind,long)

show_table(data.frame(records = nrow(audit_long), valid_pairs = sum(audit_long$valid_pair)))

# Baseline and time
b<-raw[['0']]
# never-smokers skip the current-smoking question
ever<-numcode(b$SMOKERE0);now<-numcode(b$SMOKENO0)
smoking<-ifelse(ever==1,'Never',ifelse(ever==2&now==1,'Former',ifelse(ever==2&now==2,'Current',NA)))
base<-data.frame(id=b$SWANID,bmi0=b$BMI0,age0=b$AGE0,race=b$RACE,
 menopause0=b$STATUS0,smoking0=factor(smoking),sports0=b$SPORTS0,
 baseline_lab_day=b$CVRDAY0,baseline_medication=numcode(b$INSULIN0))
# add baseline variables
audit_long<-merge(audit_long,base,by='id',all.x=TRUE,sort=FALSE)
audit_long<-audit_long[order(audit_long$id,audit_long$visit),]
audit_long$years_since_baseline_lab<-(audit_long$lab_day-audit_long$baseline_lab_day)/365.25
stopifnot(!anyDuplicated(audit_long[c('id','visit')]))

show_table(data.frame(subjects = nrow(base), records = nrow(audit_long)))

# Sample rules
x <- audit_long
covars <- c('bmi0','age0','race','smoking0','menopause0')
base_ok <- complete.cases(base[covars]) & base$baseline_medication %in% 1
baseline_ids <- base$id[base_ok]
valid <- x$valid_pair & is.finite(x$years_since_baseline_lab) & x$years_since_baseline_lab>=0
usable <- x[valid & x$id %in% baseline_ids, ]
complete_ids <- names(which(table(usable$id)==nrow(manifest)))
cp <- x[x$id %in% complete_ids, ]
yes_ids <- unique(cp$id[cp$glucose_medication_code %in% 2])
unknown_ids <- unique(cp$id[is.na(cp$glucose_medication_code)])
main_ids <- names(which(tapply(cp$glucose_medication_code %in% 1,cp$id,all)))
no_yes_ids <- setdiff(complete_ids,yes_ids)
rule_comparison <- data.frame(
  Rule=c('Complete outcomes and baseline eligibility','Exclude any reported use; retain unknown',
         'Require No at all seven selected visits (approved)'),
  Women=c(length(complete_ids),length(no_yes_ids),length(main_ids)))
show_table(rule_comparison,0)
write_table(rule_comparison,'medication_rule_comparison')
# A visit removed for medication cannot remain in a seven-visit profile.
visit_filtered <- cp[cp$glucose_medication_code %in% 1, ]
visit_filtered_ids <- names(which(table(visit_filtered$id)==7L))
stopifnot(setequal(main_ids,visit_filtered_ids))
flow <- data.frame(
  Step=c('Original baseline cohort','Baseline medication reported No',
         'Also complete baseline covariates','Also seven valid outcomes and times',
         'Also no reported use at selected visits','Also no unknown medication records'),
  Women=c(nrow(base),sum(base$baseline_medication %in% 1),length(baseline_ids),
          length(complete_ids),length(no_yes_ids),length(main_ids)))
flow$Excluded_at_step <- c(NA,-diff(flow$Women))
show_table(flow,0)
write_table(flow,'cohort_flow')

# Analysis data
z <- droplevels(x[x$id %in% main_ids, ])
z <- z[order(z$id,z$visit), ]; rownames(z)<-NULL
z$id_factor <- factor(z$id)
z$time <- z$years_since_baseline_lab
z$bmi5 <- (z$bmi0-25)/5
z$age5 <- (z$age0-45)/5
z$visit_factor <- factor(z$visit,levels=manifest$visit)
z$visit_index <- match(z$visit,manifest$visit)
z$race <- relevel(factor(sub('^\\([0-9]+\\) ', '',z$race)), 'Caucasian/White Non-Hispanic')
z$smoking0 <- relevel(z$smoking0,'Never')
z$menopause0 <- relevel(factor(sub('^\\([0-9]+\\) ', '',z$menopause0)), 'Pre-menopausal')
z$hinge3 <- pmax(z$time-3,0)
z$hinge5 <- pmax(z$time-5,0)
z$bmi_group <- cut(z$bmi0,c(-Inf,18.5,25,30,Inf),right=FALSE,
                   labels=c('<18.5','18.5 to <25','25 to <30','30 or higher'))
stopifnot(nrow(z)==6440L,length(unique(z$id))==920L,
          all(table(z$id)==7L),!anyNA(z[covars]),
          !anyDuplicated(z[c('id','visit')]),all(z$glucose_medication_code==1),
          all(vapply(split(z$time,z$id),function(t)all(diff(t)>0),logical(1))))
base_analysis <- z[z$visit==0, ]
show_table(data.frame(Women=nrow(base_analysis),Observations=nrow(z),Visits=7),0)

# Baseline comparison
base$selection <- ifelse(base$id %in% main_ids,'Included','Excluded')
continuous_summary <- do.call(rbind,lapply(c('bmi0','age0'),function(v) {
  do.call(rbind,lapply(c('Included','Excluded'),function(g) {
    y<-base[base$selection==g,v]
    data.frame(Variable=if(v=='bmi0')'Baseline BMI (kg/m2)' else 'Baseline age (years)',
               Group=g,N=sum(!is.na(y)),Missing=sum(is.na(y)),
               Mean=mean(y,na.rm=TRUE),SD=sd(y,na.rm=TRUE))
  }))
}))
categorical_summary <- do.call(rbind,lapply(c('race','smoking0','menopause0'),function(v) {
  do.call(rbind,lapply(c('Included','Excluded'),function(g) {
    y<-as.character(base[base$selection==g,v]);y[is.na(y)]<-'Missing'
    tt<-table(y)
    data.frame(Variable=v,Group=g,Category=names(tt),N=as.integer(tt),Percent=100*as.integer(tt)/length(y))
  }))
}))
show_table(continuous_summary,2);show_table(categorical_summary,1)
write_table(continuous_summary,'baseline_continuous');write_table(categorical_summary,'baseline_categorical')

# Empirical means
summarize_visit <- function(d) {
  n<-nrow(d);m<-mean(d$log_homa1_ir);se<-sd(d$log_homa1_ir)/sqrt(n)
  data.frame(N=n,Time=median(d$time),Mean=m,SD=sd(d$log_homa1_ir),
             Lower=m-qt(.975,n-1)*se,Upper=m+qt(.975,n-1)*se,
             Mean_original=mean(d$homa1_ir))
}
visit_means <- do.call(rbind,lapply(manifest$visit,function(v)
  data.frame(Visit=v,summarize_visit(z[z$visit==v, ]))))
show_table(visit_means)
write_table(visit_means,'empirical_means')

# Mean plot
p_mean <- ggplot(visit_means,aes(Time,Mean))+geom_line(color='#245A81')+
  geom_point()+geom_errorbar(aes(ymin=Lower,ymax=Upper),width=.1)+theme_bw()+
  labs(x='Actual years since baseline (visit median)',y='Mean natural log HOMA1-IR')
save_plot(p_mean,'empirical_means')

# Profile plot
set.seed(236)
profile_ids <- sample(sort(unique(z$id)),300)
profile_data <- z[z$id %in% profile_ids, ]
p_profile <- ggplot(profile_data,aes(time,log_homa1_ir,group=id))+
  geom_line(linewidth=.25,alpha=.13,color='#245A81')+theme_bw()+
  labs(x='Actual years since baseline laboratory assessment',y='Natural log HOMA1-IR')
save_plot(p_profile,'observed_profiles')

# Grouped profiles
grouped_profile <- function(variable,label) {
  counts<-table(base_analysis[[variable]])
  set.seed(236)
  selected<-unlist(lapply(split(base_analysis$id,base_analysis[[variable]]),function(ids)
    sample(ids,min(length(ids),max(2,round(300*length(ids)/nrow(base_analysis)))))))
  d<-z[z$id %in% selected, ];d$Group<-as.character(d[[variable]])
  means<-do.call(rbind,lapply(names(counts),function(g) do.call(rbind,lapply(manifest$visit,function(v)
    data.frame(Group=g,Visit=v,summarize_visit(z[z[[variable]]==g & z$visit==v, ]))))))
  labs<-setNames(paste0(names(counts),' (n=',as.integer(counts),')'),names(counts))
  p<-ggplot(d,aes(time,log_homa1_ir,group=id))+geom_line(alpha=.15,linewidth=.25,color='#245A81')+
    geom_line(data=means,aes(Time,Mean,group=Group),inherit.aes=FALSE,color='#A44324',linewidth=.8)+
    geom_point(data=means,aes(Time,Mean),inherit.aes=FALSE,color='#A44324',size=1.4)+
    facet_wrap(~Group,labeller=as_labeller(labs),ncol=2)+theme_bw()+
    labs(title=label,x='Actual years since baseline',y='Natural log HOMA1-IR')
  save_plot(p,paste0('profiles_',variable),height=6)
}
grouped_profile('race','Baseline race/ethnicity')
grouped_profile('smoking0','Baseline smoking')
grouped_profile('menopause0','Baseline menopausal status')

# Bmi means
bmi_means<-do.call(rbind,lapply(levels(z$bmi_group),function(g) do.call(rbind,lapply(manifest$visit,function(v)
  data.frame(Group=g,Visit=v,summarize_visit(z[z$bmi_group==g & z$visit==v, ]))))))
p_bmi<-ggplot(bmi_means,aes(Time,Mean,color=Group,group=Group))+geom_line()+geom_point()+
 geom_errorbar(aes(ymin=Lower,ymax=Upper),width=.08)+theme_bw()+
 labs(x='Actual years since baseline (group visit median)',y='Mean natural log HOMA1-IR',color='Baseline BMI')+
 theme(legend.position='bottom')
save_plot(p_bmi,'bmi_empirical_means');write_table(bmi_means,'bmi_empirical_means')

# Crude correlation
wide <- reshape(z[c('id','visit','log_homa1_ir')],idvar='id',timevar='visit',direction='wide')
ycols<-paste0('log_homa1_ir.',manifest$visit)
crude_cor <- cor(wide[ycols]);dimnames(crude_cor)<-list(paste0('Visit ',manifest$visit),paste0('Visit ',manifest$visit))
show_table(data.frame(Visit=rownames(crude_cor),round(crude_cor,3),check.names=FALSE))
write_table(data.frame(Visit=rownames(crude_cor),crude_cor,check.names=FALSE),'crude_correlation')

# Time models
ctrl <- lmeControl(opt='optim',msMaxIter=500,niterEM=50)
fit_ri <- function(f) lme(f,random=~1|id_factor,data=z,method='ML',na.action=na.fail,control=ctrl)
time_formulas <- list(
 Linear=log_homa1_ir~time*bmi5,
 Quadratic=log_homa1_ir~(time+I(time^2))*bmi5,
 Bent3=log_homa1_ir~(time+hinge3)*bmi5,
 Bent35=log_homa1_ir~(time+hinge3+hinge5)*bmi5,
 CubicSpline3=log_homa1_ir~(time+I(time^2)+I(time^3)+I(hinge3^3))*bmi5,
 CubicSpline35=log_homa1_ir~(time+I(time^2)+I(time^3)+I(hinge3^3)+I(hinge5^3))*bmi5,
 VisitBenchmark=log_homa1_ir~visit_factor*bmi5)
time_fits <- lapply(time_formulas,fit_ri)
model_row <- function(m,name) data.frame(Model=name,N=nobs(m),Parameters=attr(logLik(m),'df'),
                                        Log_likelihood=as.numeric(logLik(m)),AIC=AIC(m),BIC=BIC(m))
time_table<-do.call(rbind,Map(model_row,time_fits,names(time_fits)))
show_table(time_table);write_table(time_table,'time_comparison')
lrt <- function(small,large,label) {
  stopifnot(nobs(small)==nobs(large),small$method==large$method)
  k<-attr(logLik(large),'df')-attr(logLik(small),'df')
  statistic<-2*as.numeric(logLik(large)-logLik(small))
  stopifnot(k>0,statistic > -1e-5)
  data.frame(Comparison=label,DF=k,LR=max(0,statistic),P=pchisq(max(0,statistic),k,lower.tail=FALSE))
}
time_tests<-rbind(lrt(time_fits$Linear,time_fits$Quadratic,'Linear vs quadratic'),
 lrt(time_fits$Linear,time_fits$Bent3,'Linear vs bent line at 3 years'),
 lrt(time_fits$Bent3,time_fits$Bent35,'One vs two bent-line knots'),
 lrt(time_fits$Quadratic,time_fits$CubicSpline3,'Quadratic vs cubic spline at 3 years'),
 lrt(time_fits$CubicSpline3,time_fits$CubicSpline35,'One vs two cubic-spline knots'))
show_table(time_tests,5);write_table(time_tests,'time_lrt')
core_fit<-time_fits$Bent3

# Categorical selection
main_full <- fit_ri(update(formula(core_fit),.~.+race+smoking0+menopause0))
main_drop <- do.call(rbind,lapply(c('race','smoking0','menopause0'),function(v)
  lrt(update(main_full,as.formula(paste('.~.-',v))),main_full,paste('Remove',v))))
show_table(main_drop,5)
# Smoking is removed first; menopause is rechecked afterward.
main_reduced <- update(main_full,.~.-smoking0)
main_recheck <- lrt(update(main_reduced,.~.-menopause0),main_reduced,'Recheck menopause after smoking removal')
race_interaction <- update(main_reduced,.~.+(time+hinge3):race)
smoking_main <- update(race_interaction,.~.+smoking0)
mean_fit <- update(smoking_main,.~.+(time+hinge3):smoking0)
selection_tests <- rbind(main_drop,main_recheck,
 lrt(main_reduced,race_interaction,'Add race-time interactions'),
 lrt(smoking_main,mean_fit,'Add smoking-time interactions'),
 lrt(race_interaction,mean_fit,'Add smoking main and interaction block'),
 lrt(update(mean_fit,.~.-time:race-hinge3:race),mean_fit,'Recheck race-time interactions'),
 lrt(update(mean_fit,.~.-menopause0),mean_fit,'Recheck menopause main effect'))
show_table(selection_tests,5);write_table(selection_tests,'fixed_effect_selection')
selection_fits<-list(Core=core_fit,All_main=main_full,Without_smoking=main_reduced,
                    Race_interaction=race_interaction,Smoking_main=smoking_main,Selected_mean=mean_fit)
selection_table<-do.call(rbind,Map(model_row,selection_fits,names(selection_fits)))
show_table(selection_table);write_table(selection_table,'fixed_effect_model_comparison')
mean_formula<-formula(mean_fit)
stopifnot(qr(model.matrix(mean_formula,z))$rank==ncol(model.matrix(mean_formula,z)))

# Covariance functions
fit_cov<-function(name,f,method='REML',data=z) {
 args<-list(model=f,data=data,method=method,na.action=na.fail,control=glsControl(msMaxIter=500))
 if(name=='IND')return(do.call(gls,args))
 if(name=='INDH')args$weights<-varIdent(form=~1|visit_factor)
 if(name=='CS')args$correlation<-corCompSymm(form=~1|id_factor)
 if(name=='CSH'){args$correlation<-corCompSymm(form=~1|id_factor);args$weights<-varIdent(form=~1|visit_factor)}
 if(name %in% c('AR1','ARH','ARMA','ARMAH')) {
 args$correlation<-if(name %in% c('AR1','ARH')) corAR1(.5,form=~visit|id_factor) else corARMA(value=c(.7,.1),form=~visit|id_factor,p=1,q=1)
 if(name %in% c('ARH','ARMAH'))args$weights<-varIdent(form=~1|visit_factor)
 }
 if(name %in% c('UN','UNC')){args$correlation<-corSymm(form=~visit_index|id_factor);if(name=='UN')args$weights<-varIdent(form=~1|visit_factor)}
 if(name %in% c('CAR1','CAR1H')){args$correlation<-corCAR1(.5,form=~time|id_factor);if(name=='CAR1H')args$weights<-varIdent(form=~1|visit_factor)}
 if(name %in% c('RI','RI_CAR1','RIAS','RIAS_CAR1','RIAS_CAR1H')){
 args$model<-NULL;args$fixed<-f;args$control<-ctrl
 args$random<-if(name %in% c('RI','RI_CAR1')) ~1|id_factor else ~time|id_factor
 if(grepl('CAR1',name))args$correlation<-corCAR1(.3,form=~time|id_factor)
 if(name=='RIAS_CAR1H')args$weights<-varIdent(form=~1|visit_factor)
 return(do.call(lme,args))
 }
 do.call(gls,args)
}

# Covariance candidates
covariance_names <- c('IND','INDH','CS','CSH','AR1','ARH','ARMA','ARMAH','UNC','UN',
                      'CAR1','CAR1H','RI_CAR1','RIAS','RIAS_CAR1','RIAS_CAR1H')
fit_safely <- function(name,f) {
  warnings<-character()
  fit<-tryCatch(withCallingHandlers(fit_cov(name,f),warning=function(w) {
    warnings<<-c(warnings,conditionMessage(w));invokeRestart('muffleWarning')
  }),error=function(e)structure(list(message=conditionMessage(e)),class='fit_error'))
  list(fit=fit,warnings=unique(warnings))
}
covariance_runs <- setNames(lapply(covariance_names,fit_safely,f=mean_formula),covariance_names)
covariance_fits <- lapply(covariance_runs,`[[`,'fit')
covariance_comparison <- function(runs) {
  fits<-lapply(runs,`[[`,'fit');un<-fits$UN
  nested<-c('IND','INDH','CS','CSH','AR1','ARH','ARMA','ARMAH','UNC')
  do.call(rbind,lapply(names(fits),function(nm) {
    m<-fits[[nm]]
    if(inherits(m,'fit_error')) return(data.frame(Model=nm,N=NA,Parameters=NA,
      Log_likelihood=NA,AIC=NA,BIC=NA,LR_vs_UN=NA,DF_vs_UN=NA,P_vs_UN=NA,
      LRT_status='Fit failed',Warnings=m$message))
    r<-model_row(m,nm);r$LR_vs_UN<-r$DF_vs_UN<-r$P_vs_UN<-NA_real_
    r$LRT_status<-if(nm=='UN')'Reference' else 'Not nested: subject-specific actual times'
    if(nm %in% nested && !inherits(un,'fit_error')) {
      test<-lrt(m,un,paste(nm,'vs UN'))
      r$LR_vs_UN<-test$LR;r$DF_vs_UN<-test$DF;r$P_vs_UN<-test$P
      r$LRT_status<-'Visit-indexed covariance nested in UN'
    }
    r$Warnings<-paste(runs[[nm]]$warnings,collapse='; ')
    r
  }))
}
covariance_table<-covariance_comparison(covariance_runs)
show_table(covariance_table,4);write_table(covariance_table,'covariance_comparison')

# Age and fixed recheck
selected_ml <- update(covariance_fits$RIAS,method='ML')
age_fit <- update(selected_ml,.~.+age5)
age_test <- lrt(selected_ml,age_fit,'Add baseline age per 5 years')
show_table(age_test,5);write_table(age_test,'baseline_age_test')
# Age is not retained by the prespecified grouped-test rule.
fixed_recheck<-rbind(
 lrt(update(selected_ml,.~.-time:race-hinge3:race),selected_ml,'Race-time block under RIAS'),
 lrt(update(selected_ml,.~.-time:smoking0-hinge3:smoking0),selected_ml,'Smoking-time block under RIAS'),
 lrt(update(selected_ml,.~.-menopause0),selected_ml,'Menopause under RIAS'))
show_table(fixed_recheck,5);write_table(fixed_recheck,'fixed_effect_recheck')

# First residual check
initial_fit<-update(selected_ml,method='REML')
diag_initial<-z;diag_initial$residual<-as.numeric(resid(initial_fit,type='response',level=1))
residual_means<-function(d) do.call(rbind,lapply(manifest$visit,function(v) {
 a<-d[d$visit==v, ];data.frame(Visit=v,Time=median(a$time),Mean=mean(a$residual),SD=sd(a$residual))
}))
initial_residual_means<-residual_means(diag_initial)
p_initial<-ggplot(diag_initial[diag_initial$id %in% profile_ids, ],aes(time,residual,group=id))+
 geom_line(alpha=.13,linewidth=.25,color='#245A81')+geom_hline(yintercept=0,linetype=2)+
 geom_line(data=initial_residual_means,aes(Time,Mean,group=1),inherit.aes=FALSE,color='#A44324',linewidth=.8)+
 theme_bw()+labs(x='Actual years since baseline',y='Conditional response residual')
save_plot(p_initial,'initial_residual_profiles')
show_table(initial_residual_means)

# Refine common time
refined_ml <- update(selected_ml,.~.+I(time^2)+I(time^3)+I(hinge3^3)+I(hinge5^3))
refinement_test<-lrt(selected_ml,refined_ml,'Add shared cubic-spline curvature')
show_table(refinement_test,5)
show_table(rbind(model_row(selected_ml,'Original bent line'),model_row(refined_ml,'Shared curvature refinement')))
write_table(refinement_test,'time_refinement_test')
final_formula<-formula(refined_ml)
final_runs<-setNames(lapply(covariance_names,fit_safely,f=final_formula),covariance_names)
final_covariance_table<-covariance_comparison(final_runs)
show_table(final_covariance_table,4);write_table(final_covariance_table,'final_covariance_recheck')
final_fits<-lapply(final_runs,`[[`,'fit')

# Final model
final_fit <- final_fits$RIAS_CAR1
stopifnot(inherits(final_fit,'lme'),!is.character(final_fit$apVar))
final_ml <- update(final_fit,method='ML')
final_checks<-rbind(
 lrt(final_ml,update(final_ml,.~.+age5),'Final baseline age check'),
 lrt(update(final_ml,.~.-time:race-hinge3:race),final_ml,'Final race-time block'),
 lrt(update(final_ml,.~.-time:smoking0-hinge3:smoking0),final_ml,'Final smoking-time block'),
 lrt(update(final_ml,.~.-menopause0),final_ml,'Final menopause main effect'),
 lrt(update(final_ml,.~.-time:bmi5-hinge3:bmi5),final_ml,'Overall longitudinal BMI association'))
show_table(final_checks,5);write_table(final_checks,'final_block_tests')
# Confirm the optimum with a second optimizer.
optimizer_check<-update(final_fit,control=lmeControl(opt='nlminb',msMaxIter=500,niterEM=50))
optimizer_difference<-abs(as.numeric(logLik(final_fit)-logLik(optimizer_check)))
stopifnot(optimizer_difference<.01)
show_table(data.frame(Check='Absolute log-likelihood difference between optimizers',Value=optimizer_difference),7)

# Final estimates
coefs<-as.data.frame(summary(final_fit)$tTable)
coefs$Term<-rownames(coefs);rownames(coefs)<-NULL
coefs$Lower<-coefs$Value-qt(.975,coefs$DF)*coefs$Std.Error
coefs$Upper<-coefs$Value+qt(.975,coefs$DF)*coefs$Std.Error
show_table(coefs[c('Term','Value','Std.Error','DF','Lower','Upper','p-value')],5)
write_table(coefs,'final_coefficients')
VarCorr(final_fit)
cor_parameter<-coef(final_fit$modelStruct$corStruct,unconstrained=FALSE)
show_table(data.frame(Parameter='Residual CAR correlation over one year',Estimate=as.numeric(cor_parameter)))

# Bmi contrasts
# Estimate combinations, including covariance among coefficients.
contrast <- function(m,weights,label) {
  b<-fixef(m);w<-setNames(rep(0,length(b)),names(b));w[names(weights)]<-weights
  est<-sum(w*b);se<-sqrt(drop(t(w)%*%vcov(m)%*%w))
  df<-min(summary(m)$tTable[names(weights),'DF'])
  lo<-est-qt(.975,df)*se;hi<-est+qt(.975,df)*se
  data.frame(Contrast=label,Log_estimate=est,SE=se,Lower=lo,Upper=hi,
             Ratio=exp(est),Ratio_lower=exp(lo),Ratio_upper=exp(hi))
}
bmi_contrasts<-rbind(
 contrast(final_fit,c(bmi5=1),'Baseline ratio per 5 kg/m2 higher BMI'),
 contrast(final_fit,c('time:bmi5'=1),'Annual slope difference per 5 kg/m2, years 0-3'),
 contrast(final_fit,c('time:bmi5'=1,'hinge3:bmi5'=1),'Annual slope difference per 5 kg/m2, after year 3'),
 contrast(final_fit,c(bmi5=1,'time:bmi5'=7,'hinge3:bmi5'=4),'Outcome ratio per 5 kg/m2 at year 7'),
 contrast(final_fit,c('time:bmi5'=7,'hinge3:bmi5'=4),'Ratio of baseline-to-year-7 changes per 5 kg/m2'))
show_table(bmi_contrasts,4);write_table(bmi_contrasts,'bmi_contrasts')

# Predicted curves
prediction_data<-do.call(rbind,lapply(c(20,25,30,35),function(bmi) {
 do.call(rbind,lapply(seq(0,7,length.out=71),function(t) {
  nd<-base_analysis;nd$time<-t;nd$hinge3<-pmax(t-3,0);nd$hinge5<-pmax(t-5,0);nd$bmi5<-(bmi-25)/5
  data.frame(Time=t,BMI=factor(bmi),Mean=mean(predict(final_fit,newdata=nd,level=0)))
 }))
}))
p_prediction<-ggplot(prediction_data,aes(Time,Mean,color=BMI))+geom_line(linewidth=.9)+
 theme_bw()+labs(x='Actual years since baseline',y='Standardized expected log HOMA1-IR',color='Baseline BMI')
save_plot(p_prediction,'final_mean_curves');write_table(prediction_data,'final_mean_curves')

# Sensitivity
known_menopause <- droplevels(z[z$menopause0!='Unknown due to HT use', ])
sensitivity_models<-list(
 Main=final_fit,
 RIAS_without_CAR=final_fits$RIAS,
 Include_baseline_age=update(final_fit,.~.+age5),
 Exclude_two_HT_unknown=fit_cov('RIAS_CAR1',final_formula,data=known_menopause),
 Simpler_group_trends=update(final_fit,.~.-time:race-hinge3:race-time:smoking0-hinge3:smoking0))
sensitivity_table<-do.call(rbind,lapply(names(sensitivity_models),function(nm) {
 m<-sensitivity_models[[nm]]
 rbind(data.frame(Model=nm,N=nobs(m),contrast(m,c('time:bmi5'=1),'Years 0-3 slope difference')),
       data.frame(Model=nm,N=nobs(m),contrast(m,c('time:bmi5'=1,'hinge3:bmi5'=1),'After year 3 slope difference')))
}))
show_table(sensitivity_table,4);write_table(sensitivity_table,'bmi_sensitivity')
# Compare menopause within the same 918-woman sensitivity sample.
known_ml<-update(sensitivity_models$Exclude_two_HT_unknown,method='ML')
known_menopause_test<-lrt(update(known_ml,.~.-menopause0),known_ml,'Early peri vs premenopause among 918 women')
show_table(known_menopause_test,5);write_table(known_menopause_test,'menopause_sensitivity')

# Diagnostic data
diagnostic_data<-z
diagnostic_data$residual<-as.numeric(resid(final_fit,level=1,type='response'))
diagnostic_data$marginal_residual<-as.numeric(resid(final_fit,level=0,type='response'))
diagnostic_data$conditional_fitted<-as.numeric(fitted(final_fit,level=1))
diagnostic_data$normalized_residual<-as.numeric(resid(final_fit,level=1,type='normalized'))
final_residual_means<-residual_means(diagnostic_data)
show_table(final_residual_means,4);write_table(final_residual_means,'final_residual_summary')

# Final residual profiles
p_residual<-ggplot(diagnostic_data[diagnostic_data$id %in% profile_ids, ],aes(time,residual,group=id))+
 geom_line(alpha=.13,linewidth=.25,color='#245A81')+geom_hline(yintercept=0,linetype=2)+
 geom_line(data=final_residual_means,aes(Time,Mean,group=1),inherit.aes=FALSE,color='#A44324',linewidth=.8)+
 geom_point(data=final_residual_means,aes(Time,Mean),inherit.aes=FALSE,color='#A44324',size=1.5)+
 theme_bw()+labs(x='Actual years since baseline',y='Conditional response residual')
save_plot(p_residual,'final_residual_profiles')

# Diagnostic groups
for(v in c('race','smoking0')) {
 d<-diagnostic_data[diagnostic_data$id %in% profile_ids, ];d$Group<-d[[v]]
 p<-ggplot(d,aes(time,residual,group=id))+geom_line(alpha=.15,linewidth=.25,color='#245A81')+
  geom_hline(yintercept=0,linetype=2)+facet_wrap(~Group,ncol=2)+theme_bw()+
  labs(x='Actual years since baseline',y='Conditional response residual')
 print(save_plot(p,paste0('final_residual_',v),height=6))
}

# Residual distribution
p_distribution<-ggplot(diagnostic_data,aes(normalized_residual))+
 geom_histogram(aes(y=after_stat(density)),bins=60,fill='#789BB3',color='white')+
 stat_function(fun=dnorm,color='#A44324',linewidth=.8)+theme_bw()+
 labs(x='Normalized conditional residual',y='Density')
save_plot(p_distribution,'residual_distribution')
r<-diagnostic_data$normalized_residual
shape<-data.frame(N=length(r),Mean=mean(r),SD=sd(r),
 Skewness=mean((r-mean(r))^3)/sd(r)^3,
 Excess_kurtosis=mean((r-mean(r))^4)/sd(r)^4-3,
 Percent_abs_above_3=100*mean(abs(r)>3))
show_table(shape,3);write_table(shape,'residual_distribution_summary')

# Marginal correlation check
wide_res<-reshape(diagnostic_data[c('id','visit','marginal_residual')],idvar='id',timevar='visit',direction='wide')
empirical_cov<-cov(wide_res[paste0('marginal_residual.',manifest$visit)])
D<-as.matrix(getVarCov(final_fit,type='random.effects'))
phi<-as.numeric(coef(final_fit$modelStruct$corStruct,unconstrained=FALSE))
subject_rows<-split(seq_len(nrow(z)),z$id_factor)
model_cov<-Reduce('+',lapply(subject_rows,function(rows) {
 t<-z$time[rows];Z<-cbind(1,t)
 Z%*%D%*%t(Z)+final_fit$sigma^2*phi^abs(outer(t,t,'-'))
}))/length(subject_rows)
empirical_corr<-cov2cor(empirical_cov);model_corr<-cov2cor(model_cov)
correlation_check<-data.frame(First_visit=rep(manifest$visit,each=7),Second_visit=rep(manifest$visit,7),
 Empirical=as.vector(t(empirical_corr)),Fitted=as.vector(t(model_corr)))
correlation_check$Difference<-correlation_check$Empirical-correlation_check$Fitted
show_table(correlation_check[correlation_check$First_visit<correlation_check$Second_visit, ],3)
write_table(correlation_check,'marginal_correlation_check')

# Independent sample check
# Rebuild eligibility directly from raw visit files.
b0<-raw[['0']];rid<-b0$SWANID
never<-numcode(b0$SMOKERE0)==1
known_smoking<-never | (numcode(b0$SMOKERE0)==2 & numcode(b0$SMOKENO0) %in% c(1,2))
bok<-numcode(b0$INSULIN0) %in% 1 & complete.cases(b0[c('BMI0','AGE0','RACE','STATUS0')]) & known_smoking
rebuilt<-do.call(rbind,lapply(as.character(manifest$visit),function(v) {
 d<-raw[[v]];k<-match(d$SWANID,rid)
 g<-d[[paste0('GLUCRES',v)]];ins<-d[[paste0('INSURES',v)]]
 tm<-(d[[paste0('CVRDAY',v)]]-b0$CVRDAY0[k])/365.25
 if(v=='0') med_no<-numcode(d$INSULIN0) %in% 1 else {
  m1<-numcode(d[[paste0('INSULN1',v)]]);m2<-numcode(d[[paste0('INSULN2',v)]])
  med_no<-m1 %in% 1 & !(m2 %in% 2)
 }
 ok<-which(bok[k] & is.finite(g)&g>0 & is.finite(ins)&ins>0 & is.finite(tm)&tm>=0 & med_no)
 data.frame(id=d$SWANID[ok],visit=as.numeric(v),time=tm[ok],log_homa=log(g[ok])+log(ins[ok])-log(405))
}))
counts<-table(rebuilt$id);rebuilt<-rebuilt[rebuilt$id %in% names(counts[counts==7L]), ]
rebuilt<-rebuilt[order(rebuilt$id,rebuilt$visit), ]
stopifnot(identical(rebuilt$id,z$id),identical(rebuilt$visit,z$visit),
 isTRUE(all.equal(rebuilt$time,z$time)),isTRUE(all.equal(rebuilt$log_homa,z$log_homa1_ir)))
validation<-data.frame(Check=c('920 women, 6440 observations','Seven chronological visits each',
 'Independent raw-data rebuild','Full-rank mean model','Second optimizer agrees'),Passed=TRUE)
show_table(validation);write_table(validation,'validation')
capture.output(sessionInfo(),file=file.path(output_dir,'sessionInfo.txt'))
