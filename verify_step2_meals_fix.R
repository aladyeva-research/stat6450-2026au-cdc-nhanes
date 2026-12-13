# Rebuild both cleaning rules from all eight public raw files and compare Step2.
# Usage from the repository root: Rscript verify_step2_meals_fix.R
# Required packages: foreign, survey, jsonlite. No Step1 LASSO rerun is needed.
script_arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
candidate_roots <- unique(c(getOption("nhanes.project_dir"),getwd(),
  if(length(script_arg))dirname(sub("^--file=","",script_arg[1]))))
candidate_roots <- candidate_roots[file.exists(file.path(candidate_roots,"data/raw/P_DEMO.xpt"))]
if(!length(candidate_roots)) stop("Run from the repository root containing data/raw/.")
meal_repo <- normalizePath(candidate_roots[1],winslash="/",mustWork=TRUE)
meal_lib <- file.path(meal_repo,".r-library")
if(dir.exists(meal_lib)) .libPaths(c(meal_lib,.libPaths()))
for(pkg in c("foreign","survey","jsonlite"))
  if(!requireNamespace(pkg,quietly=TRUE))stop("Missing R package: ",pkg,". See the Step2 meals-check instructions.")
source(file.path(meal_repo,"step2_meals_coding.R"))
stopifnot(identical(clean_meals_away(c(0,21,5555,7777,9999,NA_real_)),
  c(0,21,5555,NA_real_,NA_real_,NA_real_)))
out <- file.path(meal_repo,"results/step2_meals_fix")
dir.create(out,recursive=TRUE,showWarnings=FALSE)
save_table <- function(x,name)write.csv(x,file.path(out,name),row.names=FALSE,na="")
read_component <- function(name) {
  path <- file.path(meal_repo,"data/raw",paste0("P_",name,".xpt"))
  if(!file.exists(path))stop("Missing raw component: ",basename(path))
  x <- foreign::read.xport(path)
  stopifnot(!anyNA(x$SEQN),!anyDuplicated(x$SEQN))
  x
}
demo <- read_component("DEMO");diq <- read_component("DIQ");bmx <- read_component("BMX")
d <- Reduce(function(x,y)merge(x,y,by="SEQN",all.x=TRUE),
  list(demo,diq,bmx))
eligible <- d$RIDSTATR %in% 2 & !is.na(d$WTMECPRP) & d$WTMECPRP>0 &
  complete.cases(d[c("SDMVSTRA","SDMVPSU")]) & !is.na(d$RIDAGEYR) &
  d$RIDAGEYR>=20 & !(d$RIDEXPRG %in% 1) & d$DIQ010 %in% 1:2 &
  !is.na(d$BMXBMI) & is.finite(d$BMXBMI) & d$BMXBMI>0 &
  d$RIAGENDR %in% 1:2 & d$RIDRETH3 %in% c(1,2,3,4,6,7) & d$DMDEDUC2 %in% 1:5
z <- d[eligible,]
base <- data.frame(SEQN=z$SEQN,y=as.numeric(z$DIQ010==1),BMI_5=(z$BMXBMI-25)/5,
  age_10=(z$RIDAGEYR-50)/10,female=z$RIAGENDR-1,race=z$RIDRETH3,education=z$DMDEDUC2,
  INDFMPIR=z$INDFMPIR,SDMVSTRA=z$SDMVSTRA,SDMVPSU=z$SDMVPSU,WTMECPRP=z$WTMECPRP)
stopifnot(nrow(base)==8038,sum(base$y)==1278)
dbq <- read_component("DBQ");puq <- read_component("PUQMEC");slq <- read_component("SLQ")
paq <- read_component("PAQ");dsq <- read_component("DSQTOT")
joined <- Reduce(function(x,y)merge(x,y,by="SEQN"),list(base,
  dbq[c("SEQN","DBQ700","DBD895")],puq[c("SEQN","PUQ100","PUQ110")],
  slq[c("SEQN","SLD012")],paq[c("SEQN","PAD680")],dsq[c("SEQN","DSDCOUNT")]))
stopifnot(nrow(joined)==8038,!anyDuplicated(joined$SEQN))
joined$DBQ700[joined$DBQ700>=7] <- NA
joined$PUQ100[!joined$PUQ100 %in% 1:2] <- NA
joined$PUQ110[!joined$PUQ110 %in% 1:2] <- NA
joined$SLD012[!is.na(joined$SLD012)&(joined$SLD012<2|joined$SLD012>14)] <- NA
joined$PAD680[joined$PAD680>=7777] <- NA
joined$DSDCOUNT[joined$DSDCOUNT>=77] <- NA
old <- joined; corrected <- joined
old$DBD895[old$DBD895>=22] <- NA
corrected$DBD895 <- clean_meals_away(corrected$DBD895)
extra <- c("INDFMPIR","DBQ700","DBD895","PUQ100","PUQ110","SLD012","PAD680","DSDCOUNT")
old_keep <- complete.cases(old[extra]);new_keep <- complete.cases(corrected[extra])
top <- joined[joined$DBD895 %in% 5555,]
audit <- data.frame(SEQN=top$SEQN,diabetes=top$y,meals_response=">21 meals/week",
  missing_other_predictors=vapply(seq_len(nrow(top)),function(i)
    paste(extra[extra!="DBD895"][is.na(top[i,extra[extra!="DBD895"]])],collapse="; "),character(1)))
audit$retained_after_all_predictors <- top$SEQN %in% corrected$SEQN[new_keep]
save_table(audit,"topcoded_participant_audit.csv")
counts <- data.frame(rule=c("original_rule","corrected_rule"),candidate_n=nrow(joined),
  final_n=c(sum(old_keep),sum(new_keep)),cases=c(sum(old$y[old_keep]),sum(corrected$y[new_keep])))
save_table(counts,"cohort_comparison.csv")
missingness <- data.frame(variable=extra,candidate_n=nrow(joined),
  original_missing=colSums(is.na(old[extra])),corrected_missing=colSums(is.na(corrected[extra])))
missingness$change <- missingness$corrected_missing-missingness$original_missing
save_table(missingness,"missingness_comparison.csv")
save_table(data.frame(SEQN=joined$SEQN,is.na(corrected[extra])),"corrected_missingness_source.csv")
make_model_data <- function(x,keep) {
  x <- x[keep,]
  assert_exact_meal_counts(x$DBD895)
  data.frame(SEQN=x$SEQN,y=x$y,BMI_5=x$BMI_5,age_10=x$age_10,
    race=factor(x$race,levels=c(1,2,3,4,6,7),labels=c("Mexican American","other Hispanic",
      "non-Hispanic White","non-Hispanic Black","non-Hispanic Asian","other/multiracial")),
    college_education=as.numeric(x$education==5),sex=factor(x$female,levels=0:1,labels=c("Male","Female")),
    income_ratio=x$INDFMPIR,healthy_diet=factor(x$DBQ700,levels=5:1,
      labels=c("Poor","Fair","Good","Very Good","Excellent")),num_eating_out=x$DBD895,
    pesticide_use=factor(x$PUQ100,levels=c(2,1),labels=c("No","Yes")),
    herbicides_use=factor(x$PUQ110,levels=c(2,1),labels=c("No","Yes")),
    sleep_hours=x$SLD012,sedetary_activity=x$PAD680,num_supplements=x$DSDCOUNT,
    SDMVSTRA=x$SDMVSTRA,SDMVPSU=x$SDMVPSU,WTMECPRP=x$WTMECPRP)
}
original_data <- make_model_data(old,old_keep);corrected_data <- make_model_data(corrected,new_keep)
stopifnot(identical(original_data,corrected_data),nrow(corrected_data)==6563,sum(corrected_data$y)==1043)
baseline_formula <- y~BMI_5+age_10+sex+race+college_education
extended_formula <- y~BMI_5+age_10+race+college_education+sex+income_ratio+healthy_diet+
  num_eating_out+pesticide_use+herbicides_use+sleep_hours+sedetary_activity+num_supplements
auc_rank <- function(y,p) {
  n1 <- sum(y==1);n0 <- sum(y==0)
  (sum(rank(p,ties.method="average")[y==1])-n1*(n1+1)/2)/(n1*n0)
}
fit_models <- function(x) {
  bf <- baseline_formula;ef <- extended_formula
  environment(bf) <- environment();environment(ef) <- environment()
  b <- glm(bf,data=x,family=binomial())
  e <- glm(ef,data=x,family=binomial())
  a <- step(b,scope=list(lower=bf,upper=ef),direction="both",trace=0)
  stopifnot(b$converged,e$converged,a$converged)
  list(baseline=b,extended=e,AIC_selected=a)
}
original_fits <- fit_models(original_data);corrected_fits <- fit_models(corrected_data)
fits <- list(original_rule=original_fits,corrected_rule=corrected_fits)
fit_table <- do.call(rbind,lapply(names(fits),function(rule)do.call(rbind,lapply(names(fits[[rule]]),function(name) {
  fit <- fits[[rule]][[name]];n <- nobs(fit);p <- length(coef(fit))
  data.frame(rule=rule,model=name,n=n,parameters=p,deviance=deviance(fit),AIC=AIC(fit),BIC=BIC(fit),
    adjusted_deviance_pseudo_R2=1-(deviance(fit)/(n-p))/(fit$null.deviance/(n-1)),
    apparent_AUC=auc_rank(fit$y,fitted(fit)))
}))))
save_table(fit_table,"model_fit_comparison.csv")
expected_AIC <- c(baseline=4814.8,extended=4801.3,AIC_selected=4795.9)
stopifnot(all(abs(fit_table$AIC[fit_table$rule=="original_rule"]-expected_AIC[fit_table$model[fit_table$rule=="original_rule"]])<.06))
coef_delta <- max(vapply(names(original_fits),function(name)
  max(abs(coef(original_fits[[name]])-coef(corrected_fits[[name]]))),numeric(1)))
design_old <- survey::svydesign(ids=~SDMVPSU,strata=~SDMVSTRA,weights=~WTMECPRP,nest=TRUE,data=original_data)
design_new <- survey::svydesign(ids=~SDMVPSU,strata=~SDMVSTRA,weights=~WTMECPRP,nest=TRUE,data=corrected_data)
svy_old <- survey::svyglm(formula(original_fits$AIC_selected),design=design_old,family=quasibinomial())
svy_new <- survey::svyglm(formula(corrected_fits$AIC_selected),design=design_new,family=quasibinomial())
or_table <- function(fit) {
  ci <- exp(confint(fit));s <- coef(summary(fit))
  data.frame(term=names(coef(fit)),OR=exp(coef(fit)),CI_lower=ci[,1],CI_upper=ci[,2],p_value=s[,4],row.names=NULL)
}
old_or <- or_table(svy_old);new_or <- or_table(svy_new)
save_table(cbind(rule="original_rule",old_or),"survey_OR_original.csv")
save_table(cbind(rule="corrected_rule",new_or),"survey_OR_corrected.csv")
fit <- corrected_fits$AIC_selected;n <- nrow(corrected_data)
leverage <- hatvalues(fit);cook <- cooks.distance(fit)
diagnostics <- data.frame(n=n,high_leverage=sum(leverage>2*mean(leverage)),
  high_Cook=sum(cook>4/n),both=sum(leverage>2*mean(leverage)&cook>4/n))
stopifnot(diagnostics$high_leverage==751,diagnostics$high_Cook==564,diagnostics$both==184)
save_table(diagnostics,"diagnostic_counts.csv")
# A new fixed-seed paired check, not a reconstruction of the saved notebook's RNG state.
# The same PSU assignment is used for both identical cohorts; formulas stay fixed.
set.seed(42)
units <- sort(unique(paste(corrected_data$SDMVSTRA,corrected_data$SDMVPSU,sep="_")))
allocation <- setNames(sample(rep(1:5,length.out=length(units))),units)
fold <- unname(allocation[paste(corrected_data$SDMVSTRA,corrected_data$SDMVPSU,sep="_")])
cv <- do.call(rbind,lapply(names(fits),function(rule)do.call(rbind,lapply(names(fits[[rule]]),function(name)
  do.call(rbind,lapply(1:5,function(k) {
    x <- if(rule=="original_rule")original_data else corrected_data
    train <- x[fold!=k,];test <- x[fold==k,]
    stopifnot(!length(intersect(paste(train$SDMVSTRA,train$SDMVPSU),paste(test$SDMVSTRA,test$SDMVPSU))))
    fit <- glm(formula(fits[[rule]][[name]]),family=binomial(),data=train)
    data.frame(rule=rule,model=name,fold=k,test_n=nrow(test),AUC=auc_rank(test$y,predict(fit,newdata=test,type="response")))
  }))))))
save_table(cv,"paired_fixed_formula_CV.csv")
stopifnot(identical(cv$AUC[cv$rule=="original_rule"],cv$AUC[cv$rule=="corrected_rule"]))
save_table(corrected_data,"corrected_final_model_data.csv")
verification <- list(status="passed",raw_topcoded_responses=sum(dbq$DBD895 %in% 5555),
  topcoded_in_Step1=nrow(top),topcoded_in_final=sum(corrected_data$SEQN %in% top$SEQN),
  original_final_n=nrow(original_data),corrected_final_n=nrow(corrected_data),cases=sum(corrected_data$y),
  identical_participants_and_model_inputs=identical(original_data,corrected_data),
  maximum_GLM_coefficient_difference=coef_delta,maximum_survey_OR_difference=max(abs(new_or$OR-old_or$OR)),
  paired_CV_AUC_difference=max(abs(cv$AUC[cv$rule=="original_rule"]-cv$AUC[cv$rule=="corrected_rule"])),
  meal_missing_count_change=missingness$change[missingness$variable=="DBD895"],
  CV_scope="New paired fixed-seed PSU check with formulas held fixed; not a replacement for selection-inside-training validation.",
  R_version=R.version.string,survey_version=as.character(packageVersion("survey")))
stopifnot(coef_delta<1e-12,verification$maximum_survey_OR_difference<1e-12)
jsonlite::write_json(verification,file.path(out,"verification.json"),pretty=TRUE,auto_unbox=TRUE,digits=16)
source(file.path(meal_repo,"figures/Step2_Corrected_Missingness.R"))
render_corrected_step2_figure(out)
print(counts,row.names=FALSE);print(missingness,row.names=FALSE);print(fit_table,row.names=FALSE)
cat("Verified: corrected cleaning retains the two valid baseline responses; final cohort and model results are unchanged.\n")
