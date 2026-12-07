# 04_B1_continued_attendance.R
# Q3: predicts continued attendance after the program (visits in at least three
# of weeks 5-8) from attendance during weeks 1-4. Runs three parts:
#   1. original models (M0-M2) and sensitivity analyses,
#   2. collinearity, regularization, and data-completeness checks,
#   3. reparameterization, alternative timing measures, and
#      leave-one-cohort-out validation.
# Requires table_A_weekly.rds and table_B_members.rds in data/.
# Install once if needed: install.packages("glmnet")
# Run from the repository root:
#   Rscript code/04_B1_continued_attendance.R data results/B1
# In RStudio, set the working directory to the repository folder and click Source.
# The original test set was reused for the supplementary comparisons, so those
# comparisons are exploratory.

base_dir <- if (dir.exists("data")) "." else ".."
DATA_DIR <- file.path(base_dir, "data")
OUTPUT_DIR <- file.path(base_dir, "results", "B1")

run_original <- function(data_directory, output_directory) {
  folder <- data_directory
  out <- output_directory
  # Part 1 of run_B1(): original models and prespecified sensitivity analyses.
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  set.seed(5291)
  b <- readRDS(file.path(folder,'table_B_members.rds'))
  d <- b[b$use_persistence,];d$y<-d$post4_persistent
  d$total<-d$during4_total_visits; d$gap<-d$during4_trailing_zero_weeks; d$active<-d$during4_active_weeks
  d$scheme<-factor(d$exp_condition); d$batch<-factor(d$cohort)
  stopifnot(!anyDuplicated(d$participant_id),all(d$y==as.integer(rowSums(d[paste0('visits_w',5:8)]>0)>=3)))
  tr<-d[d$prediction_split=='train',];te<-d[d$prediction_split=='test',]
  write.csv(data.frame(sample=c('all','train','test'),n=c(nrow(d),nrow(tr),nrow(te)),events=c(sum(d$y),sum(tr$y),sum(te$y))),file.path(out,'sample_summary.csv'),row.names=FALSE)
  auc<-function(y,p) {n1<-sum(y==1);n0<-sum(y==0);(sum(rank(p)[y==1])-n1*(n1+1)/2)/(n1*n0)}
  metrics<-function(y,p){p<-pmin(pmax(p,1e-8),1-1e-8);cl<-p>=.5; c(AUC=auc(y,p),Brier=mean((p-y)^2),LogLoss=-mean(y*log(p)+(1-y)*log(1-p)),Accuracy=mean(cl==y),Sensitivity=mean(cl[y==1]),Specificity=mean(!cl[y==0]))}
  # The only form selection uses an internal validation subset of TRAIN.
  valid<-sample(seq_len(nrow(tr)),floor(.2*nrow(tr)))
  flinear<-y~scheme+batch+total+gap+active
  fspline<-y~scheme+batch+splines::ns(total,df=3)+gap+active
  fl<-glm(flinear,data=tr[-valid,],family=binomial());fs<-glm(fspline,data=tr[-valid,],family=binomial())
  v<-rbind(linear=metrics(tr$y[valid],predict(fl,tr[valid,],type='response')),spline3=metrics(tr$y[valid],predict(fs,tr[valid,],type='response')))
  write.csv(v,file.path(out,'internal_validation.csv'))
  use_spline<-v['spline3','Brier']<v['linear','Brier'];term<-if(use_spline) 'splines::ns(total,df=3)' else 'total'
  forms<-lapply(c('','+gap','+gap+active'),function(extra)as.formula(paste('y~scheme+batch+',term,extra)))
  fits<-lapply(forms,function(f)glm(f,data=tr,family=binomial()));names(fits)<-c('M0','M1','M2')
  pred<-sapply(fits,function(f)predict(f,te,type='response'))
  perf<-t(apply(pred,2,function(p)metrics(te$y,p)));write.csv(perf,file.path(out,'test_metrics.csv'))
  co<-summary(fits$M2)$coefficients
  ors<-data.frame(term=rownames(co),co,OR=exp(co[,1]),lower=exp(co[,1]-1.96*co[,2]),upper=exp(co[,1]+1.96*co[,2]),row.names=NULL)
  write.csv(ors,file.path(out,'M2_coefficients.csv'),row.names=FALSE)
  capture.output(anova(fits$M0,fits$M1,fits$M2,test='LRT'),file=file.path(out,'likelihood_ratio_tests.txt'))
  # Paired bootstrap of held-out participants; uncertainty is conditional on fitted models.
  boot<-replicate(500,{ii<-sample(seq_len(nrow(te)),replace=TRUE);y<-te$y[ii];p<-pred[ii,]; c(AUC_M2=auc(y,p[,3]),Brier_M2=mean((p[,3]-y)^2),Brier_gain_M1_M0=mean((p[,1]-y)^2-(p[,2]-y)^2),Brier_gain_M2_M1=mean((p[,2]-y)^2-(p[,3]-y)^2),AUC_gain_M2_M0=auc(y,p[,3])-auc(y,p[,1]))})
  write.csv(t(apply(boot,1,quantile,c(.025,.5,.975))),file.path(out,'bootstrap_intervals.csv'))
  # Calibration, descriptive evaluation only: no recalibration on test.
  cal<-lapply(1:3,function(j){p<-pred[,j];lp<-qlogis(pmin(pmax(p,1e-8),1-1e-8));f<-glm(te$y~lp,family=binomial());data.frame(model=colnames(pred)[j],intercept=coef(f)[1],slope=coef(f)[2])})
  write.csv(do.call(rbind,cal),file.path(out,'calibration_coefficients.csv'),row.names=FALSE)
  png(file.path(out,'01_test_performance.png'),width=1400,height=650,res=120);par(mfrow=c(1,2),mar=c(5,5,3,1));barplot(perf[,'AUC'],ylim=c(0,1),col='#2D708E',ylab='ROC AUC (higher is better)',main='Held-out discrimination');barplot(perf[,'Brier'],ylim=c(0,.25),col='#35A08D',ylab='Brier score (lower is better)',main='Held-out probability error');dev.off()
  png(file.path(out,'02_calibration.png'),width=900,height=750,res=120);plot(c(0,1),c(0,1),type='n',xlab='Mean predicted probability',ylab='Observed persistence proportion',main='Held-out calibration');abline(0,1,lty=2,col='grey');cols<-c('#8073AC','#2D708E','#35A08D');for(j in 1:3){g<-pmin(10,ceiling(rank(pred[,j],ties.method='first')/nrow(te)*10));ag<-aggregate(cbind(p=pred[,j],y=te$y),list(bin=g),mean);lines(ag$p,ag$y,type='b',col=cols[j],pch=19)};legend('topleft',legend=colnames(pred),col=cols,lty=1,pch=19,bty='n');dev.off()
  # Prediction plot uses observed feature combinations only; standardizes scheme/batch over training mix.
  combo<-aggregate(list(n=tr$y),tr[c('total','gap','active')],length)
  combo<-combo[combo$total==4&combo$n>=30,]
  mm<-model.matrix(fits$M2);vco<-vcov(fits$M2)
  prob<-lapply(seq_len(nrow(combo)),function(i){nd<-tr;nd$total<-4;nd$gap<-combo$gap[i];nd$active<-combo$active[i];X<-model.matrix(delete.response(terms(fits$M2)),nd,contrasts.arg=fits$M2$contrasts,xlev=fits$M2$xlevels);eta<-drop(X%*%coef(fits$M2));p<-plogis(eta);grad<-colMeans(X*as.numeric(p*(1-p)));se<-sqrt(drop(t(grad)%*%vco%*%grad));c(prob=mean(p),lo=max(0,mean(p)-1.96*se),hi=min(1,mean(p)+1.96*se))})
  pp<-cbind(combo,do.call(rbind,prob));write.csv(pp,file.path(out,'adjusted_probabilities_total4.csv'),row.names=FALSE)
  png(file.path(out,'03_adjusted_probabilities.png'),width=1400,height=800,res=120);par(mar=c(8,5,4,1));xx<-seq_len(nrow(pp));plot(xx,pp$prob,ylim=c(0,1),xaxt='n',xlab='',ylab='Adjusted persistence probability',main='Same total count (4): observed attendance patterns',pch=19,col='#2D708E');arrows(xx,pp$lo,xx,pp$hi,angle=90,code=3,length=.05,col='#2D708E');axis(1,at=xx,labels=paste0('active=',pp$active,'\ngap=',pp$gap,'\nn=',pp$n),cex.axis=.8,line=2,tick=FALSE);mtext('95% model-based CI; standardized over training scheme/batch mix',side=3,line=.3,cex=.8);dev.off()
  # Prespecified sensitivity analyses, same three specifications and original member split.
  sens<-list()
  for(s in c('threshold2','exclude_over7','baseline_only')){
   dd<-d
   if(s=='threshold2')dd$y<-as.integer(dd$post4_active_weeks>=2)
   if(s=='exclude_over7')dd<-dd[rowSums(dd[paste0('visits_w',1:4)]>7)==0,]
   if(s=='baseline_only')dd<-droplevels(dd[dd$is_baseline,])
   tt<-dd[dd$prediction_split=='train',];ee<-dd[dd$prediction_split=='test',]
   ff<-forms;if(s=='baseline_only')ff<-lapply(ff,function(f)update(f,.~.-scheme))
   for(j in 1:3){fit<-glm(ff[[j]],data=tt,family=binomial());p<-predict(fit,ee,type='response');sens[[length(sens)+1]]<-data.frame(analysis=s,model=paste0('M',j-1),train_n=nrow(tt),test_n=nrow(ee),t(metrics(ee$y,p)))}
  }
  write.csv(do.call(rbind,sens),file.path(out,'sensitivity_metrics.csv'),row.names=FALSE)
  # Training EDA and numerical diagnostics.
  eda<-aggregate(list(n=tr$y,persistent=tr$y),list(active=tr$active),function(x)c(n=length(x),mean=mean(x)))
  capture.output(print(eda),file=file.path(out,'training_EDA.txt'))
  capture.output(list(selected_total_form=term,converged=sapply(fits,function(f)f$converged),rank=sapply(fits,function(f)f$rank),parameters=sapply(fits,function(f)length(coef(f))),correlations=cor(tr[c('total','gap','active')]),probability_range=range(fitted(fits$M2)),max_cooks=max(cooks.distance(fits$M2)),max_hat=max(hatvalues(fits$M2))),file=file.path(out,'diagnostics.txt'))
  saveRDS(fits,file.path(out,'fitted_models.rds'))
  capture.output(sessionInfo(),file=file.path(out,'sessionInfo.txt'))
  print(v);print(perf);print(ors[ors$term %in% c('gap','active'),]);print(do.call(rbind,sens));print(pp)
  invisible(NULL)
}

run_supplement <- function(data_directory, output_directory) {
  folder <- data_directory
  out <- output_directory
  # Post-presentation supplement, 2026-11-24. Not a preregistered analysis.
  # Part 2 of run_B1(): collinearity, regularization, and data completeness.
  # Requires glmnet; install.packages('glmnet') if needed.
  suppressPackageStartupMessages(library(glmnet))
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  wc<-function(x,name)write.csv(x,file.path(out,paste0(name,'.csv')),row.names=FALSE)
  set.seed(20261124)
  a<-readRDS(file.path(folder,'table_A_weekly.rds'));b<-readRDS(file.path(folder,'table_B_members.rds'))
  stopifnot(!anyDuplicated(b$participant_id),!anyDuplicated(a[c('participant_id','week')]))
  # Audit provided tables only; this does not recover upstream deleted people/records.
  audit<-do.call(rbind,lapply(c(-4:-1,1:8),function(w){q<-a[a$week==w,];data.frame(week=w,provided_members=nrow(b),observed_rows=nrow(q),absent_member_rows=sum(!b$participant_id %in% q$participant_id),explicit_NA=sum(is.na(q$visits)),zeros=sum(q$visits==0,na.rm=TRUE),above7=sum(q$visits>7,na.rm=TRUE))}))
  wc(audit,'missing_by_week')
  vars<-c(paste0('visits_w',1:8),'during4_total_visits','during4_trailing_zero_weeks','during4_active_weeks','post4_persistent','exp_condition','cohort','prediction_split')
  wc(data.frame(variable=vars,missing=sapply(b[vars],function(x)sum(is.na(x)))),'missing_B1_fields')
  complete<-complete.cases(b[paste0('visits_w',1:8)])
  d<-b[!is.na(b$use_persistence)&b$use_persistence,]
  stopifnot(all(complete[b$use_persistence]),!anyNA(d[vars]))
  d$y<-d$post4_persistent;d$total<-d$during4_total_visits;d$gap<-d$during4_trailing_zero_weeks;d$active<-d$during4_active_weeks
  d$scheme<-factor(d$exp_condition);d$batch<-factor(d$cohort)
  xw<-as.matrix(d[paste0('visits_w',1:4)]);zw<-as.matrix(d[paste0('visits_w',5:8)])
  g<-apply(xw,1,function(v){s<-0;for(j in 4:1){if(v[j]>0)break;s<-s+1};s})
  stopifnot(all(rowSums(xw)==d$total),all(rowSums(xw>0)==d$active),all(g==d$gap),all(as.integer(rowSums(zw>0)>=3)==d$y))
  rel<-a[a$week%in%1:8,];ix<-match(rel$participant_id,b$participant_id)
  stopifnot(!anyNA(ix),nrow(rel)==nrow(b)*8,all(rel$visits==as.matrix(b[paste0('visits_w',1:8)])[cbind(ix,rel$week)]))
  wc(data.frame(stage=c('Provided members','Complete weeks 1 to 8','B1 eligible','Training','Test','Members with any weeks 1 to 4 count above 7'),n=c(nrow(b),sum(complete),nrow(d),sum(d$prediction_split=='train'),sum(d$prediction_split=='test'),sum(rowSums(xw>7)>0))),'sample_flow')
  tr<-d[d$prediction_split=='train',];te<-d[d$prediction_split=='test',]
  base<-y~scheme+batch+splines::ns(total,df=3)
  forms<-list(M0=base,M1=update(base,.~.+gap),M2=update(base,.~.+gap+active),Active_only=update(base,.~.+active))
  fits<-lapply(forms,function(f)glm(f,tr,family=binomial()))
  stopifnot(all(sapply(fits,function(f)f$converged)))
  C<-cor(tr[c('total','gap','active')]);write.csv(C,file.path(out,'training_correlations.csv'))
  # Design-based VIFs for the two scalar focal terms; not GVIFs for factor/spline blocks.
  X<-model.matrix(fits$M2)
  vifs<-sapply(c('gap','active'),function(v){j<-match(v,colnames(X));r<-lm.fit(X[,-j,drop=FALSE],X[,j]);sum((X[,j]-mean(X[,j]))^2)/sum(r$residuals^2)})
  wc(data.frame(term=names(vifs),design_VIF=vifs),'focal_VIF')
  coeftab<-do.call(rbind,lapply(names(fits),function(n){z<-summary(fits[[n]])$coefficients;k<-intersect(c('gap','active'),rownames(z));data.frame(model=rep(n,length(k)),term=k,beta=z[k,1],SE=z[k,2],OR=exp(z[k,1]),lower=exp(z[k,1]-1.96*z[k,2]),upper=exp(z[k,1]+1.96*z[k,2]))}))
  wc(coeftab,'coefficient_comparison')
  capture.output(list(rank=qr(X)$rank,columns=ncol(X),coefficient_correlation=cov2cor(vcov(fits$M2))[c('gap','active'),c('gap','active')]),file=file.path(out,'design_checks.txt'))
  # Fix five stratified member folds in TRAIN only. Same folds for all penalty families.
  fold<-integer(nrow(tr));for(y in 0:1){ii<-which(tr$y==y);fold[ii]<-sample(rep(1:5,length.out=length(ii)))}
  # Fold-specific spline knots/boundaries; factor levels defined by training sample.
  makeX<-function(train,valid){bs<-splines::ns(train$total,df=3);bv<-predict(bs,valid$total);z<-model.matrix(~scheme+batch,train)[,-1,drop=FALSE];v<-model.matrix(~scheme+batch,valid)[,-1,drop=FALSE];z<-cbind(z,bs1=bs[,1],bs2=bs[,2],bs3=bs[,3],gap=train$gap,active=train$active);v<-cbind(v,bs1=bv[,1],bs2=bv[,2],bs3=bv[,3],gap=valid$gap,active=valid$active);list(x=z,v=v,pen=as.numeric(colnames(z)%in%c('bs1','bs2','bs3','gap','active')))}
  alpha<-c(Ridge=0,Elastic_net=.5,Lasso=1);lam<-10^seq(-1,-6,length.out=60)
  # Five behavior coefficients penalized; condition/cohort indicators always retained, unpenalized.
  # glmnet internally rescales penalty.factor; same design and penalty rules across all fits.
  cvsum<-matrix(0,3,length(lam),dimnames=list(names(alpha),NULL)); cvrows<-list()
  if(Sys.getenv('B1_RESUME_CV')=='1' && file.exists(file.path(out,'cv_fold_scores.csv'))){
   cached<-read.csv(file.path(out,'cv_fold_scores.csv'));stopifnot(nrow(cached)==5*3*length(lam),max(abs(sort(unique(cached$lambda))-sort(lam)))<1e-12)
   for(j in 1:3)for(l in seq_along(lam)){q<-cached[cached$model==names(alpha)[j]&abs(log(cached$lambda/lam[l]))<1e-9,];cvsum[j,l]<-sum(q$Brier*as.numeric(table(fold)[as.character(q$fold)]))};cvrows<-list(cached)
  }else{
  for(k in 1:5){cat('CV fold',k,'\n');flush.console();ii<-fold==k;z<-makeX(tr[!ii,],tr[ii,]);for(j in seq_along(alpha)){f<-glmnet(z$x,tr$y[!ii],family='binomial',alpha=alpha[j],lambda=lam,penalty.factor=z$pen,standardize=TRUE,thresh=1e-8,maxit=100000);p<-predict(f,z$v,s=lam,type='response');loss<-colSums((p-tr$y[ii])^2);cvsum[j,]<-cvsum[j,]+loss;cvrows[[length(cvrows)+1]]<-data.frame(fold=k,model=names(alpha)[j],lambda=lam,Brier=loss/sum(ii))}}
  }
  wc(do.call(rbind,cvrows),'cv_fold_scores');cvmean<-cvsum/nrow(tr)
  bestidx<-apply(cvmean,1,which.min);selection<-data.frame(model=names(alpha),alpha=as.numeric(alpha),lambda=lam[bestidx],CV_Brier=cvmean[cbind(1:3,bestidx)])
  selection$selected_overall<-selection$CV_Brier==min(selection$CV_Brier)
  selection$grid_boundary<-bestidx%in%c(1,length(lam))
   cvall<-do.call(rbind,cvrows);selection$CV_SE<-sapply(1:3,function(j){q<-cvall[cvall$model==names(alpha)[j]&abs(log(cvall$lambda/selection$lambda[j]))<1e-9,];sd(q$Brier)/sqrt(5)})
   selection$lambda_1SE<-sapply(1:3,function(j)max(lam[cvmean[j,]<=selection$CV_Brier[j]+selection$CV_SE[j]]))
   wc(selection,'training_only_selection')
  # All choices frozen above. Original test set previously inspected in the presentation;
  # reuse below is a post-presentation sensitivity comparison, NOT fresh confirmation.
  z<-makeX(tr,te);reg<-list();pred<-sapply(fits,function(f)predict(f,te,type='response'))
  for(j in 1:3){f<-glmnet(z$x,tr$y,family='binomial',alpha=alpha[j],lambda=lam,penalty.factor=z$pen,standardize=TRUE,thresh=1e-8,maxit=100000);reg[[names(alpha)[j]]]<-f;pred<-cbind(pred,as.numeric(predict(f,z$v,s=selection$lambda[j],type='response')));colnames(pred)[ncol(pred)]<-names(alpha)[j]}
  pred<-cbind(pred,Elastic_net_1SE=as.numeric(predict(reg$Elastic_net,z$v,s=selection$lambda_1SE[2],type='response')))
  auc<-function(y,p){n1<-sum(y==1);n0<-sum(y==0);(sum(rank(p)[y==1])-n1*(n1+1)/2)/(n1*n0)}
  metric<-function(y,p){pp<-pmin(pmax(p,1e-8),1-1e-8);cal<-glm(y~qlogis(pp),family=binomial());c(Brier=mean((p-y)^2),AUC=auc(y,p),LogLoss=-mean(y*log(pp)+(1-y)*log(1-pp)),Calibration_intercept=unname(coef(cal)[1]),Calibration_slope=unname(coef(cal)[2]))}
  met<-t(apply(pred,2,function(p)metric(te$y,p)));wc(data.frame(model=rownames(met),met,row.names=NULL),'test_metrics')
  wc(do.call(rbind,lapply(1:3,function(j){q<-as.matrix(coef(reg[[j]],s=selection$lambda[j]));data.frame(model=names(alpha)[j],term=c('gap','active'),beta=q[c('gap','active'),1],OR=exp(q[c('gap','active'),1]))})),'regularized_coefficients')
  set.seed(20261125);comp<-list(c('M1','M0'),c('M2','M1'),c('Ridge','M2'),c('Elastic_net','M2'),c('Lasso','M2'),c('Elastic_net_1SE','M2'))
  boot<-replicate(2000,{ii<-sample(seq_len(nrow(te)),replace=TRUE);sapply(comp,function(v)mean((pred[ii,v[2]]-te$y[ii])^2-(pred[ii,v[1]]-te$y[ii])^2))})
  wc(do.call(rbind,lapply(seq_along(comp),function(j){v<-comp[[j]];q<-quantile(boot[j,],c(.025,.975));data.frame(comparison=paste(v[1],'vs',v[2]),Brier_gain=met[v[2],'Brier']-met[v[1],'Brier'],lower=q[1],upper=q[2])})),'paired_test_comparisons')
  # Repeated 80% training subsamples, descriptive stability ranges, NOT confidence intervals.
  set.seed(20261126);stable<-list()
  for(r in 1:20){ii<-unlist(lapply(split(seq_len(nrow(tr)),tr$y),function(v)sample(v,floor(.8*length(v)))));ss<-tr[ii,];fs<-glm(forms$M2,ss,family=binomial());mx<-makeX(ss,ss);for(j in c(0,2,3)){if(j==0){be<-coef(fs)[c('gap','active')];nm<-'M2'}else{ff<-glmnet(mx$x,ss$y,family='binomial',alpha=.5,lambda=lam,penalty.factor=mx$pen,standardize=TRUE,thresh=1e-8,maxit=100000);be<-as.matrix(coef(ff,s=if(j==2)selection$lambda[2] else selection$lambda_1SE[2]))[c('gap','active'),1];nm<-if(j==2)'Elastic_net' else 'Elastic_net_1SE'};stable[[length(stable)+1]]<-data.frame(replicate=r,model=nm,term=names(be),beta=as.numeric(be))};if(r%%5==0){cat('Stability subsample',r,'\n');flush.console()}}
  stab<-do.call(rbind,stable);wc(stab,'training_subsample_coefficients')
  ssum<-do.call(rbind,lapply(split(stab,list(stab$model,stab$term)),function(x)data.frame(model=x$model[1],term=x$term[1],median_beta=median(x$beta),min_beta=min(x$beta),max_beta=max(x$beta),SD_beta=sd(x$beta),positive_fraction=mean(x$beta>0))))
  wc(ssum,'stability_summary')
  saveRDS(list(unpenalized=fits,regularized=reg,selection=selection),file.path(out,'supplement_models.rds'))
  capture.output(sessionInfo(),file=file.path(out,'sessionInfo.txt'))
  print(selection);print(met);print(vifs);print(coeftab);print(ssum)
  invisible(NULL)
}

run_structure <- function(data_directory, output_directory) {
  folder <- data_directory
  out <- output_directory
  # Exploratory extension after presentation. All specifications fixed before evaluation.
  # Part 3 of run_B1(): reparameterization, benchmarks, and cohort validation.
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  wc<-function(x,n)write.csv(x,file.path(out,paste0(n,'.csv')),row.names=FALSE)
  b<-readRDS(file.path(folder,'table_B_members.rds'));a<-readRDS(file.path(folder,'table_A_weekly.rds'))
  d<-b[b$use_persistence,];d$y<-d$post4_persistent;d$total<-d$during4_total_visits;d$gap<-d$during4_trailing_zero_weeks;d$active<-d$during4_active_weeks
  d$nonterminal<-4-d$gap-d$active;d$week4<-as.integer(d$visits_w4>0);d$recent<-d$visits_w3+d$visits_w4;d$pattern<-factor(apply(d[paste0('visits_w',1:4)]>0,1,function(v)paste(as.integer(v),collapse='')))
  d$scheme<-factor(d$exp_condition);d$batch<-factor(d$cohort)
  stopifnot(all(d$nonterminal>=0),all(d$active+d$gap+d$nonterminal==4))
  tr<-d[d$prediction_split=='train',];te<-d[d$prediction_split=='test',]
  base<-y~scheme+batch+splines::ns(total,df=3)
  forms<-list(M0=base,M1=update(base,.~.+gap),M2=update(base,.~.+gap+active),Reparameterized=update(base,.~.+gap+nonterminal),Week4=update(base,.~.+week4),Recent2=update(base,.~.+splines::ns(recent,df=3)),GapCategorical=update(base,.~.+factor(gap)),Pattern16=update(base,.~.+pattern))
  fits<-lapply(forms,function(f)glm(f,tr,family=binomial()));stopifnot(all(sapply(fits,function(f)f$converged)))
  pred<-sapply(fits,function(f)predict(f,te,type='response'));pred<-cbind(Null=mean(tr$y),pred)
  auc<-function(y,p){n<-sum(y==1);(sum(rank(p)[y==1])-n*(n+1)/2)/(n*sum(y==0))}
  metric<-function(y,p){z<-qlogis(pmin(pmax(p,1e-8),1-1e-8));ca<-if(sd(z)>0)coef(glm(y~z,family=binomial())) else c(NA,NA);c(Brier=mean((p-y)^2),AUC=auc(y,p),cal_intercept=unname(ca[1]),cal_slope=unname(ca[2]))}
  met<-t(apply(pred,2,function(p)metric(te$y,p)));wc(data.frame(model=rownames(met),met,skill=1-met[,'Brier']/met['Null','Brier']),'model_metrics')
  err<-max(abs(pred[,'M2']-pred[,'Reparameterized']));stopifnot(err<1e-8);writeLines(paste('Maximum prediction difference:',format(err,digits=16)),file.path(out,'equivalence.txt'))
  z<-summary(fits$Reparameterized)$coef[c('gap','nonterminal'),,drop=FALSE];wc(data.frame(term=rownames(z),log_odds=z[,1],SE=z[,2],OR=exp(z[,1]),lower=exp(z[,1]-1.96*z[,2]),upper=exp(z[,1]+1.96*z[,2])),'reparameterized_coefficients')
  # Diagnostic decomposition by adding blocks. Same focal term, different conditioning columns.
  vif<-function(X,v){j<-match(v,colnames(X));r<-lm.fit(X[,-j,drop=FALSE],X[,j]);sum((X[,j]-mean(X[,j]))^2)/sum(r$residuals^2)}
  vv<-list(pair=~gap+active,plus_total=~gap+active+splines::ns(total,df=3),full=~gap+active+splines::ns(total,df=3)+scheme+batch)
  wc(do.call(rbind,lapply(names(vv),function(n){X<-model.matrix(vv[[n]],tr);data.frame(specification=n,term=c('gap','active'),VIF=sapply(c('gap','active'),function(v)vif(X,v)))})),'VIF_blocks')
  set.seed(529124);namescomp<-c('M0','M2','Week4','Recent2','GapCategorical','Pattern16');loss<-(pred-te$y)^2
  boot<-replicate(2000,{ii<-sample(seq_len(nrow(te)),replace=TRUE);colMeans(loss[ii,namescomp,drop=FALSE]-loss[ii,'M1'])})
  wc(data.frame(comparator=namescomp,M1_Brier_gain=colMeans(loss[,namescomp,drop=FALSE]-loss[,'M1']),lower=apply(boot,1,quantile,.025),upper=apply(boot,1,quantile,.975)),'M1_paired_comparisons')
  wc(data.frame(pattern=levels(d$pattern),train_n=as.numeric(table(tr$pattern)),test_n=as.numeric(table(te$pattern))),'pattern_counts')
  wc(data.frame(A_members=length(unique(a$participant_id)),B_members=nrow(b),A_only=length(setdiff(a$participant_id,b$participant_id)),B_ineligible=sum(!b$use_persistence)),'selection_audit')
  # Descriptive calibration by scheme: small groups can yield imprecise slopes.
  sc<-do.call(rbind,lapply(split(seq_len(nrow(te)),te$scheme),function(ii)do.call(rbind,lapply(c('M0','M1','M2'),function(m){p<-pred[ii,m];mt<-metric(te$y[ii],p);data.frame(scheme=as.character(te$scheme[ii[1]]),model=m,n=length(ii),events=sum(te$y[ii]),observed=mean(te$y[ii]),predicted=mean(p),t(mt))}))))
  wc(sc,'scheme_calibration')
  # Leave-one-cohort-out on ORIGINAL TRAINING MEMBERS ONLY.
  # No cohort fixed effect: the withheld level has no estimable coefficient.
  # Scheme fixed effects retained only if every held-out scheme occurs in each fitting sample.
  coh<-levels(droplevels(tr$batch));coverage<-sapply(coh,function(c)all(unique(as.character(tr$scheme[tr$batch==c]))%in%unique(as.character(tr$scheme[tr$batch!=c]))));stopifnot(all(coverage))
  gforms<-lapply(forms[c('M0','M1','Recent2','Pattern16')],function(f)update(f,.~.-batch));oo<-matrix(NA_real_,nrow(tr),length(gforms),dimnames=list(NULL,names(gforms)));foldrows<-list()
  for(k in seq_along(coh)){ii<-tr$batch==coh[k];for(m in names(gforms)){f<-glm(gforms[[m]],tr[!ii,],family=binomial());stopifnot(f$converged);pp<-predict(f,tr[ii,],type='response');stopifnot(!anyNA(pp));oo[ii,m]<-pp;foldrows[[length(foldrows)+1]]<-data.frame(cohort=coh[k],model=m,n=sum(ii),t(metric(tr$y[ii],pp)))};cat('Cohort',k,'of',length(coh),'complete\n');flush.console()}
  wc(do.call(rbind,foldrows),'cohort_fold_metrics');mm<-t(apply(oo,2,function(p)metric(tr$y,p)));wc(data.frame(model=rownames(mm),mm),'cohort_pooled_metrics')
  # Cohort-resampled intervals preserve within-cohort loss dependence. Descriptive conditional on OOF fits.
  gains<-(oo-tr$y)^2;set.seed(529125)
  cb<-replicate(2000,{cc<-sample(coh,length(coh),replace=TRUE);ii<-unlist(lapply(cc,function(c)which(tr$batch==c)));colMeans(gains[ii,c('M0','Recent2','Pattern16'),drop=FALSE]-gains[ii,'M1'])})
  wc(data.frame(comparator=c('M0','Recent2','Pattern16'),M1_Brier_gain=colMeans(gains[,c('M0','Recent2','Pattern16'),drop=FALSE]-gains[,'M1']),lower=apply(cb,1,quantile,.025),upper=apply(cb,1,quantile,.975)),'cohort_paired_comparisons')
  saveRDS(fits,file.path(out,'models.rds'));capture.output(sessionInfo(),file=file.path(out,'sessionInfo.txt'))
  invisible(NULL)
}

run_B1 <- function(data_directory, output_directory) {
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    stop('Install the required package first: install.packages("glmnet")')
  }
  for (filename in c("table_A_weekly.rds", "table_B_members.rds")) {
    if (!file.exists(file.path(data_directory, filename))) {
      stop(paste("Missing input file:", file.path(data_directory, filename),
                 "\nSet DATA_DIR to the folder containing both RDS files."))
    }
  }
  # Always recompute cross-validation rather than reuse previous cached results.
  old_resume <- Sys.getenv("B1_RESUME_CV", unset = NA_character_)
  on.exit({
    if (is.na(old_resume)) Sys.unsetenv("B1_RESUME_CV")
    else Sys.setenv(B1_RESUME_CV = old_resume)
  }, add = TRUE)
  Sys.unsetenv("B1_RESUME_CV")
  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  message("Part 1 of 3: original models and sensitivity analyses")
  run_original(data_directory, file.path(output_directory, "01_original"))
  message("Part 2 of 3: collinearity, regularization and missingness")
  run_supplement(data_directory, file.path(output_directory, "02_supplement"))
  message("Part 3 of 3: reparameterization, benchmarks and cohort validation")
  run_structure(data_directory, file.path(output_directory, "03_structure"))
  message("Complete. Results saved in: ", normalizePath(output_directory))
  invisible(NULL)
}

# Run all sections. In RStudio, the settings at the top are used.
if (!interactive()) {
  cli_args <- commandArgs(trailingOnly = TRUE)
  if (length(cli_args) >= 1L) DATA_DIR <- cli_args[1]
  if (length(cli_args) >= 2L) OUTPUT_DIR <- cli_args[2]
}
run_B1(DATA_DIR, OUTPUT_DIR)
