# Reserved-card academic-pattern check; all respondent records stay in ignored local/.
options(stringsAsFactors=FALSE,width=150)
.libPaths(c('renv/library/windows/R-4.4/x86_64-w64-mingw32',.libPaths()))
suppressPackageStartupMessages({library(arrow);library(jsonlite);library(splines)})
O<-'3. Output/paper_A_academic_conflict_2026_11_27';L<-file.path(O,'local')
phase<-if(length(commandArgs(TRUE)))commandArgs(TRUE)[1]else'point'
# Read reviewed helpers in a private environment without executing historical phases.
ee<-new.env();src<-readLines('2. Code/paper_A_author_revision/prediction.R',encoding='UTF-8')
eval(parse(text=src[1:(grep('^phase<-',src)-1)]),envir=ee)
cfg<-ee$make_config('B_random');o<-cfg$o;hist<-cfg$hist
csv<-function(d,n)write.csv(d,file.path(O,'tables',paste0(n,'.csv')),row.names=FALSE,na='')
wtab<-ee$wtab;clip<-ee$prob_clip
stopifnot(o$n==2520,nrow(o$z)==20160,sum(hist)==10080,all(table(o$z$i)==8))
o$F<-o$z$failed;o$C<-o$z$competence;o$FC<-o$F*o$C
academ<-cbind(F=o$F,C=o$C,FC=o$FC)
hsummary<-function(residual,off,hh){
 # Every teacher contributes exactly four history observations.
 agg<-function(x)as.numeric(rowsum(x[hh],o$z$i[hh],reorder=TRUE))/4
 f<-agg(o$F);c<-agg(o$C);fc<-agg(o$FC);H<-agg(residual)
 offmean<-agg(off);offsd<-sqrt(pmax(0,agg(off^2)-offmean^2))
 sf<-agg(o$F*residual)-f*H;sc<-agg(o$C*residual)-c*H
 list(H=H,SF=sf,SC=sc,count=as.integer(round(4*agg(o$z$y))),composition=cbind(meanF=f,meanC=c,meanFC=fc,meanOff=offmean,sdOff=offsd,varF=f*(1-f),varC=c*(1-c)))
}
pipeline<-function(hh,w=rep(1,o$n),models=0:5,save=FALSE){
 z<-o$z;rw<-w[z$i];losses<-array(0,c(o$n,4,length(models)),dimnames=list(NULL,c('brier_all','log_all','brier_conflict_sum','log_conflict_sum'),paste0('M',models)))
 countconf<-numeric(o$n);saved<-list();warnings<-character();rankdrops<-0L
 for(fold in 1:5){
  train<-z$fold!=fold;test<-!train;used<-train&rw>0
  np<-wtab(z$p[used],rw[used],o$profiles);sy<-wtab(z$p[used],rw[used]*z$y[used],o$profiles)
  denom<-np[z$p]-ifelse(train,rw,0);numer<-sy[z$p]-ifelse(train,rw*z$y,0)
  pref<-(numer+1)/(denom+2);stopifnot(all(pref>0&pref<1))
  off<-qlogis(pref);hs<-hsummary(z$y-pref,off,hh);H<-hs$H[z$i];SF<-hs$SF[z$i];SC<-hs$SC[z$i]
  tr<-train&!hh&rw>0;te<-test&!hh;y<-z$y[te];isconf<-o$F[te]!=o$C[te]
  countconf[as.integer(names(table(z$i[te]))) ]<-as.numeric(tapply(as.integer(isconf),z$i[te],sum))
  X<-o$X;comp<-hs$composition[z$i,,drop=FALSE]
  # Scaling learned solely from training targets; remove any constant columns.
  for(k in seq_len(ncol(comp))){mu<-weighted.mean(comp[tr,k],rw[tr]);ss<-sqrt(weighted.mean((comp[tr,k]-mu)^2,rw[tr]));if(ss>1e-10)comp[,k]<-(comp[,k]-mu)/ss else comp[,k]<-0}
  h_train<-H[tr];ns<-ns(h_train,df=3);hn<-predict(ns,H)
  flexible<-cbind(hn,do.call(cbind,lapply(1:3,function(k)hn*academ[,k])))
  countX<-model.matrix(~factor(hs$count[z$i],levels=0:4)) [,-1,drop=FALSE]
  flexible_count<-cbind(countX,do.call(cbind,lapply(1:3,function(k)countX*academ[,k])))
  criteria<-cbind(SF=SF,SC=SC,SF_F=SF*(o$F-.5),SC_C=SC*(o$C-.5))
  for(m in models){
   Z<-switch(as.character(m),'0'=X,'1'=cbind(X,H=H),'2'=cbind(X,comp,flexible),'3'=cbind(X,comp,flexible,criteria),'4'=cbind(X,comp,flexible_count),'5'=cbind(X,comp,flexible_count,criteria))
   fit<-withCallingHandlers(glm.fit(Z[tr,,drop=FALSE],z$y[tr],weights=rw[tr]/4,offset=off[tr],family=binomial(),control=glm.control(maxit=60,epsilon=1e-8)),warning=function(e){warnings<<-c(warnings,conditionMessage(e));invokeRestart('muffleWarning')})
   if(!isTRUE(fit$converged))stop('Calibration failed model ',m,' fold ',fold)
   b<-fit$coefficients;rankdrops<-rankdrops+sum(is.na(b));b[is.na(b)]<-0;stopifnot(all(is.finite(b)))
   p<-clip(plogis(off[te]+as.numeric(Z[te,,drop=FALSE]%*%b)))
   br<-(y-p)^2;ll<--(y*log(p)+(1-y)*log1p(-p))
   sums<-rowsum(cbind(br/4,ll/4,br*isconf,ll*isconf),z$i[te],reorder=TRUE)
   losses[as.integer(rownames(sums)),,paste0('M',m)]<-sums
   if(save)saved[[length(saved)+1]]<-data.frame(i=z$i[te],position=z$position[te],profile=z$profile[te],fc=paste0(o$F[te],o$C[te]),y=y,model=paste0('M',m),p=p,fold=fold)
  }
 }
 stats<-do.call(rbind,lapply(models,function(m){a<-losses[,,paste0('M',m)];v<-colSums(a*w);data.frame(model=paste0('M',m),brier=v[1]/sum(w),logloss=v[2]/sum(w),brier_conflict=v[3]/sum(countconf*w),logloss_conflict=v[4]/sum(countconf*w))}))
 list(stats=stats,losses=losses,conflict_counts=countconf,rank_drops=rankdrops,other_warnings=sum(!grepl('non-integer',warnings,fixed=TRUE)),weight_warnings=sum(grepl('non-integer',warnings,fixed=TRUE)),predictions=if(save)do.call(rbind,saved)else NULL)
}
gains<-function(s){
 metrics<-c('brier','logloss','brier_conflict','logloss_conflict');out<-numeric()
 for(pair in list(c('M2','M3'),c('M4','M5')))for(k in metrics)out[paste(pair[1],pair[2],k,sep='__')]<-s[s$model==pair[1],k]-s[s$model==pair[2],k]
 out
}
if(phase=='point'){
 p<-pipeline(hist,save=TRUE);stopifnot(p$other_warnings==0)
 prior<-ee$pipeline(o,hist);stopifnot(max(abs(as.numeric(p$stats[p$stats$model=='M0',c('brier','logloss')])-prior$stats[c('brier_base','log_base')]))<1e-11,max(abs(as.numeric(p$stats[p$stats$model=='M1',c('brier','logloss')])-prior$stats[c('brier_history','log_history')]))<1e-11)
 csv(p$stats,'prediction_primary');saveRDS(p,file.path(L,'prediction_primary.rds'))
 audit<-list();partition<-list()
 for(k in 1:20){h<-ee$split_history(o,261025+k);a<-if(identical(h,hist))p else pipeline(h,models=2:5);partition[[k]]<-data.frame(partition=k,seed=261025+k,as.list(gains(a$stats)));audit[[k]]<-data.frame(partition=k,rank_drops=a$rank_drops,other_warnings=a$other_warnings);message('Partition ',k,'/20')}
 csv(do.call(rbind,partition),'prediction_partitions');csv(do.call(rbind,audit),'prediction_partition_audit')
 horder<-ee$split_history(o,261026,TRUE);ordered<-pipeline(horder,models=2:5,save=TRUE);csv(ordered$stats,'prediction_ordered');saveRDS(ordered,file.path(L,'prediction_ordered.rds'))
 # Support describes histories; no target outcomes enter summaries or features.
 mf<-as.numeric(rowsum(o$F[hist],o$z$i[hist],reorder=TRUE))/4;mc<-as.numeric(rowsum(o$C[hist],o$z$i[hist],reorder=TRUE))/4
 csv(data.frame(history_support=c('failed_varies','competence_varies','both_vary','neither_varies'),teachers=c(sum(mf>0&mf<1),sum(mc>0&mc<1),sum(mf>0&mf<1&mc>0&mc<1),sum((mf==0|mf==1)&(mc==0|mc==1)))),'history_support')
 write_json(list(teachers=o$n,folds=5,history=sum(hist),targets=sum(!hist),primary_seed=261026,fold_seed=261025,legacy_reproduction_max_error=max(abs(c(p$stats$brier[1:2]-prior$stats[c('brier_base','brier_history')],p$stats$logloss[1:2]-prior$stats[c('log_base','log_history')]))),primary_rank_drops=p$rank_drops,primary_other_warnings=p$other_warnings,ordered_rank_drops=ordered$rank_drops,ordered_other_warnings=ordered$other_warnings,models=list(M0='original profile-offset + assignment/set/stage',M1='M0 + general history H',M2='M0 + flexible spline(H) x academic category + history composition/risk',M3='M2 + academic history covariances and own-attribute interactions',M4='M0 + factor(history retention count) x academic category + history composition/risk',M5='M4 + academic history covariances and own-attribute interactions'),input_md5=unname(tools::md5sum('3. Output/paper_A_author_revision/local/scenario_Main.rds'))),file.path(O,'prediction_diagnostics.json'),pretty=TRUE,auto_unbox=TRUE)
 print(p$stats);print(gains(p$stats));quit(save='no')
}
if(phase=='bootstrap'){
 B<-399L;path<-file.path(L,'prediction_bootstrap.rds');draws<-if(file.exists(path))readRDS(path)else list()
 codehash<-unname(tools::md5sum('2. Code/paper_A_academic_conflict/prediction.R'));fp<-file.path(L,'bootstrap_code_hash.txt')
 if(file.exists(fp))stopifnot(readLines(fp)==codehash)else writeLines(codehash,fp)
 one<-function(b){set.seed(26112800+b);w<-tabulate(sample.int(o$n,replace=TRUE),nbins=o$n);a<-pipeline(hist,w,models=2:5);list(gains=gains(a$stats),rank_drops=a$rank_drops,other_warnings=a$other_warnings)}
 cl<-parallel::makeCluster(4,rscript_args='--vanilla');parallel::clusterExport(cl,c('o','hist','academ','pipeline','hsummary','wtab','clip','gains','one'),envir=environment());parallel::clusterEvalQ(cl,library(splines))
 todo<-setdiff(1:B,seq_along(draws))
 if(length(todo))for(start in seq(1,length(todo),by=20)){ix<-todo[start:min(start+19,length(todo))];a<-parallel::parLapply(cl,ix,one);for(j in seq_along(ix))draws[[ix[j]]]<-a[[j]];saveRDS(draws,path);message('Bootstrap ',length(draws),'/',B)}
 parallel::stopCluster(cl)
 M<-do.call(rbind,lapply(draws,`[[`,'gains'));p<-readRDS(file.path(L,'prediction_primary.rds'));est<-gains(p$stats)
 stopifnot(nrow(M)==B,all(is.finite(M)),all(vapply(draws,function(d)d$other_warnings==0,logical(1))))
 csv(data.frame(comparison=names(est),gain=as.numeric(est),se=apply(M,2,sd),lo=apply(M,2,quantile,.025),hi=apply(M,2,quantile,.975),draws=B),'prediction_bootstrap')
 csv(data.frame(draw=1:B,rank_drops=vapply(draws,`[[`,numeric(1),'rank_drops'),other_warnings=vapply(draws,`[[`,numeric(1),'other_warnings')),'prediction_bootstrap_audit')
 print(read.csv(file.path(O,'tables/prediction_bootstrap.csv')))
}
