# Additional exploratory analyses; official inputs and manuscripts are read-only.
options(stringsAsFactors=FALSE,width=150)
.libPaths(c('renv/library/windows/R-4.4/x86_64-w64-mingw32',.libPaths()))
suppressPackageStartupMessages({library(fixest);library(jsonlite)})
O<-'3. Output/paper_A_academic_conflict_2026_11_27'
for(p in c('tables','local','logs','figures'))dir.create(file.path(O,p),recursive=TRUE,showWarnings=FALSE)
csv<-function(d,n)write.csv(d,file.path(O,'tables',paste0(n,'.csv')),row.names=FALSE,na='')
main<-readRDS('3. Output/paper_A_author_revision/local/scenario_Main.rds')
z<-as.data.frame(main$long);t<-as.data.frame(main$t);cc<-as.data.frame(main$common)
stopifnot(nrow(t)==2520,nrow(z)==20160,nrow(cc)==2164,all(table(z$id)==8),!anyDuplicated(z[,c('id','profile')]))
attrs<-c('male','background','failed','competence','absent','disruptive')
z$u<-apply(z[,c('male','background','absent','disruptive')],1,paste0,collapse='')
z$fc<-paste0(z$failed,z$competence)
d<-unique(z[,c('profile',attrs,'u','fc')]);support<-names(which(tapply(d$fc,d$u,function(x)length(unique(x)))==4))
stopifnot(length(support)==12,sum(d$u%in%support)==48)
q<-z[z$u%in%support,];lev<-c('00','01','10','11');keys<-as.vector(outer(sort(support),lev,paste,sep='_'))
ids<-sort(unique(q$id));ii<-match(q$id,ids);kk<-match(paste(q$u,q$fc,sep='_'),keys)
N<-Y<-matrix(0,length(ids),48);N[cbind(ii,kk)]<-1;Y[cbind(ii,kk)]<-q$y
stages<-as.character(t$level[match(ids,t$id)])
stat<-function(w,ix=rep(TRUE,length(ids))){
 w<-w*ix;n<-as.numeric(crossprod(w,N));r<-as.numeric(crossprod(w,Y));stopifnot(all(n>1))
 c(colMeans(matrix(r/n,12)),colMeans(matrix(2*r*(n-r)/(n*(n-1)),12)))
}
point<-stat(rep(1,length(ids)));set.seed(26112701);B<-1999L
all_draws<-t(replicate(B,{
 w<-tabulate(sample.int(length(ids),replace=TRUE),nbins=length(ids))
 c(stat(w),stat(w,stages=='Primary'),stat(w,stages=='Secondary'))
}))
draws<-all_draws[,1:8]
old<-read.csv('3. Output/paper_A_author_revision/tables/standardized_profiles.csv')
stopifnot(max(abs(point-old$estimate))<1e-12)
csv(data.frame(metric=rep(c('rate','disagreement'),each=4),academic_cell=rep(lev,2),estimate=point,se=apply(draws,2,sd),lo=apply(draws,2,quantile,.025),hi=apply(draws,2,quantile,.975),teachers=length(ids),decisions=nrow(q)),'common_support')
C<-rbind(discordant_minus_concordant=c(0,0,0,0,-.5,.5,.5,-.5),failed_only_minus_competence_only=c(0,0,0,0,0,-1,1,0))
delta<-as.numeric(C%*%point);ds<-draws%*%t(C);se<-apply(ds,2,sd)
p<-2*pnorm(-abs(delta/se))
csv(data.frame(contrast=rownames(C),estimate=delta,se=se,lo=apply(ds,2,quantile,.025),hi=apply(ds,2,quantile,.975),p=p,p_holm=p.adjust(p,'holm'),draws=B),'disagreement_contrasts')
# Uniform support by stage, with identical profile weights.
stagepoint<-do.call(rbind,lapply(c('Primary','Secondary'),function(g){v<-stat(rep(1,length(ids)),stages==g);b<-all_draws[,if(g=='Primary')9:16 else 17:24];data.frame(stage=g,metric=rep(c('rate','disagreement'),each=4),academic_cell=rep(lev,2),estimate=v,se=apply(b,2,sd),lo=apply(b,2,quantile,.025),hi=apply(b,2,quantile,.975),teachers=sum(stages==g))}))
csv(stagepoint,'stage_standardized')
profile_counts<-aggregate(y~profile+level,data=z,FUN=function(y)c(n=length(y),retentions=sum(y)))
profile_counts<-data.frame(profile=profile_counts$profile,stage=profile_counts$level,teachers=profile_counts$y[,'n'],retentions=profile_counts$y[,'retentions'])
profile_counts<-merge(profile_counts,d[,c('profile',attrs,'u','fc')],by='profile')
csv(profile_counts,'profile_stage_counts')

# Moderation models: teacher and full six-attribute-profile effects.
scales<-c(experience=sd(cc$experiencia),resources=sd(cc$resources_excess),age=sd(cc$edad))
csv(data.frame(variable=names(scales),sd=unname(scales)),'moderator_scales')
prepare<-function(data){
 ix<-match(data$id,t$id);data$stage<-as.numeric(t$level[ix]=='Secondary')
 data$experience<-(t$experiencia[ix]-mean(cc$experiencia))/scales['experience']
 data$resources<-(t$resources_excess[ix]-mean(cc$resources_excess))/scales['resources']
 data$age<-(t$edad[ix]-mean(cc$edad))/scales['age']
 data$FC<-data$failed*data$competence
 for(m in c('stage','experience','resources','age'))for(a in c('F','C','FC'))data[[paste(m,a,sep='_')]]<-data[[m]]*data[[c(F='failed',C='competence',FC='FC')[a]]]
 data
}
zz<-prepare(z);common<-zz[zz$id%in%cc$id,];stopifnot(nrow(common)==17312,!anyNA(common[,c('stage','experience','resources','age')]))
rows<-tests<-fits<-list()
run_model<-function(data,mods,label){
 terms<-unlist(lapply(mods,function(m)paste(m,c('F','C','FC'),sep='_')))
 form<-as.formula(paste('y ~',paste(terms,collapse='+'),'| id + profile'))
 fit<-feols(form,data=data,vcov=~id,notes=FALSE,ssc=ssc(K.adj=TRUE,K.fixef='nonnested',G.adj=TRUE,G.df='min',t.df='min'))
 stopifnot(length(coef(fit))==length(terms),all(is.finite(coef(fit))))
 b<-coef(fit);V<-vcov(fit);G<-length(unique(data$id));df<-G-1L
 for(m in setdiff(mods,'age')){
  nm<-paste(m,c('F','C','FC'),sep='_');v<-b[nm];vv<-V[nm,nm,drop=FALSE]
  stopifnot(min(eigen(vv,symmetric=TRUE,only.values=TRUE)$values)>0)
  for(k in 1:3){est<-v[k];s<-sqrt(vv[k,k]);rows[[length(rows)+1]]<<-data.frame(model=label,moderator=m,term=c('F','C','FC')[k],estimate=unname(est),se=s,lo=est-qt(.975,df)*s,hi=est+qt(.975,df)*s,p=2*pt(-abs(est/s),df),teachers=G,decisions=nobs(fit))}
  a<-c(1,-1,0);est<-sum(a*v);s<-sqrt(as.numeric(t(a)%*%vv%*%a));wald<-as.numeric(t(v)%*%solve(vv,v))/3
  tests[[length(tests)+1]]<<-data.frame(model=label,moderator=m,test='relative_F_vs_C',estimate=est,se=s,lo=est-qt(.975,df)*s,hi=est+qt(.975,df)*s,p=2*pt(-abs(est/s),df),teachers=G,decisions=nobs(fit))
  tests[[length(tests)+1]]<<-data.frame(model=label,moderator=m,test='joint_3_terms',estimate=NA,se=NA,lo=NA,hi=NA,p=pf(wald,3,df,lower.tail=FALSE),teachers=G,decisions=nobs(fit))
 }
 fits[[label]]<<-fit
}
mods<-c('stage','experience','resources')
for(m in mods)run_model(common,m,paste0('separate_',m))
run_model(common,mods,'joint')
run_model(common,c(mods,'age'),'joint_age')
run_model(zz,'stage','stage_Main2520')
for(m in mods)run_model(common[common$u%in%support,],m,paste0('support_',m))
for(m in mods)run_model(common[!common$collision,],m,paste0('nonshared_',m))
tab<-do.call(rbind,rows);testtab<-do.call(rbind,tests)
family<-function(x)ifelse(grepl('^separate_',x),'primary_separate',ifelse(grepl('^support_',x),'sensitivity_support',ifelse(grepl('^nonshared_',x),'sensitivity_nonshared',x)))
testtab$family<-family(testtab$model);testtab$p_holm<-ave(testtab$p,testtab$family,FUN=function(p)p.adjust(p,'holm'))
tab$family<-family(tab$model);tab$p_holm_components<-ave(tab$p,tab$family,FUN=function(p)p.adjust(p,'holm'))
csv(tab,'moderator_coefficients');csv(testtab,'moderator_tests')
saveRDS(fits,file.path(O,'local/moderator_fits.rds'))
write_json(list(status='executed',main_teachers=nrow(t),main_decisions=nrow(z),common_teachers=nrow(cc),common_decisions=nrow(common),support_profiles=48,support_configurations=12,support_decisions=nrow(q),existing_standardization_max_error=max(abs(point-old$estimate)),standardization_draws=B,cluster='teacher',primary_moderation_family='six tests: three direct contrasts and three omnibus Wald',input_md5=unname(tools::md5sum('3. Output/paper_A_author_revision/local/scenario_Main.rds')),code_md5=unname(tools::md5sum('2. Code/paper_A_academic_conflict/analysis.R'))),file.path(O,'diagnostics.json'),pretty=TRUE,auto_unbox=TRUE)
capture.output(sessionInfo(),file=file.path(O,'R_session.txt'))
print(testtab[testtab$family%in%c('primary_separate','joint_age'),]);print(read.csv(file.path(O,'tables/disagreement_contrasts.csv')))
