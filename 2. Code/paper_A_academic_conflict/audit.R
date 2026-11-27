# Scientific implementation checks and observed-stage predictive sensitivity.
options(stringsAsFactors=FALSE)
.libPaths(c('renv/library/windows/R-4.4/x86_64-w64-mingw32',.libPaths()))
p<-readLines('2. Code/paper_A_academic_conflict/prediction.R',encoding='UTF-8')
eval(parse(text=p[1:(grep("^if\\(phase=='point'",p)-1)]))
original<-readRDS(file.path(L,'prediction_primary.rds'))
# Focal external teachers' reserved outcomes must have no effect on their predictions.
oldy<-o$z$y;target<-o$z$fold==1&!hist;o$z$y[target]<-1-oldy[target]
altered<-pipeline(hist,models=c(3,5),save=TRUE);o$z$y<-oldy
a<-original$predictions;b<-altered$predictions
a<-a[a$fold==1&a$model%in%c('M3','M5'),];b<-b[b$fold==1,]
a<-a[order(a$model,a$i,a$position),];b<-b[order(b$model,b$i,b$position),]
rownames(a)<-rownames(b)<-NULL
stopifnot(identical(a[,c('i','position','model')],b[,c('i','position','model')]),max(abs(a$p-b$p))<1e-12)
leakerror<-max(abs(a$p-b$p))
# Ancillary check prompted by stage moderation: known teaching stage may itself
# predict academic criteria. Enter its three academic interactions in both predictors.
sec<-as.numeric(as.character(o$z$stage)=='Secondary')
stopifnot(sum(sec)==9920)
o$X<-cbind(o$X,stageF=sec*o$F,stageC=sec*o$C,stageFC=sec*o$FC)
stage<-pipeline(hist,models=2:5);csv(stage$stats,'prediction_stage_criteria')
ordered<-pipeline(ee$split_history(o,261026,TRUE),models=2:5);csv(ordered$stats,'prediction_stage_criteria_ordered')
partition<-read.csv(file.path(O,'tables/prediction_partitions.csv'),check.names=FALSE)
summary<-do.call(rbind,lapply(setdiff(names(partition),c('partition','seed')),function(v)data.frame(comparison=v,min=min(partition[[v]]),median=median(partition[[v]]),max=max(partition[[v]]),positive=sum(partition[[v]]>0),partitions=nrow(partition))))
csv(summary,'prediction_partition_summary')
di<-read_json(file.path(O,'diagnostics.json'),simplifyVector=TRUE)
counts<-read.csv(file.path(O,'tables/profile_stage_counts.csv'))
stopifnot(sum(counts$teachers)==20160,nrow(counts)==112,min(counts$teachers)>1)
write_json(list(status='PASS',reserved_outcome_flip_prediction_max_error=leakerror,flipped_targets=sum(target),primary_legacy_reproduction_error=read_json(file.path(O,'prediction_diagnostics.json'),simplifyVector=TRUE)$legacy_reproduction_max_error,profile_stage_cells=nrow(counts),profile_stage_min_n=min(counts$teachers),stage_sensitivity_rank_drops=stage$rank_drops,stage_sensitivity_other_warnings=stage$other_warnings,ordered_sensitivity_rank_drops=ordered$rank_drops,ordered_sensitivity_other_warnings=ordered$other_warnings,partitions_positive=as.list(setNames(summary$positive,summary$comparison)),sample_assertions=di[c('main_teachers','main_decisions','common_teachers','common_decisions')]),file.path(O,'verification.json'),pretty=TRUE,auto_unbox=TRUE)
print(stage$stats);print(gains(stage$stats));print(summary)
