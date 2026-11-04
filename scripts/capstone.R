#!/usr/bin/env Rscript
suppressPackageStartupMessages({library(quanteda);library(quanteda.textstats);library(tidyverse);library(patchwork)})
args <- commandArgs(FALSE); sf <- sub('^--file=', '', args[grepl('^--file=',args)])
root <- normalizePath(file.path(dirname(sf),'..')); setwd(root)
dir.create('results/figures',recursive=TRUE,showWarnings=FALSE)
dir.create('results/tables',recursive=TRUE,showWarnings=FALSE)
dir.create('results/diagnostics',recursive=TRUE,showWarnings=FALSE)
seed <- 20261104L; set.seed(seed)
source <- read_csv('data/Matched_Full_BERT_Results_Final.csv',show_col_types=FALSE)
stopifnot(nrow(source)==86L, !anyDuplicated(source$IG_URL),all(!is.na(source$Full_Content_IG)),all(!is.na(source$Full_Content_YT)))
media_order <- c('Associated Press','USA TODAY','CNN','Newsmax')
pal <- c('Associated Press'='#0072B2','USA TODAY'='#009E73','CNN'='#B77900','Newsmax'='#CC79A7')
pairs <- source %>% mutate(Pair_ID=sprintf('PAIR_%03d',row_number()),
  Date=as.Date(substr(IG_Time,1,10)),
  Period=if_else(Date>=as.Date('2026-01-07') & Date<as.Date('2026-01-15'),'Event','Baseline'))
# Retain the original sentence-substring partition so the four requested fixes
# do not silently replace the overlap extraction algorithm. This partition is
# NOT the upstream eight-consecutive-word pair-selection algorithm.
pieces <- map_dfr(seq_len(nrow(pairs)),function(i){
 r<-pairs[i,]; ss<-str_trim(unlist(strsplit(r$Full_Content_IG,'[.!?\n]')));ss<-ss[ss!='']
 clean<-function(x)str_replace_all(tolower(x),'[[:punct:]]','')
 ov<-vapply(ss,function(x)str_detect(clean(r$Full_Content_YT),fixed(clean(x))),logical(1))
 tibble(Pair_ID=r$Pair_ID,Media=r$Media,Date=r$Date,Period=r$Period,YT_URL=r$YT_URL,
  Text_Type=c('YT_Overall','IG_Overall','IG_Overlap','IG_Original'),
  Content=c(r$Full_Content_YT,r$Full_Content_IG,paste(ss[ov],collapse=' '),paste(ss[!ov],collapse=' ')))
})
# One tokenization and denominator for all corrected figures/tests.
# Retain the original positive+negative LSD2015 categories. Negation categories
# are not added in this repair; dictionary validity remains a separate question.
toks<-tokens(pieces$Content,remove_punct=TRUE,remove_symbols=TRUE,remove_numbers=TRUE) %>% tokens_tolower()
den<-ntoken(toks)
hits<-dfm(tokens_lookup(toks,dictionary=data_dictionary_LSD2015))
pos<-as.numeric(hits[,'positive']);neg<-as.numeric(hits[,'negative'])
lex<-textstat_lexdiv(toks,measure='TTR')
metrics<-pieces %>% mutate(Tokens=den,Positive=pos,Negative=neg,
 Intensity=if_else(den>0,(pos+neg)/den,NA_real_),
 Net_Sentiment=if_else(den>0,(pos-neg)/den,NA_real_),TTR=lex$TTR)
stopifnot(nrow(metrics)==344L,all(metrics$Intensity>=0 | is.na(metrics$Intensity)))
write_csv(metrics,'results/diagnostics/text_metrics_corrected.csv')
write_csv(metrics %>% filter(Tokens==0),'results/diagnostics/empty_components.csv')
write_csv(pairs %>% count(YT_URL,Media) %>% filter(n>1),'results/diagnostics/reused_youtube_sources.csv')
write_csv(pairs %>% count(Media,Period),'results/tables/event_sample_counts.csv')
base_theme<-theme_classic(base_size=12,base_family='serif')+theme(
 plot.title=element_text(face='bold',size=15),plot.subtitle=element_text(size=10,color='#444444'),
 plot.caption=element_text(size=9,hjust=0,lineheight=1.15),strip.background=element_blank(),
 strip.text=element_text(face='bold'),legend.position='bottom',plot.margin=margin(12,16,12,12))
saveplot<-function(plot,name,w,h){
 ggsave(paste0('results/figures/',name,'.png'),plot,width=w,height=h,dpi=300,bg='white',device=ragg::agg_png)
 ggsave(paste0('results/figures/',name,'.pdf'),plot,width=w,height=h,device=grDevices::pdf,bg='white',useDingbats=FALSE)
}
paired<-function(a,b,label){
 ok<-is.finite(a)&is.finite(b);a<-a[ok];b<-b[ok];tt<-t.test(a,b,paired=TRUE)
 tibble(Comparison=label,N=length(a),Mean_IG=mean(a),Mean_YT=mean(b),Mean_Diff=mean(a-b),
  Diff_Percentage_Points=100*mean(a-b),CI_Lower=tt$conf.int[1],CI_Upper=tt$conf.int[2],
  t=unname(tt$statistic),df=unname(tt$parameter),p=tt$p.value,dz=mean(a-b)/sd(a-b))
}
wide<-metrics %>% select(Pair_ID,Media,YT_URL,Text_Type,Intensity) %>% pivot_wider(names_from=Text_Type,values_from=Intensity)
fig2stats<-paired(wide$IG_Overall,wide$YT_Overall,'Corrected full Reel vs source YouTube')
# Explicitly reproduce the published script's testing preprocessing.
raw_toks<-tokens(pieces$Content); raw_hits<-dfm(tokens_lookup(raw_toks,dictionary=data_dictionary_LSD2015))
legacy_int<-as.numeric((raw_hits[,'positive']+raw_hits[,'negative'])/ntoken(corpus(pieces$Content)))
# Re-create only the original IG-Original, IG-Overlap, YT-Overall rows. Empty
# components have intensity zero under the published +1 convention in plot,
# and may be NaN in the original test; mean(...,na.rm=TRUE) handles the latter.
oldwide<-pieces %>% mutate(Legacy_Intensity=legacy_int) %>%
 filter(Text_Type!='IG_Overall') %>% select(Pair_ID,Text_Type,Legacy_Intensity) %>%
 pivot_wider(names_from=Text_Type,values_from=Legacy_Intensity) %>%
 mutate(IG_Component_Mean=rowMeans(cbind(IG_Overlap,IG_Original),na.rm=TRUE))
legacy_stats<-paired(oldwide$IG_Component_Mean,oldwide$YT_Overall,'Original script: unweighted component mean and legacy tokens')
weight_fix_only<-pieces %>% mutate(Legacy_Intensity=legacy_int) %>%
 filter(Text_Type%in%c('YT_Overall','IG_Overall')) %>% select(Pair_ID,Text_Type,Legacy_Intensity) %>%
 pivot_wider(names_from=Text_Type,values_from=Legacy_Intensity)
write_csv(bind_rows(legacy_stats,
 paired(oldwide$IG_Overlap,oldwide$YT_Overall,"Original script: overlap vs source and legacy tokens"),
 paired(weight_fix_only$IG_Overall,weight_fix_only$YT_Overall,'Full-text fix only; legacy tokens'),fig2stats,
 paired(wide$IG_Overlap,wide$YT_Overall,'Corrected overlap vs source YouTube (secondary)')),
 'results/tables/Figure2A_paired_tests.csv')
# Source-cluster bootstrap acknowledges 86 pairs derive from 84 source videos.
cluster_boot<-function(d){u<-unique(d$YT_URL);replicate(2000,{ids<-sample(u,length(u),replace=TRUE);v<-unlist(lapply(ids,function(id)d$Diff[d$YT_URL==id]));mean(v)})}
diffdata<-wide %>% transmute(Pair_ID,Media,YT_URL,Diff=IG_Overall-YT_Overall)
bs<-cluster_boot(diffdata)
write_csv(tibble(Comparison='Source-cluster bootstrap: full IG minus full YT',Clusters=n_distinct(diffdata$YT_URL),
 B=length(bs),Mean_Diff=mean(diffdata$Diff),CI_Lower=unname(quantile(bs,.025)),CI_Upper=unname(quantile(bs,.975))),
 'results/tables/Figure2A_cluster_bootstrap.csv')
write_csv(paired(wide$IG_Overall[wide$Media!='Newsmax'],wide$YT_Overall[wide$Media!='Newsmax'],'Without Newsmax: descriptive sensitivity'),
 'results/tables/Figure2A_without_newsmax.csv')
plot2<-metrics %>% filter(Text_Type%in%c('YT_Overall','IG_Overall')) %>%
 mutate(Media=factor(Media,levels=media_order),Stage=factor(Text_Type,levels=c('YT_Overall','IG_Overall'),labels=c('YouTube','Instagram')))
p2<-ggplot(plot2,aes(Stage,100*Intensity,group=Pair_ID,color=Media))+
 geom_line(alpha=.30,linewidth=.45)+geom_point(alpha=.55,size=1.3)+
 stat_summary(aes(group=1),fun=mean,geom='line',color='black',linewidth=.9)+
 stat_summary(aes(group=1),fun=mean,geom='point',color='black',size=2.4)+
 facet_wrap(~Media,nrow=1)+scale_color_manual(values=pal)+base_theme+theme(legend.position='none')+
 labs(title='Figure 2A. Sentiment intensity: complete YouTube videos and Instagram Reels',
 subtitle=sprintf('86 matched pairs | paired mean difference = %.2f percentage points; 95%% CI [%.2f, %.2f]; p = %.4g',
  100*fig2stats$Mean_Diff,100*fig2stats$CI_Lower,100*fig2stats$CI_Upper,fig2stats$p),
 x=NULL,y='Sentiment-bearing tokens (%)',caption='Complete transcripts; one tokenization and denominator across platforms. Black marks show outlet means.\nPaired-test inference treats pairs as independent; see source-cluster bootstrap sensitivity (84 source videos).')
saveplot(p2,'Figure2A_corrected',12,5.4)
write_csv(plot2 %>% select(-Content),'results/diagnostics/Figure2A_plot_data.csv')
# Figure 3: IG_Overall is a real full-Reel metric, never renamed YouTube data.
win<-metrics %>% filter(Text_Type!='YT_Overall')
win_stats<-win %>% group_by(Media,Text_Type) %>% summarise(
 N_Base=sum(Period=='Baseline'&is.finite(Intensity)),N_Event=sum(Period=='Event'&is.finite(Intensity)),
 Int_Base=mean(Intensity[Period=='Baseline'],na.rm=TRUE),Int_Event=mean(Intensity[Period=='Event'],na.rm=TRUE),
 TTR_Base=mean(TTR[Period=='Baseline'],na.rm=TRUE),TTR_Event=mean(TTR[Period=='Event'],na.rm=TRUE),.groups='drop') %>%
 mutate(Delta_Intensity=Int_Event-Int_Base,Delta_TTR=TTR_Event-TTR_Base)
write_csv(win_stats,'results/tables/Figure3_event_changes.csv')
welch_row<-function(d,val){a<-d[[val]][d$Period=='Event'];b<-d[[val]][d$Period=='Baseline'];
 a<-a[is.finite(a)];b<-b[is.finite(b)];if(length(a)<2||length(b)<2)return(tibble(Measure=val,N_Base=length(b),N_Event=length(a),Mean_Base=mean(b),Mean_Event=mean(a),Difference=mean(a)-mean(b),CI_Lower=NA_real_,CI_Upper=NA_real_,t=NA_real_,df=NA_real_,p=NA_real_));
 tt<-t.test(a,b,var.equal=FALSE);tibble(Measure=val,N_Base=length(b),N_Event=length(a),Mean_Base=mean(b),Mean_Event=mean(a),Difference=mean(a)-mean(b),CI_Lower=tt$conf.int[1],CI_Upper=tt$conf.int[2],t=unname(tt$statistic),df=unname(tt$parameter),p=tt$p.value)}
win_tests<-win %>% group_by(Media,Text_Type) %>% group_modify(~bind_rows(welch_row(.x,'Intensity'),welch_row(.x,'TTR'))) %>%
 ungroup() %>% mutate(p_holm=p.adjust(p,method='holm'))
write_csv(win_tests,'results/tables/Figure3_outlet_welch_tests.csv')
pooled<-win %>% group_by(Text_Type) %>% group_modify(~bind_rows(welch_row(.x,'Intensity'),welch_row(.x,'TTR'))) %>% ungroup()
write_csv(pooled,'results/tables/TableA3_corrected_pooled.csv')
make_heat<-function(v,title,filllab,mult=1){dd<-win_stats %>% mutate(Media=factor(Media,levels=rev(media_order)),
 Component=factor(Text_Type,levels=c('IG_Original','IG_Overall','IG_Overlap'),labels=c('Original\ncomponent','Complete\nReel','Overlap\ncomponent')),Value=.data[[v]]*mult)
 ggplot(dd,aes(Component,Media,fill=Value))+geom_tile(color='white',linewidth=1)+
 geom_text(aes(label=ifelse(is.finite(Value),sprintf('%+.3f',Value),'NA')),size=3.6)+
 scale_fill_gradient2(low='#6197C4',mid='white',high='#E3A06B',midpoint=0,na.value='grey90')+
 scale_y_discrete(drop=FALSE)+base_theme+theme(axis.line=element_blank(),axis.ticks=element_blank(),legend.position='bottom')+
 labs(title=title,x=NULL,y=NULL,fill=filllab)}
p3<-make_heat('Delta_Intensity','A. Change in sentiment intensity','Percentage points',100)+
 make_heat('Delta_TTR','B. Change in lexical diversity','TTR difference')+
 plot_layout(ncol=2)+plot_annotation(title='Figure 3. Instagram content during the event window versus baseline',
 caption='Event: January 7-14, 2026 (UTC Instagram posting date; eight calendar dates). Baseline: all other sample dates.\nCells show event mean minus baseline mean; empty components are excluded, not treated as zero. Descriptive changes; see separate tests.',theme=base_theme)
saveplot(p3,'Figure3_corrected',11,6.2)
# Figure 5: y is actual complete IG text. Exclude absent components, report n.
fig5data<-metrics %>% select(Pair_ID,Media,Text_Type,Intensity,Tokens) %>%
 pivot_wider(names_from=Text_Type,values_from=c(Intensity,Tokens)) %>%
 filter(Tokens_IG_Original>0,Tokens_IG_Overlap>0) %>%
 select(Pair_ID,Media,Full=Intensity_IG_Overall,Overlap=Intensity_IG_Overlap,Original=Intensity_IG_Original) %>%
 pivot_longer(c(Original,Overlap),names_to='Component',values_to='Component_Intensity') %>% filter(is.finite(Component_Intensity),is.finite(Full))
corstats<-fig5data %>% group_by(Media,Component) %>% group_modify(~{tt<-cor.test(.x$Component_Intensity,.x$Full);tibble(N=nrow(.x),Pearson_r=unname(tt$estimate),CI_Lower=tt$conf.int[1],CI_Upper=tt$conf.int[2],p=tt$p.value)}) %>% ungroup() %>% mutate(p_holm=p.adjust(p,method='holm'))
write_csv(corstats,'results/tables/Figure5_correlations.csv');write_csv(fig5data,'results/diagnostics/Figure5_plot_data.csv')
p5<-ggplot(fig5data %>% mutate(Media=factor(Media,levels=media_order)),aes(100*Component_Intensity,100*Full,color=Component,shape=Component))+
 geom_point(alpha=.55,size=1.8)+geom_smooth(aes(linetype=Component),method='lm',formula=y~x,se=TRUE,alpha=.10,linewidth=.75)+
 facet_wrap(~Media,nrow=1)+scale_color_manual(values=c('Original'='#D55E00','Overlap'='#0072B2'))+base_theme+
 labs(title='Figure 5. Component and complete-Reel sentiment intensity',
 x='Component sentiment-bearing tokens (%)',y='Complete Reel sentiment-bearing tokens (%)',
 caption='Only pairs with both nonempty components. Lines are linear fits with 95% confidence bands.\nComponents are parts of the complete Reel: correlations are descriptive and do not identify causal contributions.')
saveplot(p5,'Figure5_corrected',12,5.6)
# Machine-readable invariants and a small, genuinely diagnostic boundary test.
stopifnot(all(metrics$Tokens>=0),all(!is.na(pairs$Period)),all(win$Text_Type!='YT_Overall'))
stopifnot(all.equal(mean(c(1/100,81/900)),.05)==TRUE)
stopifnot(abs((1+81)/(100+900)-.082)<1e-12) # Weighted whole != mean of component rates.
writeLines(capture.output(sessionInfo()),'results/diagnostics/R_sessionInfo.txt')
jsonlite::write_json(list(seed=seed,pairs=nrow(pairs),unique_youtube=n_distinct(pairs$YT_URL),
 event_start='2026-01-07T00:00:00Z',event_end_exclusive='2026-01-15T00:00:00Z',date_field='IG_Time',
 tokenization='lowercase; remove punctuation, symbols, numbers; denominator=number of these tokens',
 dictionary='quanteda data_dictionary_LSD2015 positive+negative only',zero_denominator='NA; exclude from component analysis',
 fig5_pairs=n_distinct(fig5data$Pair_ID)), 'results/diagnostics/R_run_config.json',pretty=TRUE,auto_unbox=TRUE)
cat('Completed corrected R figures, tests, and diagnostics.\n');print(fig2stats);print(corstats)
