save_table <- function(x,id) write_csv(x,paste0("output/tables/Table_",id,".csv"))
pool <- function(x) bind_rows(x,mutate(x,Media="Total"))
distances <- bert %>% rename(IG_Overall=Chunked_Semantic_Distance,
 IG_Overlap=Chunked_Overlap_Semantic_Distance,IG_Original=Original_Distance) %>%
 pivot_longer(starts_with("IG_"),names_to="Text_Type",values_to="BERT")
dat <- metrics %>% left_join(arousal,by=c("Pair_ID","Text_Type"),relationship="one-to-one") %>%
 left_join(distances,by=c("Pair_ID","Media","Text_Type"),relationship="one-to-one")
stopifnot(sum(is.finite(dat$BERT))==249,sum(is.finite(dat$Arousal))==335)
report <- function(test) tibble(Difference=unname(test$estimate[1]-if(length(test$estimate)==2) test$estimate[2] else 0),
 CI_Lower=test$conf.int[1],CI_Upper=test$conf.int[2],t=unname(test$statistic),df=unname(test$parameter),
 p=test$p.value,Stars=case_when(p<.001~"***",p<.01~"**",p<.05~"*",TRUE~""))
one <- pool(distances) %>% filter(Text_Type!="IG_Original") %>% group_by(Text_Type,Media) %>%
 group_modify(~bind_cols(tibble(N=nrow(.x),SD=sd(.x$BERT)),report(t.test(.x$BERT)))) %>% ungroup() %>% rename(Mean=Difference)
save_table(one,"1")
paired <- function(x){
 ref <- filter(x,Text_Type=="YT_Overall") %>% select(Pair_ID,YT=value)
 x %>% filter(Text_Type!="YT_Overall",is.finite(value)) %>% inner_join(ref,by="Pair_ID") %>%
 group_by(Text_Type) %>% group_modify(~bind_cols(tibble(N=nrow(.x),Mean_IG=mean(.x$value),Mean_YT=mean(.x$YT)),
 report(t.test(.x$value,.x$YT,paired=TRUE)))) %>% ungroup() %>% arrange(match(Text_Type,c("IG_Overall","IG_Overlap","IG_Original")))
}
two <- paired(mutate(dat,value=Arousal))
save_table(two,"2")
inv <- read_data("data/reference/inventory.csv")
stopifnot(all(inv$Instagram+inv$YouTube==inv$Total),sum(inv$Total)==4535)
save_table(bind_rows(inv,summarise(inv,Media="Total",across(where(is.numeric),sum))),"A1")
lengths <- metrics %>% mutate(n=ntoken(tokens(Content))) %>% filter(Text_Type!="IG_Overall") %>%
 group_by(Media,Pair_ID,Platform=substr(Text_Type,1,2)) %>% summarise(n=sum(n),.groups="drop")
a2 <- pool(lengths) %>% group_by(Media,Platform) %>% summarise(N=n(),Mean=mean(n),SD=sd(n),.groups="drop")
save_table(a2,"A2")
welch <- function(x){
 event <- x$value[x$Period=="Event"]
 base <- x$value[x$Period=="Baseline"]
 bind_cols(tibble(N_Base=length(base),N_Event=length(event),Mean_Base=mean(base),Mean_Event=mean(event)),report(t.test(event,base)))
}
events <- dat %>% filter(Text_Type!="YT_Overall") %>% pivot_longer(c(Intensity,BERT),names_to="Measure") %>%
 filter(is.finite(value)) %>% group_by(Media,Text_Type,Measure) %>% group_modify(~welch(.x)) %>% ungroup()
event_tests <- filter(events,Measure=="Intensity")
bert_event <- filter(events,Measure=="BERT")
a3 <- filter(bert_event,Text_Type=="IG_Overall")
save_table(a3,"A3")
# Figure 2 retains numbers and symbols. Export both specifications.
alt <- tokens(metrics$Content,remove_punct=TRUE) %>% tokens_tolower()
h <- dfm(tokens_lookup(alt,dictionary=data_dictionary_LSD2015))
fig2_raw <- metrics %>% mutate(Scheme="Remove punctuation only; keep symbols and numbers",
 Intensity=(as.numeric(h[,"positive"])+as.numeric(h[,"negative"]))/ntoken(alt),TTR=textstat_lexdiv(alt,measure="TTR")$TTR)
write_csv(bind_rows(punctuation_only=paired(mutate(fig2_raw,value=Intensity)),
 words=paired(mutate(metrics,value=Intensity)),.id="Rule"),"output/data/sensitivity.csv")
write_csv(dat %>% filter(Text_Type!="YT_Overall") %>% group_by(Pair_ID) %>% filter(all(is.finite(BERT))) %>%
 ungroup() %>% group_by(Text_Type) %>% summarise(N=n(),Mean=mean(BERT)),"output/data/common_sample.csv")
# Apply the Figure 2 rule to the other sentiment analyses as a sensitivity check.
alt_event <- fig2_raw %>% filter(Text_Type!="YT_Overall",is.finite(Intensity)) %>%
 mutate(value=Intensity) %>% group_by(Media,Text_Type) %>% group_modify(~welch(.x)) %>% ungroup()
write_csv(alt_event,"output/data/event_punctuation_only.csv")
alt_cor <- fig2_raw %>% select(Media,Pair_ID,Text_Type,Intensity) %>%
 pivot_wider(names_from=Text_Type,values_from=Intensity) %>% filter(is.finite(IG_Original)) %>%
 group_by(Media) %>% summarise(N=n(),Overlap=cor(IG_Overall,IG_Overlap),Original=cor(IG_Overall,IG_Original))
write_csv(alt_cor,"output/data/correlations_punctuation_only.csv")
