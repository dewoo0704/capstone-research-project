seed <- 20261104L; set.seed(seed)
source <- read_csv('data/raw/Matched_Full_BERT_Results_Final.csv',show_col_types=FALSE)
stopifnot(nrow(source)==86L, !anyDuplicated(source$IG_URL),all(!is.na(source$Full_Content_IG)),all(!is.na(source$Full_Content_YT)))
media_order <- c('Associated Press','USA TODAY','CNN','Newsmax')
pairs <- source %>% inner_join(read_csv('data/reference/keys.csv',show_col_types=FALSE),by=c('IG_URL','YT_URL')) %>% arrange(Pair_ID) %>% mutate(
  Date=as.Date(substr(IG_Time,1,10)),
  Period=if_else(Date>=as.Date('2026-01-07') & Date<as.Date('2026-01-15'),'Event','Baseline'))
pieces <- map_dfr(seq_len(nrow(pairs)),function(i){
 r<-pairs[i,]; ss<-str_trim(unlist(strsplit(r$Full_Content_IG,'[.!?\n]')));ss<-ss[ss!='']
 clean<-function(x)str_replace_all(tolower(x),'[[:punct:]]','')
 ov<-vapply(ss,function(x)str_detect(clean(r$Full_Content_YT),fixed(clean(x))),logical(1))
 tibble(Pair_ID=r$Pair_ID,Media=r$Media,Date=r$Date,Period=r$Period,YT_URL=r$YT_URL,
  Text_Type=c('YT_Overall','IG_Overall','IG_Overlap','IG_Original'),
  Content=c(r$Full_Content_YT,r$Full_Content_IG,paste(ss[ov],collapse=' '),paste(ss[!ov],collapse=' ')))
})
toks<-tokens(pieces$Content,remove_punct=TRUE,remove_symbols=TRUE,remove_numbers=TRUE) %>% tokens_tolower()
den<-ntoken(toks)
hits<-dfm(tokens_lookup(toks,dictionary=data_dictionary_LSD2015))
pos<-as.numeric(hits[,'positive']);neg<-as.numeric(hits[,'negative'])
lex<-textstat_lexdiv(toks,measure='TTR')
metrics<-pieces %>% mutate(Tokens=den,Positive=pos,Negative=neg,
 Intensity=if_else(den>0,(pos+neg)/den,NA_real_),
 Net_Sentiment=if_else(den>0,(pos-neg)/den,NA_real_),TTR=lex$TTR)
stopifnot(nrow(metrics)==344L,all(metrics$Intensity>=0 | is.na(metrics$Intensity)))
# Audit the selected pairs independently of the sentence partition.
grams <- function(x){
 words <- str_extract_all(str_to_lower(x),"[[:alnum:]]+")[[1]]
 if(length(words)<8) return(character())
 do.call(paste,lapply(0:7,function(k) words[seq_len(length(words)-7)+k]))
}
pairs <- pairs %>% mutate(
 Shared8=map2_lgl(Full_Content_IG,Full_Content_YT,~length(intersect(grams(.x),grams(.y)))>0),
 HoursUTC=as.numeric(difftime(as.POSIXct(IG_Time,tz="UTC"),as.POSIXct(YT_Time,tz="UTC"),units="hours")))
stopifnot(all(between(pairs$HoursUTC,0,48)))
stopifnot(all(pairs$Shared8))
