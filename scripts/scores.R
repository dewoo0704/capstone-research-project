if(nzchar(Sys.getenv("NRC_VAD"))){
 lexicon <- read_tsv(Sys.getenv("NRC_VAD"),show_col_types=FALSE)
 stopifnot(!anyDuplicated(lexicon$term),all(abs(lexicon$arousal)<=1))
 scores <- map_dfr(seq_along(den),function(i){
   z <- lexicon$arousal[match(as.character(toks[[i]]),lexicon$term)]
   tibble(Matched=sum(is.finite(z)),Coverage=mean(is.finite(z)),Arousal=mean(z,na.rm=TRUE))
 })
 arousal <- bind_cols(select(metrics,Pair_ID,Text_Type),scores)
 write_csv(arousal,"output/data/arousal.csv")
} else arousal <- read_data("data/reference/arousal.csv")
stopifnot(sum(is.finite(arousal$Arousal))==335)
if(Sys.getenv("REBUILD_BERT")=="1"){
 stopifnot(system2(Sys.getenv("PYTHON","python3"),"scripts/bert.py")==0)
 bert <- read_data("output/data/bert.csv")
} else bert <- read_data("data/reference/bert.csv")
