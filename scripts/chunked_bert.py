#!/usr/bin/env python3
"""Full-transcript semantic comparison with explicit token-safe chunking.
Primary: non-overlapping maximum-length chunks, length-weighted normalized mean.
Sensitivity: 128-wordpiece chunks; original default-truncation scores are retained.
No text is sent to an API. No score is a direct count of omitted facts.
"""
import os
os.environ.setdefault('HF_HUB_OFFLINE','1')
os.environ.setdefault('TOKENIZERS_PARALLELISM','false')
os.environ.setdefault('MPLCONFIGDIR',os.path.abspath(os.path.join(os.path.dirname(__file__),'../.cache/matplotlib')))
import sys,json,hashlib,platform, argparse
from pathlib import Path
import numpy as np
import pandas as pd
import torch
from scipy import stats
from sentence_transformers import SentenceTransformer
import sentence_transformers,transformers
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
ROOT=Path(__file__).resolve().parents[1]
OUT=ROOT/'results'; (OUT/'diagnostics').mkdir(parents=True,exist_ok=True)
MODEL='sentence-transformers/all-MiniLM-L6-v2'
REV='c9745ed1d9f207416be6d2e6f8de32d1f16199bf'
ap=argparse.ArgumentParser();ap.add_argument('--model-path');ap.add_argument('--threads',type=int,default=2);args=ap.parse_args()
torch.set_num_threads(args.threads)
np.random.seed(20261104);torch.manual_seed(20261104)
print('Loading cached model on CPU...',flush=True)
# Explicit local snapshot avoids a lookup/network call when present.
cache=Path.home()/'.cache/huggingface/hub/models--sentence-transformers--all-MiniLM-L6-v2/snapshots'/REV
model=SentenceTransformer(args.model_path or (str(cache) if cache.exists() else MODEL),
 revision=None if args.model_path or cache.exists() else REV,device='cpu',local_files_only=True)
max_len=model.max_seq_length; special=model.tokenizer.num_special_tokens_to_add(pair=False);payload=max_len-special
print(f'Model max sequence={max_len}; special tokens={special}; payload={payload}',flush=True)
df=pd.read_csv(ROOT/'data/Matched_Full_BERT_Results_Final.csv')
assert len(df)==86 and df['IG_URL'].nunique()==86
assert df[['Full_Content_YT','Full_Content_IG']].notna().all().all()
df.insert(0,'Pair_ID',[f'PAIR_{i+1:03d}' for i in range(len(df))])
# Use exactly the same sentence-overlap text as the corrected TTR and sentiment
# analyses so Figure 1A and Figure 1B share one operational definition.
overlap=pd.read_csv(OUT/'diagnostics/text_metrics_corrected.csv')
overlap=overlap.loc[overlap['Text_Type'].eq('IG_Overlap'),['Pair_ID','Content']]
assert len(overlap)==86 and overlap['Pair_ID'].is_unique
df=df.merge(overlap.rename(columns={'Content':'IG_Overlap_Content'}),on='Pair_ID',how='left',validate='one_to_one')
assert df['IG_Overlap_Content'].notna().all() and df['IG_Overlap_Content'].str.strip().ne('').all()
legacy_loss=df['Information_Loss'].to_numpy(copy=True)
# Use the same UTC Instagram-date event definition as corrected R; preserve old
# YT-based Period in a separate column for a traceable assignment comparison.
df['Legacy_YT_Period']=df['Period']
ig_time=pd.to_datetime(df['IG_Time'],utc=True)
df['Period']=np.where((ig_time>=pd.Timestamp('2026-01-07',tz='UTC')) &
 (ig_time<pd.Timestamp('2026-01-15',tz='UTC')),'Event','Baseline')
writecols=['Pair_ID','Media','IG_URL','YT_URL','IG_Time','YT_Time','Legacy_YT_Period','Period']
df[writecols].to_csv(OUT/'diagnostics/BERT_event_assignments.csv',index=False)
# Cache each unique transcript, preserving shared-source identity.
texts=list(dict.fromkeys(df['Full_Content_YT'].tolist()+df['Full_Content_IG'].tolist()+df['IG_Overlap_Content'].tolist()))
tok=model.tokenizer
ids={text:tok.encode(text,add_special_tokens=False,truncation=False) for text in texts}
assert all(len(v)>0 for v in ids.values())

def chunk_text(text,cap):
 source_ids=ids[text];parts=[];weights=[];pos=0
 while pos<len(source_ids):
  end=min(pos+cap,len(source_ids))
  # Keep WordPiece fragments of the same word together at chunk boundaries.
  while end<len(source_ids) and end>pos and tok.convert_ids_to_tokens(source_ids[end]).startswith('##'):
   end-=1
  if end<=pos:raise ValueError('A single word exceeds the chunk payload')
  while True:
   decoded=tok.decode(source_ids[pos:end],skip_special_tokens=True,clean_up_tokenization_spaces=False)
   actual=tok.encode(decoded,add_special_tokens=True,truncation=False)
   if len(actual)<=max_len:break
   end-=1
   while end<len(source_ids) and end>pos and tok.convert_ids_to_tokens(source_ids[end]).startswith('##'):
    end-=1
   if end<=pos:raise ValueError('Cannot fit a decoded source token')
  assert end>pos
  parts.append(decoded);weights.append(end-pos);pos=end
 assert sum(weights)==len(source_ids)
 return parts,np.array(weights,dtype=float)

def encode_documents(cap,label):
 all_parts=[];metadata=[]
 for text in texts:
  p,w=chunk_text(text,cap);metadata.append((text,len(all_parts),len(p),w));all_parts.extend(p)
 print(f'{label}: {len(texts)} unique documents, {len(all_parts)} chunks',flush=True)
 emb=model.encode(all_parts,batch_size=32,convert_to_numpy=True,normalize_embeddings=True,show_progress_bar=False)
 vectors={};nchunks={}
 for text,start,n,w in metadata:
  v=np.average(emb[start:start+n].astype(np.float64),axis=0,weights=w);norm=np.linalg.norm(v)
  assert norm>0
  vectors[text]=v/norm;nchunks[text]=n
 return vectors,nchunks

def cos_scores(vec,target_column='Full_Content_IG'):
 return np.array([np.clip(np.dot(vec[y],vec[i]),-1,1) for y,i in zip(df.Full_Content_YT,df[target_column])])

# Boundary checks: every source token belongs to exactly one chunk, and all
# chunks fit after decoding/re-tokenization. Test exact and over-boundary input.
for sample in ['test '*payload,'test '*(payload+1),'First short sentence. Second short sentence.']:
 ids[sample]=tok.encode(sample,add_special_tokens=False,truncation=False)
 p,w=chunk_text(sample,payload);assert sum(w)==len(ids[sample]);assert all(len(tok.encode(s,add_special_tokens=True))<=max_len for s in p)
primary,nprimary=encode_documents(payload,'Primary full-document pooling')
small,nsmall=encode_documents(128,'Sensitivity: 128-wordpiece pooling')
print('Re-encoding legacy truncated inputs for comparison...',flush=True)
legacy_emb=model.encode(texts,batch_size=16,convert_to_numpy=True,normalize_embeddings=True,show_progress_bar=False)
legacy_vec=dict(zip(texts,legacy_emb))
df['Legacy_Recomputed_Loss']=1-cos_scores(legacy_vec)
df['Legacy_Published_Loss']=legacy_loss
df['Chunked_Cosine']=cos_scores(primary)
df['Chunked_Semantic_Distance']=1-df['Chunked_Cosine']
df['Chunk128_Semantic_Distance']=1-cos_scores(small)
df['Chunked_Overlap_Cosine']=cos_scores(primary,'IG_Overlap_Content')
df['Chunked_Overlap_Semantic_Distance']=1-df['Chunked_Overlap_Cosine']
df['Chunk128_Overlap_Semantic_Distance']=1-cos_scores(small,'IG_Overlap_Content')
for suffix,column in [('YT','Full_Content_YT'),('IG','Full_Content_IG'),('IG_Overlap','IG_Overlap_Content')]:
 df['Wordpieces_'+suffix]=df[column].map(lambda s:len(ids[s]))
 df['Chunks_'+suffix]=df[column].map(nprimary)
 df['Legacy_Truncated_'+suffix]=df['Wordpieces_'+suffix]>payload
assert np.isfinite(df['Chunked_Semantic_Distance']).all()
assert df['Chunked_Semantic_Distance'].between(-1e-10,2+1e-10).all()
assert np.isfinite(df['Chunked_Overlap_Semantic_Distance']).all()
assert df['Chunked_Overlap_Semantic_Distance'].between(-1e-10,2+1e-10).all()
# No semantic-loss columns are overwritten; new results have explicit names.
df.to_csv(OUT/'diagnostics/Matched_BERT_Chunked_Results.csv',index=False)
metrics=['Legacy_Published_Loss','Legacy_Recomputed_Loss','Chunked_Semantic_Distance','Chunk128_Semantic_Distance',
 'Chunked_Overlap_Semantic_Distance','Chunk128_Overlap_Semantic_Distance']
summary=[]
for metric in metrics:
 for outlet in list(df.Media.unique())+['Total Corpus']:
  d=df if outlet=='Total Corpus' else df[df.Media==outlet];v=d[metric].to_numpy();n=len(v);se=stats.sem(v);ci=stats.t.interval(.95,n-1,loc=v.mean(),scale=se);tt=stats.ttest_1samp(v,0)
  summary.append(dict(Method=metric,Media=outlet,N=n,Mean=v.mean(),SD=v.std(ddof=1),CI_Lower=ci[0],CI_Upper=ci[1],t=tt.statistic,df=n-1,p=tt.pvalue))
pd.DataFrame(summary).to_csv(OUT/'tables/Table1_BERT_methods_comparison.csv',index=False)
# New main table retains zero-distance tests only as descriptive comparisons.
# Rejecting a zero-distance null is not proof of meaningful factual information loss.
pd.DataFrame(summary).query("Method=='Chunked_Semantic_Distance'").to_csv(OUT/'tables/Table1_BERT_chunked.csv',index=False)
events=[]
for metric in ['Chunked_Semantic_Distance','Chunk128_Semantic_Distance','Legacy_Published_Loss']:
 for outlet,d in df.groupby('Media',sort=False):
  a=d.loc[d.Period=='Event',metric].to_numpy();b=d.loc[d.Period=='Baseline',metric].to_numpy()
  # Welch is primary; also export equal-variance tests to compare with old Table 2.
  for equal in [False,True]:
   tt=stats.ttest_ind(a,b,equal_var=equal);ci=tt.confidence_interval(.95)
   events.append(dict(Method=metric,Test='Welch' if not equal else 'Student',Media=outlet,N_Base=len(b),N_Event=len(a),Mean_Base=b.mean(),Mean_Event=a.mean(),Delta=a.mean()-b.mean(),CI_Lower=ci.low,CI_Upper=ci.high,t=tt.statistic,df=tt.df,p=tt.pvalue))
pd.DataFrame(events).to_csv(OUT/'tables/Table2_BERT_event_comparison.csv',index=False)
# Source-cluster bootstrap for the primary overall mean (84 distinct YT videos).
rng=np.random.default_rng(20261104);groups=[g.Chunked_Semantic_Distance.to_numpy() for _,g in df.groupby('YT_URL')]
boot=np.array([np.concatenate([groups[i] for i in rng.integers(0,len(groups),len(groups))]).mean() for _ in range(2000)])
pd.DataFrame([dict(Clusters=len(groups),B=len(boot),Mean=df.Chunked_Semantic_Distance.mean(),CI_Lower=np.quantile(boot,.025),CI_Upper=np.quantile(boot,.975))]).to_csv(OUT/'tables/BERT_source_cluster_bootstrap.csv',index=False)
# Distribution plot: no artificial YT=0 "before" observations.
plt.rcParams.update({'font.family':'serif','font.size':11,'axes.spines.top':False,'axes.spines.right':False,'pdf.fonttype':42})
order=['Associated Press','USA TODAY','CNN','Newsmax'];pal=['#0072B2','#009E73','#B77900','#CC79A7']
fig,axes=plt.subplots(1,2,figsize=(11.5,5.6),gridspec_kw={'width_ratios':[1.25,1]})
for j,(outlet,col) in enumerate(zip(order,pal)):
 v=df.loc[df.Media==outlet,'Chunked_Semantic_Distance'].to_numpy();ci=stats.t.interval(.95,len(v)-1,loc=v.mean(),scale=stats.sem(v))
 jit=rng.uniform(-.12,.12,len(v));axes[0].scatter(j+jit,v,s=23,c=col,alpha=.55)
 axes[0].errorbar(j,v.mean(),yerr=[[v.mean()-ci[0]],[ci[1]-v.mean()]],fmt='D',color='black',capsize=4,markersize=5,zorder=3)
 axes[0].text(j,1.01,f'n={len(v)}',ha='center',transform=axes[0].get_xaxis_transform(),fontsize=10)
axes[0].set_xticks(range(4),['Associated\nPress','USA TODAY','CNN','Newsmax']);axes[0].set_ylabel('Semantic distance (1 - cosine similarity)');axes[0].set_title('A. Full-transcript chunked comparison',fontsize=12,pad=27)
axes[0].set_ylim(min(-.03,df.Chunked_Semantic_Distance.min()-.03),max(.7,df.Chunked_Semantic_Distance.max()+.05))
for outlet,col in zip(order,pal):
 d=df[df.Media==outlet];axes[1].scatter(d.Legacy_Published_Loss,d.Chunked_Semantic_Distance,c=col,s=24,alpha=.65,label=outlet)
lo=min(df.Legacy_Published_Loss.min(),df.Chunked_Semantic_Distance.min(),0);hi=max(df.Legacy_Published_Loss.max(),df.Chunked_Semantic_Distance.max())+.03
axes[1].plot([lo,hi],[lo,hi],ls='--',color='grey',lw=.8);axes[1].set_xlim(lo-.02,hi);axes[1].set_ylim(lo-.02,hi)
axes[1].set_xlabel('Original published distance (truncated)');axes[1].set_ylabel('Corrected chunked distance');axes[1].set_title('B. Comparison with original scores',fontsize=12,pad=27)
axes[1].legend(frameon=False,fontsize=9,loc='upper left')
fig.suptitle('Full-transcript semantic comparison: corrected BERT analysis',fontsize=15,fontweight='bold',y=.98)
fig.text(.06,.025,'Non-overlapping chunks of up to '+str(payload)+' wordpieces; token-count-weighted mean of normalized chunk embeddings.\nBlack diamonds: outlet means with paired-observation 95% t intervals. Distance is not a direct measure of omitted facts.',fontsize=9)
fig.tight_layout(rect=(0,.12,1,.91))
fig.savefig(OUT/'figures/BERT_chunked_corrected.png',dpi=300,facecolor='white');fig.savefig(OUT/'figures/BERT_chunked_corrected.pdf',facecolor='white');plt.close(fig)
config=dict(model=MODEL,revision=REV,max_seq_length=max_len,special_tokens=special,primary_chunk_wordpieces=payload,sensitivity_chunk_wordpieces=128,overlap=0,
 pooling='Normalize each chunk embedding; weight by original wordpiece count; mean and normalize document vector',
 chunk_boundaries='Non-overlap, adjusted to avoid splitting WordPiece continuations; all source wordpieces covered',
 scope='Reports both full YouTube versus full Instagram Reel and full YouTube versus the retained Instagram overlap component',
 device='cpu',threads=args.threads,event_clock='Instagram UTC posting timestamp',event_start='2026-01-07T00:00:00Z',event_end_exclusive='2026-01-15T00:00:00Z',
 pairs=len(df),unique_youtube=df.YT_URL.nunique(),unique_documents=len(texts),
 yt_truncated_in_legacy=int(df.Legacy_Truncated_YT.sum()),ig_truncated_in_legacy=int(df.Legacy_Truncated_IG.sum()),
 max_abs_legacy_score_difference=float(np.max(np.abs(df.Legacy_Recomputed_Loss-df.Legacy_Published_Loss))),
 python=sys.version,pandas=pd.__version__,numpy=np.__version__,scipy=__import__('scipy').__version__,torch=torch.__version__,sentence_transformers=sentence_transformers.__version__,transformers=transformers.__version__)
(OUT/'diagnostics/BERT_run_config.json').write_text(json.dumps(config,indent=2),encoding='utf-8')
print('BERT complete.',flush=True);print(json.dumps(config,indent=2));print(pd.DataFrame(summary).query("Media=='Total Corpus'").to_string(index=False))
