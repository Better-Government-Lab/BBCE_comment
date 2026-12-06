# Share of BBCE-state households with QC-verified income over the federal limits, FY2019, FY2023 and FY2024, by state, and the
# difference between states that raised their BBCE income limits (or introduced BBCE) after FY2019 and states that did not:
# Part 3 ("The Income-Based Estimate Does Not Reflect State Policies Adopted Since 2019") and the Summary's 9.1 and 4.8 percent
# (over_all for FY2024 and FY2019 in the first table printed).
# Usage (from the repository root): Rscript 03_state_checks/income_limits_2019_to_2024.R 00_qc_analysis_file/all_years.rds
#   00_qc_analysis_file/additional_data/bbce_income.csv 03_state_checks/outputs
# Reads: all_years.rds (from the QC analysis-file build) and bbce_income.csv.
# Writes: income_limits_2019_to_2024_states.csv in the folder given as the third argument (the working directory if none);
#   prints to the console, saved as outputs/income_limits_2019_to_2024_output.txt.
suppressMessages({library(dplyr);library(data.table)})
args<-commandArgs(trailingOnly=TRUE)
a<-readRDS(args[1])
inc<-fread(args[2],header=TRUE)
N<-c("EXCL_FSCSDED","FSEARN","FSUNEARN","FSGRINC","FSUSIZE","FSNETINC","FSNELDER","FSNDIS","CAT_ELIG","PURE_PA","FYWGT","GROSSCRN","NETSCRN")
B<-data.frame(y=rep(c(2019,2023,2024),each=3),r=rep(c("us48","ak","hi"),3),b=c(12140,15180,13960,13590,16990,15630,14580,18210,16770),p=c(4320,5400,4970,4720,5900,5430,5140,6430,5910))
d<-a %>% filter(fiscal_year %in% c(2019,2023,2024)) %>% mutate(across(all_of(N),as.numeric), r=case_when(state_name=="Alaska"~"ak",state_name=="Hawaii"~"hi",TRUE~"us48"))
k<-match(paste(d$fiscal_year,d$r),paste(B$y,B$r)); f<-function(m) ceiling((B$b[k]+(d$FSUSIZE-1)*B$p[k])*m/12)
d<-d %>% mutate(g=coalesce(FSEARN+FSUNEARN,FSGRINC)-coalesce(EXCL_FSCSDED,0), n=FSNETINC, ed=FSNELDER+FSNDIS>0, pa=PURE_PA %in% 1)
d$gf<-d$g>f(1.3)&!d$ed; d$nf<-d$n>f(1); d$gov<-d$g>f(1.3)
d<-d %>% group_by(fiscal_year,state_name) %>% mutate(bb=mean(CAT_ELIG>=1,na.rm=TRUE)>=.5) %>% ungroup() %>% mutate(over=!pa&(gf|nf), overb=over&bb, gfb=!pa&gf&bb)
cat("gross screen match",mean(d$GROSSCRN==f(1.3),na.rm=TRUE),"\n")
print(d %>% group_by(fiscal_year) %>% summarise(over_all=100*weighted.mean(over,FYWGT,na.rm=T),over_bbce=100*sum(FYWGT*overb,na.rm=T)/sum(FYWGT),gross=100*sum(FYWGT*gfb,na.rm=T)/sum(FYWGT),n=n()))
s<-d %>% group_by(state_name,fiscal_year) %>% summarise(n=n(),bb=bb[1],over=100*weighted.mean(over,FYWGT,na.rm=T),ovb=100*sum(FYWGT*overb,na.rm=T)/sum(FYWGT),gross=100*weighted.mean(gf&!pa,FYWGT,na.rm=T),hh=sum(FYWGT),.groups="drop")
il<-melt(inc,id.vars="state_name")[,fiscal_year:=as.integer(as.character(variable))]
L<-dcast(il[fiscal_year%in%c(2019,2023,2024,2027)],state_name~fiscal_year,value.var="value")
w<-dcast(as.data.table(s),state_name~fiscal_year,value.var=c("n","bb","ovb","gross","hh"))
w<-merge(w,L,by="state_name",all.x=TRUE)
w[,grp:=fcase(is.na(`2019`)&is.na(`2024`),"no BBCE either",coalesce(`2024`,0)>coalesce(`2019`,0),"raised by FY2024",coalesce(`2027`,0)>coalesce(`2024`,0),"raised after FY2024",default="unchanged")]
w[state_name=="Mississippi",grp:="ended"]
options(width=200);ro<-function(x)x[,lapply(.SD,function(v)if(is.double(v))round(v,1) else v)]
print(ro(w[grp%in%c("raised by FY2024","raised after FY2024"),.(state_name,grp,`2019`,`2023`,`2024`,`2027`,n_2019,n_2024,bb_2019,bb_2024,ovb_2019,ovb_2023,ovb_2024,gross_2019,gross_2024)]))
print(ro(w[,.(states=.N,hh19=sum(hh_2019)/1e6,ov19=sum(ovb_2019*hh_2019)/sum(hh_2019),ov23=sum(ovb_2023*hh_2023)/sum(hh_2023),ov24=sum(ovb_2024*hh_2024)/sum(hh_2024),g19=sum(gross_2019*hh_2019)/sum(hh_2019),g23=sum(gross_2023*hh_2023)/sum(hh_2023),g24=sum(gross_2024*hh_2024)/sum(hh_2024)),by=grp]))
print(ro(w[grp=="raised by FY2024"&coalesce(`2019`,0)<=130,.(x=sum(ovb_2019*hh_2019)/sum(hh_2019),y=sum(ovb_2024*hh_2024)/sum(hh_2024))]))
# no BBCE / raised breakdown, households over 130 (non elderly/disabled)
cat("USDA national check, FY2019 all over (incl non-BBCE, incl pure PA):",100*weighted.mean((d$gf|d$nf)[d$fiscal_year==2019],d$FYWGT[d$fiscal_year==2019],na.rm=T),"\n")
# contribution: states raised by FY2024, if FY2024 share applied vs FY2019 share, in points of national
h<-w[grp=="raised by FY2024"];cat("national pts:",sum((h$ovb_2024-h$ovb_2019)*h$hh_2024)/sum(w$hh_2024,na.rm=T),"\n")
h2<-w[grp=="unchanged"];cat("unchanged national pts:",sum((h2$ovb_2024-h2$ovb_2019)*h2$hh_2024)/sum(w$hh_2024,na.rm=T)," n",nrow(h2),"\n")
cat("sets:\n");print(w[,paste(state_name,collapse=", "),by=grp])
fwrite(w,file.path(if(length(args)>=3) args[3] else ".","income_limits_2019_to_2024_states.csv"))
cat("\n@@@ DiD\n")
g<-as.data.table(w)[,.(state_name,grp)]; d2<-as.data.table(d)[fiscal_year%in%c(2019,2024)]; d2<-merge(d2,g,by="state_name"); d2[,ovb:=as.numeric(overb)]; d2<-d2[!is.na(ovb)]
hh24<-d2[fiscal_year==2024,.(h=sum(FYWGT)),by=state_name]
est<-function(x){ m<-x[,.(p=100*sum(FYWGT*ovb)/sum(FYWGT)),by=.(state_name,grp,fiscal_year)]; m<-merge(m,hh24,by="state_name"); a<-m[,.(p=sum(p*h)/sum(h)),by=.(grp,fiscal_year)]
 e<-function(v){ a[grp==v&fiscal_year==2024]$p-a[grp==v&fiscal_year==2019]$p }
 m8<-m[grp=="raised by FY2024"&!state_name%in%c("Louisiana","Virginia")]; r8<-m8[fiscal_year==2024,sum(p*h)/sum(h)]-m8[fiscal_year==2019,sum(p*h)/sum(h)]
 c(p19_raised=a[grp=="raised by FY2024"&fiscal_year==2019]$p,p24_raised=a[grp=="raised by FY2024"&fiscal_year==2024]$p,p19_un=a[grp=="unchanged"&fiscal_year==2019]$p,p24_un=a[grp=="unchanged"&fiscal_year==2024]$p,
 raised=e("raised by FY2024"),unch=e("unchanged"),did=e("raised by FY2024")-e("unchanged"),raised8=r8,did8=r8-e("unchanged"))}
b0<-est(d2); share<-sum(hh24[state_name%in%g[grp=="raised by FY2024"]$state_name]$h)/sum(hh24$h)
set.seed(1);d2[,id:=.GRP,by=.(state_name,fiscal_year)];idx<-split(seq_len(nrow(d2)),d2$id)
BB<-replicate(300,est(d2[unlist(lapply(idx,function(i)sample(i,replace=TRUE)))]))
print(round(cbind(est=b0,se=apply(BB,1,sd),lo=apply(BB,1,quantile,.025),hi=apply(BB,1,quantile,.975)),2)); cat("share of national households, raised states:",share,"did x share:",share*b0["did"],"\n")
# every state: change
ww<-as.data.table(w); ww[,chg:=ovb_2024-ovb_2019]; print(ro(ww[grp=="unchanged",.(min=min(chg),max=max(chg),median=median(chg))])); print(ro(ww[grp=="unchanged"][order(-chg)][1:6,.(state_name,ovb_2019,ovb_2024,chg)]));print(ro(ww[grp=="raised by FY2024"][order(-chg),.(state_name,ovb_2019,ovb_2024,chg)]))
# SEs FY2019, 2024 per state
se<-d2[grp!="unchanged",.(p=100*sum(FYWGT*ovb)/sum(FYWGT),n=.N),by=.(state_name,fiscal_year)]; se[,se:=sqrt(p*(100-p)/n)*1.2]; print(ro(se[state_name%in%c("Virginia","Louisiana","Kentucky","Nebraska","Pennsylvania","Oregon")]))
