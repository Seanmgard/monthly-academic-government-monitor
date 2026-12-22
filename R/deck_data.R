# The PDF and PowerPoint share a single small, auditable data model.
# Keep all window definitions in one place. Units are scaled only for display.
dn<-function(x,d=0) ifelse(is.finite(x),formatC(rounded(x,d),digits=d,big.mark=",",format="f"),"—")
dp<-function(x,d=1,signed=TRUE) {
  out<-ifelse(!is.finite(x),"n.m.",paste0(ifelse(signed & round(x*100,d)>0,"+",""),dn(x*100,d),"%"))
  out<-gsub("^-0\\.0%$","0.0%",out)
  ix<-is.finite(x) & abs(x)>0 & round(x*100,d)==0
  if(any(ix))out[ix]<-paste0(ifelse(x[ix]>0,"+",""),dn(x[ix]*100,max(d+1,2)),"%")
  unname(out)
}
dmonth<-function(m,long=FALSE)paste(if(long)month.name[as.integer(substr(m,6,7))] else month.abb[as.integer(substr(m,6,7))],substr(m,1,4))
drange<-function(m,n=12) {
 a<-shift(m,1-n)
 paste0(if(substr(m,1,4)==substr(a,1,4))substr(dmonth(a),1,3) else dmonth(a),"–",dmonth(m))
}
dperiod<-function(x,n=3,lag=0)tail(head(x,length(x)-lag),n)
dpair<-function(x,n=3) c(sum(dperiod(x,n,12)),sum(dperiod(x,n,0)))
dcomp<-function(a,b)list(prior=a,latest=b,yoy=ratio(b,a))
dcount<-function(x)ifelse(is.na(x),"—",dn(x))
dtab<-function(label,pairs,header="Measure",digits=0,pre="",post="",heads=c("Prior","Latest","Y/Y"),cols=c(.411,.198,.198,.193),bold=integer(),pct=1){
  pair<-do.call(rbind,pairs)
  stopif(length(label)!=nrow(pair)||ncol(pair)!=2,"Comparison table dimensions differ")
  col<-function(k)unname(vapply(seq_along(k),function(i){
    if(!is.finite(k[i]))return("—")
    paste0(rep(pre,length.out=length(k))[i],dn(k[i],rep(digits,length.out=length(k))[i]),rep(post,length.out=length(k))[i])
  },character(1)))
  yy<-ratio(pair[,2],pair[,1])
  fmt<-map2_chr(yy,rep(pct,length.out=length(yy)),~dp(.x,.y))
  list(headers=c(header,heads),cells=unname(cbind(label,col(pair[,1]),col(pair[,2]),fmt)),
       widths=cols,align=c("left",rep("right",3)),heat=yy,bold=bold,raw=unname(pair),kind="small")
}
dchart<-function(labels,x,y,leg,fmt="0",type="column",unit="",axis=NULL){
 v<-unname(cbind(as.numeric(x),as.numeric(y)))
 stopif(length(labels)!=nrow(v)||length(leg)!=2,"Chart dimensions differ.")
 if(is.null(axis)){
   if(!any(is.finite(v))||max(abs(v),na.rm=TRUE)==0)axis<-c(0,1,2,3,4)
   else {
    top<-max(v,0,na.rm=TRUE);bottom<-min(v,0,na.rm=TRUE)
    breaks<-pretty(c(bottom,top),n=5)
    axis<-seq(min(breaks),max(breaks),by=diff(breaks)[1])
   }
 }
 stopif(any(!is.finite(v))||min(v)<min(axis)-1e-6||max(v)>max(axis)+1e-6,"Review chart scale or missing data.")
 list(labels=unname(labels),values=v,legend=unname(leg),ticks=unname(axis),fmt=fmt,type=type,unit=unit)
}
dmonthly<-function(m,x,scale=1,fmt="#,##0",unit="",axis=NULL)
  dchart(substr(dmonth(tail(m,12)),1,3),dperiod(x,12,12)/scale,dperiod(x,12)/scale,
    c("Year-earlier month",drange(tail(m,1))),fmt,unit=unit,axis=axis)
dnotice<-function(mm,e) {
  x<-mm
  n<-as.integer(substr(e,6,7))
  y<-as.integer(substr(e,1,4))
  yy<-if(n==9)y else fy_of(e)-1L
  complete<-function(a)paste0(a-1L,"-10")>=shift(e,-37)
  fy<-Filter(complete,seq(yy-2L,yy))
  period<-lapply(fy,function(i)months_to(paste0(i,"-09"),12))
  h<-paste0("FY",substr(fy,3,4))
  if(n!=9L){
    j<-((n-10)%%12)+1L
    # When only two closed FYs fit the 38-month window, add matched prior FYTD.
    if(length(fy)==2){
      period<-c(period,list(months_to(shift(e,-12),j)))
      h<-c(h,paste0("FY",substr(yy,3,4),"*"))
    }
    period<-c(period,list(months_to(e,j)))
    h<-c(h,paste0("FY",substr(yy+1,3,4),"*"))
  }
  k<-length(period)
  rules<-attr(mm,"rules")
  rows<-bind_rows(tibble(code=c("MS","CT"),name=c("Mass spectrometry","ctDNA"),level="topic"),
   map_dfr(c("Illumina","PacBio","10x Genomics","Bruker"),function(o){
     r<-filter(rules,owner==o)
     # Hide entire runs of structural zeros on the page. The dictionary retains them.
     r<-r |>filter(code%in%unique(x$code)| !code%in%c("VE","AT"))
     bind_rows(tibble(code=o,name=o,level="owner"),transmute(r,code,name,level="product"))
   }), tibble(code=c("UG","AV"),name=c("Ultima  /  UG 100","Element  /  AVITI"),level="single"))
  wide<-bind_rows(x |>mutate(key=code),
   x |>filter(!is.na(owner),nzchar(owner)) |>distinct(appl_id,owner,.keep_all=TRUE) |>mutate(key=owner))
  check_unique(wide,c("appl_id","key"))
  raw<-map_dfr(seq_along(period),function(i){
    v<-filter(wide,month%in%period[[i]]) |>group_by(key) |>
      summarise(awards=n_distinct(appl_id),dollars=sum(amount),.groups="drop")
    left_join(rows,v,by=c("code"="key")) |> mutate(awards=replace_na(awards,0L),dollars=replace_na(dollars,0),
       period=h[i],from=min(.env$period[[i]]),through=max(.env$period[[i]]))
  })
  # Index position, not a fiscal year, distinguishes FY and FYTD columns.
  amt<-matrix(raw$dollars/1e6,nrow=nrow(rows));num<-matrix(raw$awards,nrow=nrow(rows))
  small<-ifelse(amt==0,"–",ifelse(amt<.05,"<0.1",dn(amt,1)))
  dim(small)<-dim(amt)
  count<-ifelse(num==0,"–",dn(num))
  tab<-list(headers=c("Keyword / platform",h,h),cells=unname(cbind(rows$name,small,count)),
     widths=c(.285,rep(.411/k,k),rep(.304/k,k)),align=c("left",rep("right",k*2)),
     bold=which(rows$level=="owner"),indent=which(rows$level=="product"),
     split=1+k,kind="nih",raw=raw,levels=rows$level)
  list(table=tab,year=yy,fy=fy,partial=n!=9L,k=k,periods=period)
}
dpapers<-function(z,e){
  daily<-z$topic_monthly |>group_by(ID) |>arrange(month,.by_group=TRUE) |>
   summarise(prior=sum(screened[month%in%months_to(shift(e,-12),12)]),
      latest=sum(screened[month%in%months_to(e,12)]),prior3=sum(screened[month%in%months_to(shift(e,-12),3)]),
      latest3=sum(screened[month%in%months_to(e,3)]),.groups="drop") |>
   left_join(select(z$query_definitions,ID,Topic,Scope,Tickers,query),by="ID") |>
   mutate(yoy=ratio(latest,prior),yoy3=ratio(latest3,prior3)) |>filter(Scope!="Institution") |>arrange(desc(latest),ID)
  check_unique(daily,"ID")
  # Independent cross-check from unique (PMID, ID) rather than monthly totals.
  h<-z$pubmed_hits |> inner_join(z$papers |>filter(in_panel) |>select(pmid,month),by="pmid",relationship="many-to-one")
  for(lag in c(0,-12)){
    keys<-months_to(if(lag==0)e else shift(e,-12),12)
    rows<-h |>filter(month%in%keys) |>distinct(ID,pmid) |>count(ID)
    n<-coalesce(rows$n[match(daily$ID,rows$ID)],0L)
    stopif(!all(n==if(lag==0)daily$latest else daily$prior),"PubMed ID / entry-date table disagrees with the topic panel.")
  }
  daily
}
dptable<-function(raw,scope){
  # Use a fixed issuer list. Publication volume always determines order.
  keep<-c("G01","G02","G03","G04","G05","S02","S03","S04","A01","A02","A03","A04","A07","D07")
  y<-filter(raw,Scope==scope)
  if(scope=="Named")y<-filter(y,ID%in%keep) else y<-head(y,13)
  stopif(nrow(y)==0,"No active PubMed searches.")
  labels<-c(A01="Thermo mass spec",G01="Illumina short reads",G03="PacBio long reads",G04="Revio",S04="CosMx / GeoMx",
     B10="Cell therapy mfg.",A05="DIA proteomics",S08="Single-cell multiomics",B09="RNA manufacturing",D08="Liquid biopsy / MRD",B08="Bioprocess intensification")
  name<-coalesce(unname(labels[y$ID]),y$Topic)
  # Full ticker arrays are retained in the source extract. Limit only the display.
  t<-str_replace_all(y$Tickers," ","  ")
  data<-cbind(name,t,dn(y$prior),dn(y$latest),dp(y$yoy,0),dp(y$yoy3,0))
  list(headers=c(if(scope=="Theme")"Research area" else "Platform / company",if(scope=="Theme")"Related tickers" else "Ticker",
         "Prior 12m","Last 12m","Y/Y","3m Y/Y"),cells=unname(data),
    widths=if(scope=="Theme")c(.284,.245,.124,.124,.101,.122) else c(.318,.153,.135,.136,.124,.134),
    align=c("left","left",rep("right",4)),raw=y,heat=y$yoy,heat3=y$yoy3,
    bold=integer(),kind="papers")
}
