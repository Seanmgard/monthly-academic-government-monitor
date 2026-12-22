# One definition of every figure, comparison and period feeds all formats.
mn<-function(m)month.abb[as.integer(substr(m,6,7))]
mlab<-function(m,full=FALSE)paste(if(full)month.name[as.integer(substr(m,6,7))] else mn(m),substr(m,1,4))
daylabel<-function(d)paste(as.integer(substr(as.character(d),9,10)),mlab(ym(d)))
short_month<-function(m)paste0(mn(m)," '",substr(m,3,4))
period<-function(m,k=3) {
  start<-shift(m,1-k)
  paste0(if(substr(m,1,4)==substr(start,1,4))mn(start) else mlab(start),"–",mlab(m))
}
rounded<-function(x,d)sign(x)*floor(abs(x)*10^d+0.5+1e-10)/10^d
fmt<-function(x,d=0)ifelse(!is.finite(x),"n.m.",formatC(rounded(x,d),digits=d,format="f",big.mark=",",drop0trailing=FALSE))
signed<-function(x,d=1)ifelse(!is.finite(x),"n.m.",paste0(ifelse(rounded(x,d)>0,"+",""),fmt(x,d)))
pct<-function(x,d=1,sign=TRUE)ifelse(!is.finite(x),"n.m.",paste0(if(sign)signed(100*x,d) else fmt(100*x,d),"%"))
cash<-function(x,d=2)ifelse(!is.finite(x),"n.m.",paste0(ifelse(x<0,"−",""),"$",fmt(abs(x),d)))
safe_avg<-function(x,y)ifelse(y==0,NA_real_,x/y)
row_value<-function(label,prior,now,unit="count") {
  tibble(metric=label,unit=unit,prior=as.numeric(prior),current=as.numeric(now),
         yoy=ratio(current,prior),delta=current-prior)
}
show_value<-function(v,unit) {
  if(!is.finite(v))return("n.m.")
  switch(unit,count=fmt(v),eurB=paste0("€",fmt(v,3)),eurM=paste0("€",fmt(v,1)),gbpM=paste0("£",fmt(v,1)),bn=cash(v,3),mn=cash(v,1),k=cash(v,0),share=pct(v,1,FALSE),per100k=fmt(v,1),whole=fmt(v),fmt(v,2))
}
show_comparison<-function(t) {
  t |> transmute(Metric=metric,Prior=map2_chr(prior,unit,show_value),Latest=map2_chr(current,unit,show_value),
    'Y/Y'=if_else(unit=="share",if_else(is.finite(delta),paste0(signed(delta*100),"pp"),"n.m."),pct(yoy)))
}
chart_key<-function(i)sprintf("%02d_%s",i,c("NIH_outlays","NIH_awards","PubMed_activity","NIH_projects",
  "S10_instruments","NSF_awards","Lab_contracts","PubMed_themes","Spatial_platforms","European_funding")[i])
figure_layout<-function()tibble(
  figure=1:9,
  title=c("NIH Cash Outlays ($B)","NIH Awards ($B)","Published Research Activity",
          "New NIH Research Project Grants","NIH Shared Instrumentation Awards",
          "NSF Awards","Federal Lab Equipment and Supplies ($M)",
          "Published Research by Theme","Spatial Platforms in Published Research"),
  subject=c("NIH net outlays","NIH grant dollars","Screened PubMed entries",
         "New research projects","S10 award count","NSF award count","Net obligations",
         "Spatial RNA","Visium"),
  unit=c("Monthly net outlays","Monthly grant dollars","Unique records added each month",
       "Rolling three-month award count","Awards by title category, trailing 12 months",
       "Monthly award count, all disciplines","Net obligations, rolling three months",
       "Distinct papers, trailing three months","Distinct papers, rolling three months"),
  style=c("paired","stacked","column","stacked","horizontal","paired","stacked","horizontal","line"),
  table_head=c("Net outlays  /  $B","Grant awards  /  $B","PubMed entries","Research projects  /  3M",
               "S10 grants  /  12M","NSF records","Recipients  /  3M, $M","Theme  /  3M","Platform  /  3M"),
  source=c("U.S. Treasury, Monthly Treasury Statement, Table 5. The NIH line includes all agency net outlays.",
    "NIH RePORTER. Positive grants by notice date. Excludes subprojects and other transactions.",
    "PubMed, NCBI E-utilities. Entry month. Excludes preprints, flagged notices, books and affiliation-only matches.",
    "NIH RePORTER. Type 1 research projects exclude SBIR/STTR. Campus growth uses the fixed FY2024 top 50.",
    "NIH RePORTER. S10 grants by notice date. Categories use title keywords. Awards can include upgrades.",
    "NSF Award Search. Distinct NSF IDs by award date. MRI screens for Major Research Instrumentation.",
    "USAspending. HHS and VA prime contracts, PSC 6640. Includes negative actions and unmapped recipients.",
    "PubMed, NCBI E-utilities. Six search themes can overlap. MRD denotes measurable residual disease.",
    "PubMed, NCBI E-utilities. Distinct records by entry date. A paper can match several named products."),
  source_id=c(1L,2L,3L,2L,2L,4L,5L,3L,3L))
# Counts and dollars are full-precision until display. Calendar YTD through the same month one year earlier.
window_pair<-function(x,v,m,k=3,div=1) {
  stopif(!is.numeric(v)||nrow(x)!=length(v),"Bad metric vector")
  as.numeric(map_dbl(c(shift(m,-12),m),function(end)sum(v[x$month%in%months_to(end,k)])/div))
}
range_table<-function(x,v,m,div=1,unit="count") {
  l<-c(mn(m),"3 months","Cal. YTD","12 months")
  map2(l,c(1,3,as.integer(substr(m,6,7)),12),function(label,k){
    a<-window_pair(x,v,m,k,div);row_value(label,a[1],a[2],unit)
  }) |>bind_rows()
}
two_series<-function(month,values,scale=1) {
  tibble(period=tail(month,12),prior=tail(lag(values,12),12)/scale,latest=tail(values,12)/scale)
}
figure_set<-function(s,d) {
  m<-s$end;n<-d$nih;pp<-d$publications$all;ns<-d$nsf;pb<-d$publications$topics
  endpts<-c(shift(m,-12),m)
  tables<-ex<-keys<-vector("list",9)
  keys[c(1,5,6,8)]<-rep(list(c("Year earlier","Latest")),4)
  keys[c(2,4)]<-rep(list(c("Other grants","Multiyear funded (MYF)")),2)
  keys[[3]]<-"Screened PubMed entries"
  keys[[7]]<-c("HHS","Veterans Affairs")
  ex[[1]]<-two_series(n$month,n$outlays,1e9)
  tables[[1]]<-range_table(n,n$outlays,m,1e9,"bn")
  ex[[2]]<-n |>transmute(period=month,other=non_myf/1e9,multiyear=myf_usd/1e9) |>tail(24)
  tables[[2]]<-range_table(n,n$awards,m,1e9,"bn")
  myf<-window_pair(n,n$myf_usd,m)/window_pair(n,n$awards,m)
  tables[[2]]<-bind_rows(tables[[2]],row_value("MYF % · 3M",myf[1],myf[2],"share"))
  ex[[3]]<-pp |>transmute(period=month,records=screened) |>tail(36)
  bkg<-window_pair(pp,pp$all_pubmed,m)
  tables[[3]]<-bind_rows(range_table(pp,pp$screened,m),row_value("All · 3M",bkg[1],bkg[2]))
  ex[[4]]<-n |>transmute(period=month,other=new_rp_3m-new_rp_myf_3m,multiyear=new_rp_myf_3m) |>tail(24)
  cc<-function(v)window_pair(n,v,m)
  rc<-function(label,v,unit="count")row_value(label,v[1],v[2],unit)
  x<-d$breadth$summary
  tables[[4]]<-bind_rows(rc("New",cc(n$new_rp)),rc("Avg. ($K)",safe_avg(cc(n$new_rp_usd),cc(n$new_rp))/1e3,"k"),
          rc("MYF %",safe_avg(cc(n$new_rp_myf),cc(n$new_rp)),"share"),rc("Renewals",cc(n$renew_rp)),
          rc("Continuing",cc(n$cont_rp)),rc("Top 50 up",x$pct_up[match(endpts,x$month)],"share"))
  top<-c("Microscopy","Mass spectrometry","Magnetic resonance","Cytometry","Genomics & spatial")
  lab<-c("Microscopy","Mass spectrometry","Magnetic resonance","Cytometry","Genomics & spatial","All other")
  inst<-d$instruments |>mutate(bucket=match(technology,top,nomatch=6L))
  tic<-function(v)window_pair(inst,as.numeric(v),m,12)
  ex[[5]]<-tibble(period=lab,prior=map_dbl(1:6,~tic(inst$bucket==.x)[1]),latest=map_dbl(1:6,~tic(inst$bucket==.x)[2]))
  totals<-tic(rep(1,nrow(inst))); sm<-tic(inst$amount)
  tables[[5]]<-bind_rows(rc("Awards",totals),rc("Total ($M)",sm/1e6,"mn"),
      rc("Avg. ($K)",safe_avg(sm,totals)/1e3,"k"),rc("Upgrades¹",tic(inst$replace_upgrade)),
      rc("With tag²",tic(inst$platform!="Unassigned")))
  ex[[6]]<-two_series(ns$month,ns$records)
  tables[[6]]<-bind_rows(range_table(ns,ns$records,m),rc("MRI · 12M",window_pair(ns,ns$mri,m,12)))
  u<-d$contracts;groups<-s$cfg$groups
  fed<-d$federal$monthly |>select(month,department,net) |>
    complete(month=n$month,department=c("HHS","VA"),fill=list(net=0)) |>
    pivot_wider(names_from=department,values_from=net,values_fill=0) |> arrange(month)
  ex[[7]]<-fed |>transmute(period=month,HHS=r3(HHS)/1e6,VA=r3(VA)/1e6) |>tail(24)
  tables[[7]]<-map2(groups$Supplier,groups$Label,function(g,l){
    rc(l,window_pair(u,u$obligation*(u$supplier==g),m,3,1e6),"mn")
  }) |>bind_rows()
  frame<-function(which) {
    f<-filter(s$cfg$charts,Chart==which) |>arrange(Order)
    f |>left_join(filter(pb,month==m),by=c("ID","Scope"),relationship="one-to-one")
  }
  th<-frame("Themes");pl<-frame("Platforms")
  ex[[8]]<-th |>transmute(period=Label,prior,latest=trailing)
  tables[[8]]<-row_value(th$Label,th$prior,th$trailing)
  keys[[9]]<-pl$Label
  ex[[9]]<-tibble(period=months_to(m,24))
  for(i in 1:3){
    q<-filter(pb,ID==pl$ID[i]);ex[[9]][[pl$ID[i]]]<-q$trailing[match(ex[[9]]$period,q$month)]
  }
  tables[[9]]<-row_value(pl$Label,pl$prior,pl$trailing)
  meta<-figure_layout()
  meta$subject[8:9]<-c(th$Label[1],pl$Label[1])
  full<-window_pair(u,u$obligation,m,3,1e6)
  tables[[7]]<-bind_rows(rc("All recipients",full,"mn"),tables[[7]])
  overall<-bind_rows(tables[[1]][2,],tables[[2]][2,],tables[[3]][2,],tables[[4]][1,],
      tables[[5]][1,],tables[[6]][2,],rc("Total",full,"mn"),tables[[8]][1,],tables[[9]][1,])
  meta$label<-c("3M Y/Y","3M Y/Y","3M Y/Y","3M Y/Y","12M Y/Y","3M Y/Y","Total · 3M Y/Y",
                  paste0(meta$subject[8]," · 3M Y/Y"),paste0(meta$subject[9]," · 3M Y/Y"))
  meta$change<-overall$yoy
  meta$headline<-pct(meta$change)
  meta$figure_name<-paste0("Figure ",1:9,". ",meta$title)
  meta$note<-c("Net outlays include spending outside the grant panel. Changes use unrounded dollars.",
    "MYF is the share of grant dollars funded for multiple years upfront. The change is in percentage points.",
    "The all-PubMed row includes every record entering the database. Journal publication dates may differ.",
    "MYF uses the number of new grants. Top 50 up is the share of recipients with higher grant dollars.",
    "¹ Replacement or upgrade wording in the title.  ² At least one platform or manufacturer match in the title.",
    "NSF reports cumulative award amounts. This chart tracks awards by date across all disciplines.",
    "Six fixed groups use recipient names. Obligations can precede delivery and payment.",
    "DIA denotes data-independent acquisition. The chart shows distinct PubMed records within each topic.",
    "Mentions can reflect research on existing datasets. They provide no direct measure of placements or market share.")
  meta$note[3]<-sprintf("Each article counts once across %d product and %d theme searches. The benchmark includes all PubMed records.",
      sum(s$cfg$panel$Scope=="Named"),sum(s$cfg$panel$Scope=="Theme"))
  stopif(!identical(as.integer(map_int(ex,nrow)),c(12L,24L,36L,24L,6L,12L,24L,6L,24L))||
         any(map_lgl(ex,anyNA)),"Incomplete chart series")
  check_unique(s$papers,"pmid")
  feature<-tibble(slot=1:3,lane=c("Diagnostics","Long reads","Proteomics")) |>
    left_join(filter(d$shortlist,featured),by=c("slot","lane"),relationship="one-to-one")
  ctx<-list(end=m,asof=s$asof,version=s$cfg$fingerprint,meta=meta,ex=ex,tables=tables,keys=keys,
       summary=bind_cols(select(meta,figure,subject),select(overall,-metric)),feature=feature,
       topics=th |>select(ID,Label,prior,trailing,delta,yoy),labels=map(tables,~.x$metric))
  europe_figure(ctx,s,d)
}

# Native-currency 12-month rates are comparable as changes, never as a combined level.
europe_figure<-function(ctx,s,d) {
  m<-s$europe$cut
  z<-d$europe$monthly
  p<-z[match(c(shift(m,-12),m),z$month),]
  pair<-function(label,v,unit="count",div=1)row_value(label,v[1]/div,v[2]/div,unit)
  a<-d$states;v<-a$participants;g<-v$countries
  rows<-eu_health_rows(v,m)
  t<-bind_rows(pair("EU27 HES (€B)",p$eu_eur_12m,"eurB",1e9),
    rows[3,],pair("UK leads (£M)",p$uk_gbp_12m,"gbpM",1e6),rows[c(1,2,4,5),])
  x<-z |>left_join(select(v$monthly,month,both_12m_yoy),by="month",relationship="one-to-one") |>
    transmute(period=month,eu27_yoy=eu_eur_12m_yoy,health_yoy=both_12m_yoy,uk_yoy=uk_gbp_12m_yoy) |>tail(24)
  stopif(nrow(x)!=24||anyNA(x)||!identical(tail(x$period,1),m),"European comparison series incomplete")
  ctx$ex[[10]]<-x;ctx$tables[[10]]<-t;ctx$labels[[10]]<-t$metric
  ctx$keys[[10]]<-c("EU27 HES","EU27 Health","UK MR + BB")
  lead<-"European Academic Funding"
  ctx$meta<-bind_rows(ctx$meta,tibble(figure=10L,title=lead,subject="EU27 HES allocations",
     unit=paste0("Rolling 12-month growth Y/Y through ",mlab(m)),style="line",
     table_head=paste0("12 months through ",mlab(m)),
     source="EC CORDIS, Horizon Europe by signature. UKRI, academic MR and BB awards by start.",
     source_id=6L,label="EU27 HES · 12M Y/Y",change=t$yoy[1],headline=pct(t$yoy[1]),
     figure_name=paste0("Figure 10. ",lead),
     note="HES covers education across all fields. Health combines education and research organisations (REC) in the EU27."))
  ctx$summary<-bind_rows(ctx$summary,bind_cols(select(ctx$meta[10,],figure,subject),select(t[1,],-metric)))
  ctx$eu_end<-m
  ctx$health<-d$health
  ctx$states<-state_context(a)
  ctx$core_asof<-s$core_asof
  ctx$europe<-list(countries=d$europe$countries,british=d$europe$british,
      releases=s$europe$releases,current=p[2,],prior=p[1,])
  ctx
}
