# Metric definitions are shared by the note, model workbook and export tables.
ratio<-function(a,b) ifelse(is.na(b)|b<=0,NA_real_,a/b-1)
r3<-function(x)x+lag(x)+lag(x,2L)
yoy<-function(x)ratio(x,lag(x,12L))
fy_of<-function(m)as.integer(substr(m,1,4))+(substr(m,6,7)>="10")
pi_count<-function(x) {
  ids<-unlist(strsplit(x,"|",fixed=TRUE));n_distinct(ids[ids!=""&!is.na(ids)])
}
eligible_nih<-function(t) {
  t |> mutate(reason=case_when(
    agency!="NIH"~"Other agency",!is.na(sub_id)~"Subproject",fy!=fy_of(month)~"Notice outside assigned FY",
    activity%in%c("OT2","OT3")~"Other transactions",
    !mechanism%in%c("CO","OR","OT","RC","RP","SB","TI","TR")~"Outside grant mechanisms",
    is.na(amount)|amount<=0~"Missing / nonpositive",TRUE~"In scope"))
}
nih_metrics<-function(t,mts,months) {
  a<-t |> filter(reason=="In scope")
  stopif(any(!a$myf %in% c("Y","N")),"New missing MYF flags on eligible grants. Review population.")
  bymo<-a |> group_by(month) |> summarise(
    awards=sum(amount),notices=n(),new_rp=sum(type=="1"&mechanism=="RP"),
    new_rp_usd=sum(amount[type=="1"&mechanism=="RP"]),renew_rp=sum(type=="2"&mechanism=="RP"),
    new_rp_myf=sum(type=="1" & mechanism=="RP" & myf=="Y"),
    new_rp_myf_usd=sum(amount[type=="1" & mechanism=="RP" & myf=="Y"]),
    cont_rp=sum(type=="5"&mechanism=="RP"),new_all=sum(type=="1"),renew_all=sum(type=="2"),
    cont_all=sum(type=="5"),other_type=sum(!type%in%c("1","2","5")),
    myf_notices=sum(myf=="Y"),myf_usd=sum(amount[myf=="Y"]),non_myf=sum(amount[myf=="N"]),
    direct=sum(direct,na.rm=TRUE),indirect=sum(indirect,na.rm=TRUE),
    cost_missing=sum(is.na(direct)|is.na(indirect)),contact_pis=pi_count(contact_pi_id),all_pis=pi_count(pi_ids),
    academic=sum(amount[org_type%in%"10" & country%in%"UNITED STATES"]),
    s10=sum(activity=="S10"),s10_usd=sum(amount[activity=="S10"]),.groups="drop")
  b<-tibble(month=months) |> left_join(bymo,by="month") |> mutate(across(where(is.numeric),~replace_na(.x,0))) |>
    left_join(select(mts,month,outlays),by="month",relationship="one-to-one") |>
    mutate(fy=fy_of(month),myf_share=myf_usd/na_if(awards,0),unallocated=awards-direct-indirect,
      across(c(awards,outlays,new_rp,new_rp_usd,new_rp_myf,new_rp_myf_usd,cont_rp,renew_rp,non_myf,myf_usd,academic,s10_usd,notices),r3,.names="{.col}_3m"),
      across(ends_with("_3m"),yoy,.names="{.col}_yoy"))
  stopif(anyNA(b$outlays)||any(b$awards!=b$myf_usd+b$non_myf),"NIH missing data or MYF reconciliation error")
  b
}
breadth<-function(t,months,leaders) {
  # Frozen organization IDs stay in the denominator even when they receive zero dollars.
  u<-filter(t,reason=="In scope",org_type=="10",country=="UNITED STATES",!is.na(org_id))
  stopif(nrow(leaders)!=50,"Insufficient academic recipients for a fixed panel")
  x<-u |> semi_join(leaders,by="org_id") |> group_by(org_id,month) |> summarise(usd=sum(amount),.groups="drop") |>
    complete(org_id=leaders$org_id,month=months,fill=list(usd=0)) |> group_by(org_id) |>
    arrange(month,.by_group=TRUE) |> mutate(current=r3(usd),prior=lag(current,12),increase=current>prior,
      change=ratio(current,prior)) |> ungroup() |> left_join(leaders,by="org_id")
  b<-x |> group_by(month) |> summarise(higher=sum(increase),lower=sum(current<prior),
    flat=sum(current==prior),recipients=n(),pct_up=higher/recipients,current=sum(current),
    prior=sum(prior),growth=ratio(current,prior),base_fy=first(base_fy),.groups="drop")
  list(summary=b,detail=x |> arrange(month,rank))
}
match_terms<-function(x,dictionary,default,one=TRUE) {
  stopif(nrow(dictionary)<1,"Empty instrument dictionary")
  s<-tolower(x)
  test<-vapply(dictionary$Keywords,function(q) {
    k<-tolower(terms_of(q));stopif(!length(k),"Empty dictionary keywords")
    # Short acronyms must stand alone. In particular, TEM must never match "system".
    Reduce(`|`,lapply(k,function(key) {
      if(grepl("^[a-z]{1,3}$",key))grepl(paste0("(^|[^a-z])",key,"([^a-z]|$)"),s)
      else grepl(key,s,fixed=TRUE)
    }))
  },logical(length(s)))
  test<-matrix(test,nrow=length(s))
  apply(test,1,function(bits) {
    y<-dictionary[[1]][bits]
    if(!length(y))default else if(one)y[1] else join_txt(y)
  })
}
instrument_table<-function(t,tech,mfr) {
  filter(t,reason=="In scope",activity=="S10") |>
    mutate(technology=match_terms(title,tech,"Other instruments"),
           platform=match_terms(title,mfr,"Unassigned",FALSE),
           replace_upgrade=str_detect(title,regex("replacement|replac(e|ing)|upgrade|moderniz",TRUE)),
           url=paste0("https://reporter.nih.gov/project-details/",appl_id)) |>
    select(month,fy,appl_id,core,org,technology,platform,amount,replace_upgrade,title,url)
}
paper_metrics<-function(p,hits,panel,months) {
  check_unique(p,"pmid");check_unique(hits,c("ID","pmid"))
  stopif(any(!p$month%in%months),"EDAT outside search period. Check EFetch dates.")
  use<-p |> mutate(in_panel=!notice & !preprint & has_product_or_theme)
  labs<-hits |> inner_join(select(use,pmid,month,in_panel),by="pmid",relationship="many-to-one") |>
    left_join(select(panel,ID,Topic,Scope,Workflow),by="ID",relationship="many-to-one")
  counts<-labs |> group_by(ID,month) |> summarise(all_records=n_distinct(pmid),
     screened=n_distinct(pmid[in_panel & Scope!="Institution"]),.groups="drop") |>
     complete(ID=panel$ID,month=months,fill=list(all_records=0L,screened=0L)) |>
     left_join(select(panel,ID,Topic,Scope,Workflow),by="ID") |>
     group_by(ID) |> arrange(month,.by_group=TRUE) |> mutate(trailing=r3(screened),prior=lag(trailing,12L),
        yoy=ratio(trailing,prior),delta=trailing-prior,previous=lag(screened),annual=lag(screened,12L)) |> ungroup()
  all<-use |> group_by(month) |> summarise(records=n(),screened=sum(in_panel),
    named=sum(in_panel & named_matches>0),preprints=sum(preprint),notices=sum(notice),reviews=sum(review_article),
    affiliation_only=sum(!has_product_or_theme),co_mentions=sum(in_panel & named_matches>=2),.groups="drop") |>
    complete(month=months,fill=list(records=0L,screened=0L)) |> arrange(month) |>
    mutate(trailing=r3(screened),prior=lag(trailing,12L),yoy=ratio(trailing,prior))
  flow<-labs |> filter(in_panel,Scope!="Institution") |> distinct(Workflow,pmid,month) |> count(Workflow,month,name="records") |>
    complete(Workflow=unique(panel$Workflow),month=months,fill=list(records=0L)) |>
    group_by(Workflow) |> arrange(month,.by_group=TRUE) |> mutate(trailing=r3(records),prior=lag(trailing,12),yoy=ratio(trailing,prior)) |>
    ungroup()
  list(topics=counts,all=all,flow=flow)
}
fed_metrics<-function(x,last) {
  y<-x |> filter(month%in%c(months_to(last,3),months_to(shift(last,-12),3),months_to(shift(last,-24),3))) |>
    mutate(window=case_when(month>=shift(last,-2)~"now",month>=shift(last,-14)~"prior",TRUE~"two_back"))
  by_unit<-function(var) y |> group_by(.data[[var]],window) |> summarise(actions=n(),
    obligated=sum(obligation),positive=sum(pmax(0,obligation)),negative=sum(pmin(0,obligation)),.groups="drop") |>
    pivot_wider(names_from=window,values_from=c(obligated,actions,positive,negative),values_fill=0) |>
    mutate(yoy=ratio(obligated_now,obligated_prior),delta=obligated_now-obligated_prior) |> arrange(desc(obligated_now))
  list(supplier=by_unit("supplier"),department=by_unit("department"),
       monthly=x |> group_by(month,department) |> summarise(actions=n(),net=sum(obligation),.groups="drop"))
}
