# Restrict the contract panel to two consistent awarding departments and one PSC.
# Transaction amounts include negative modifications. Never sum award ceilings.
usa_base<-"https://api.usaspending.gov/api/v2/search/"
departments<-c("Department of Health and Human Services","Department of Veterans Affairs")
usa_fields<-c("Award ID","Recipient Name","Action Date","Transaction Amount","Awarding Agency",
 "Awarding Sub Agency","Transaction Description","product_or_service_code","Award Type","Recipient UEI","Mod")
contract_filters<-function(m) {
  list(time_period=list(list(start_date=as.character(first_day(m)),end_date=as.character(last_day(m)))),
       award_type_codes=c("A","B","C","D"),psc_codes=list("6640"),
       agencies=lapply(departments,function(x)list(type="awarding",tier="toptier",name=x)))
}
pull_usa_month<-function(m,rev) {
  f<-contract_filters(m)
  lookup<-function(endpoint,params=list(),page=0L) {
    b<-c(list(filters=f),params)
    k<-paste("usa",rev,m,endpoint,page,sep="/")
    decode(fetch(k,paste0(usa_base,endpoint,"/"),post=b,spacing=.5))
  }
  tot<-lookup("spending_over_time",list(group="month"))$results
  n<-lookup("spending_by_transaction_count")$results$contracts
  stopif(is.null(n)||!is.data.frame(tot)||n<1||nrow(tot)!=1,"Missing USAspending data for ",m)
  net<-tot$aggregated_amount[1]
  read_pages<-function(sort_field,size) map(seq_len(ceiling(n/size)),function(i) {
    r<-lookup("spending_by_transaction",list(page=i,limit=size,fields=usa_fields,
                         sort=sort_field,order="desc"),if(sort_field=="Transaction Amount")i else paste0("alt",i))
    stopif(r$page_metadata$page!=i||!is.data.frame(r$results),"USAspending paging failed")
    r$results
  }) |> bind_rows()
  rows<-read_pages("Transaction Amount",100L)
  action_key<-c("generated_internal_id","Mod","Action Date")
  # A tied value on a page edge can repeat one record and omit a different record of
  # equal size. Re-query by award ID on a different grid. Never just drop repeats.
  if(anyDuplicated(rows[action_key])>0) {
    message("Rechecking tied pages in ",m)
    rows<-read_pages("Award ID",93L)
  }
  stopif(anyDuplicated(rows[action_key])>0,"Contract action key collision. Review ",m)
  require_cols(rows,c(usa_fields,"generated_internal_id"))
  x<-rows |> transmute(month=m,action=`Action Date`,department=if_else(`Awarding Agency`==departments[1],"HHS","VA"),
    agency=`Awarding Sub Agency`,psc=product_or_service_code,award_id=`Award ID`,mod=Mod,award_type=`Award Type`,
    recipient=clean(`Recipient Name`),uei=`Recipient UEI`,obligation=as.numeric(`Transaction Amount`),
    description=clean(`Transaction Description`),key=generated_internal_id,
    url=paste0("https://www.usaspending.gov/award/",generated_internal_id))
  same_month(x$action,m)
  stopif(any(!rows[["Awarding Agency"]]%in%departments)||any(!x$psc%in%"6640")||nrow(x)!=n,
         "USAspending filter or record count mismatch in ",m)
  stopif(anyNA(x$obligation)||abs(sum(x$obligation)-net)>.015,
         "USAspending transactions do not tie to spending_over_time in ",m,". Rerun in fresh cache.")
  message("HHS + VA   ",m,"   ",n," actions   $",round(net))
  list(data=x,audit=tibble(month=m,api_actions=n,api_net=net,rebuild=sum(x$obligation)))
}
pull_usa<-function(months,asof,freeze_before) {
  m<-map(rev(months),function(m)pull_usa_month(m,revkey(m,asof,freeze_before)))
  list(data=bind_rows(map(m,"data")),audit=bind_rows(map(m,"audit")))
}
# Records are grouped by NSF Award Search date, not grant start date. Cumulative dollars are
# deliberately separated from the monthly count and do not represent transaction flows.
nsf_url<-"https://www.research.gov/awardapi-service/v1/awards.json"
nsf_slice<-function(a,b,rev) {
  q<-list(dateStart=format(a,"%m/%d/%Y"),dateEnd=format(b,"%m/%d/%Y"),rpp="1000",offset="0",
     printFields="id,date,title,agency,transType,awardeeName,fundsObligatedAmt,estimatedTotalAmt,program")
  j<-decode(fetch(paste("nsf0",rev,a,b,sep="/"),nsf_url,query=q,spacing=.6))
  stopif(is.null(j$response),"Invalid NSF API reply")
  x<-j$response$award
  n<-j$response$metadata$totalCount
  stopif(is.null(n)||!identical(as.integer(j$response$metadata$offset),0L),"Missing NSF count or wrong offset")
  if(n==0)return(tibble())
  stopif(!is.data.frame(x)||nrow(x)!=min(1000,n),"NSF response size mismatch")
  if(n>1000) {
    stopif(a==b,"NSF day at page ceiling")
    mid<-a+floor(as.numeric(b-a)/2)
    whole<-bind_rows(nsf_slice(a,mid,rev),nsf_slice(mid+1,b,rev))
    stopif(nrow(whole)!=n,"NSF split changed during collection. Check agency scope and date filters.")
    return(whole)
  }
  require_cols(x,c("id","date","agency","title","transType","awardeeName","fundsObligatedAmt"))
  if(!"program"%in%names(x))x$program<-NA_character_
  if(!"estimatedTotalAmt"%in%names(x))x$estimatedTotalAmt<-NA_real_
  y<-x |> transmute(id=as.character(id),award_date=as.Date(date,"%m/%d/%Y"),month=ym(award_date),
    agency,transaction=transType,org=awardeeName,title=clean(title),program=clean(program),
    estimated_cost=as.numeric(estimatedTotalAmt),cumulative_obligations=as.numeric(fundsObligatedAmt),
    mri=str_detect(paste(title,program),regex("(^|[ :])MRI[ :\\-]|Major Research Instrumentation",TRUE))&
          !str_detect(title,regex("magnetic resonance",TRUE) ) |
          str_detect(program,regex("Major Research Instrumentation",TRUE)),
    url=paste0("https://www.nsf.gov/awardsearch/showAward?AWD_ID=",id))
  stopif(anyNA(y$award_date)||any(y$award_date<a|y$award_date>b),"NSF ignored date window")
  y
}
pull_nsf<-function(months,asof,freeze_before) {
  parts<-map(rev(months),function(m) {
    x<-nsf_slice(first_day(m),last_day(m),revkey(m,asof,freeze_before))
    y<-if(nrow(x))filter(x,agency=="NSF") else x
    message("NSF ",m,"    ",nrow(y)," records")
    list(data=y,audit=tibble(month=m,response_records=nrow(x),records=nrow(y)))
  })
  out<-bind_rows(map(parts,"data")); check_unique(out,"id")
  list(data=out,audit=bind_rows(map(parts,"audit")))
}
