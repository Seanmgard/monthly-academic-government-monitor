# RAD-on's public POL-on project feed is cursor-paginated (at most 100 records).
# Keep only non-personal fields in the page cache. No raw applicant or investigator data.
pl_url<-"https://radon.nauka.gov.pl/opendata/polon/projects"
pl_info<-"https://radon.nauka.gov.pl/dane/projekty"
pl_ncn<-"f1244717-78c4-45d5-889f-ea59691bd4ba"
pl_packet<-function(b){
  d<-decode(b,FALSE)
  stopif(is.null(d$pagination$maxCount)||!length(d$results)||length(d$results)>100L,"Review POL-on response metadata.")
  ids<-map_chr(d$results,"projectUuid")
  out<-map_dfr(d$results,function(p){
    # NZ is NCN's life sciences panel family, including agriculture.
    num<-toupper(clean(scalar(p$projectNumber,"")))
    if(!grepl("/NZ[1-9]/",num))return(NULL)
    f<-keep(p$financingInstitutions,~identical(.x$financingInstitutionUuid,pl_ncn))
    if(!length(f))return(NULL)
    lead<-keep(p$implementingInstitutions,~identical(.x$leader,"Tak"))
    host<-if(length(lead)==1L)scalar(lead[[1]]$institutionName) else NA_character_
    org<-if(length(lead)==1L)scalar(lead[[1]]$institutionUuid) else NA_character_
    map_dfr(f,function(v)tibble(uuid=p$projectUuid,reference=num,grant=scalar(v$grantDate),
      starts=scalar(p$projectStartDate),ncn=scalar(v$financingInstitutionName),
      reported=as.character(scalar(v$nationalFunds)),host,org,providers=length(f)))
  })
  list(ids=ids,x=out,expected=d$pagination$maxCount,cursor=scalar(d$pagination$token,""),sha=hsh_raw(b))
}
pl_page_run<-function(asof,first_size=100L){
  cursor<-"";n<-0L;pages<-list();seen<-character()
  for(i in 1:1200){
    size<-if(i==1L)first_size else 100L
    key<-paste0("states/",asof,"/pl_ncn/v1_",if(first_size==100L)"" else paste0("s",first_size,"_"),i,"_",substr(hsh_raw(charToRaw(cursor)),1,12))
    chunk<-cache_eval(key,function(){
       query<-list(resultNumbers=as.character(size))
       if(nzchar(cursor))query$token<-cursor
       pl_packet(get_bytes(pl_url,query,spacing=1.45))
    })
    if(i==1)expected<-chunk$expected
    stopif(chunk$expected!=expected||any(chunk$ids%in%seen)||anyDuplicated(chunk$ids)>0,
        "RAD-on moved during collection. Recheck from a fresh cache before publication.")
    pages[[i]]<-chunk;n<-n+length(chunk$ids)
    if(i%%25==0||i==1||n==expected)message("POL-on pages ",i,"   ",n," of ",expected)
    if(n>=expected||length(chunk$ids)<size||!nzchar(chunk$cursor))break
    seen<-c(seen,chunk$ids)
    cursor<-chunk$cursor
    stopif(!nzchar(cursor),"Truncated POL-on cursor.")
  }
  stopif(n>expected,"POL-on count exceeded the reported total.")
  pages
}
# A single cursor stream may miss entries with identical update times at a page
# boundary. Request a shifted first page through the documented resultNumbers
# parameter only if needed. No cursors are fabricated. Reconcile the union by UUID.
pl_grab<-function(asof) {
  a<-pl_page_run(asof)
  expected<-a[[1]]$expected
  ids<-unlist(map(a,"ids"),use.names=FALSE)
  if(length(ids)<expected) {
    message("POL-on yielded ",length(ids)," of ",expected," unique projects. Checking a shifted set of page boundaries.")
    alt<-pl_page_run(asof,47L)
    stopif(expected!=alt[[1]]$expected,"New POL-on vintage detected during the second query")
    a<-c(a,alt)
  }
  ids<-unlist(map(a,"ids"),use.names=FALSE)
  stopif(n_distinct(ids)!=expected,"POL-on unique project count disagrees after two public page sequences")
  a
}

pl_parse<-function(b,end,day){
  n<-n_distinct(unlist(map(b,"ids")))
  stopif(!length(b)||n!=b[[1]]$expected,"Incomplete POL-on data")
  v<-map_dfr(b,"x") |> distinct()
  stopif(any(!str_detect(toupper(v$ncn),"NARODOWE CENTRUM NAUKI"))||
      anyDuplicated(v$uuid[v$providers==1L])>0L,"Review NCN funder or record versions")
  x<-v |>mutate(year=substr(grant,1,4),pln=num_strict(reported,"PLN")) |>
        group_by(reference) |>summarise(
          reports=n_distinct(uuid),providers=max(providers),distinct_dates=n_distinct(year),
          distinct_amounts=n_distinct(pln),year=first(year),pln=first(pln),
          host=if(n_distinct(org)==1)first(host) else NA_character_,
          org=if(n_distinct(org)==1)first(org) else NA_character_,.groups="drop") |>
        mutate(reason=case_when(providers!=1~"Multiple provider entries",
          distinct_dates!=1|is.na(year)~"Missing or conflicting grant years",
          distinct_amounts!=1~"Conflicting values",!is.finite(pln)|pln<=0~"No positive amount",
          year>=substr(end,1,4)~"Year still open",year<as.character(ag_year(end)-5L)~"Earlier years",
          TRUE~"Included"))
  y<-filter(x,reason=="Included")
  d<-ag_base("PL","PL_NCN",y$reference,y$year,y$pln,y$host,y$org,pl_info) |>
     mutate(scope=str_extract(reference,"NZ[1-9]"),status="Reported",programme="NCN")
  check_unique(d,"reference")
  list(data=d,files=imap_dfr(b,~tibble(country="PL",file=paste0("RAD_",.y),url=pl_url,
       rows=length(.x$ids),sha256=.x$sha)),
     audit=tibble(country="PL",group=c("RAD-on universe","NCN references"),
       published=c(b[[1]]$expected,nrow(x)),screen=c(n,nrow(d)),excluded=c(0L,nrow(x)-nrow(d)),
       note=c("Unique project UUID count verified against POL-on maxCount across pages.",
           "NZ1 to NZ9 including agriculture. Five completed grant years. One positive, unambiguous PLN amount per reference.")),
     pl_check=x |>group_by(year,reason) |>summarise(references=n(),reports=sum(reports),.groups="drop"))
}
