# The pipeline separates network retrieval, analytical tables and the publishing layer.
# In replay mode the source tables and dictionaries are frozen together.
get_inputs<-function(folder="inputs") {
  f<-file.path(folder,"Monitor_inputs.xlsx")
  read_sheet<-function(n) suppressMessages(readxl::read_excel(f,sheet=n,skip=3,col_types="text",trim_ws=TRUE)) |>
    mutate(across(everything(),clean))
  p<-prepare_panel(read_sheet("Searches")); ch<-read_sheet("Chart topics")
  check_unique(ch,"ID");check_unique(ch,c("Chart","Order"))
  stopif(sum(ch$Chart=="Themes")!=6||sum(ch$Chart=="Platforms")!=3||
        !all(ch$ID%in%p$ID)||any(nchar(ch$Label)>22),"Use six enabled themes and three named platforms with short labels")
  ch<-ch |> arrange(Chart,Order) |> left_join(select(p,ID,Scope),by="ID")
  stopif(any(ch$Scope!=ifelse(ch$Chart=="Themes","Theme","Named")),"Chart ID does not match the requested scope")
  stopif(any(str_detect(p$Tickers[p$Scope=="Named"]," ")),"Use a single owner tag on each Named search")
  files<-c(f,file.path(folder,"Academic_cohort.csv"))
  leaders<-txt_csv(files[2]) |> mutate(rank=as.integer(rank),base_usd=as.numeric(base_usd),base_fy=as.integer(base_fy))
  check_unique(leaders,"org_id")
  stopif(!setequal(leaders$rank,1:50)||!all(leaders$base_fy==2024)||anyNA(leaders$base_usd)||
         any(!nzchar(leaders$org_id))||nrow(leaders)!=50L,"Review fixed FY2024 academic cohort")
  coverage<-read_sheet("Coverage");check_unique(coverage,"Ticker")
  stopif(any(coverage$Ticker==""|coverage$Company==""),"Empty coverage label")
  rules<-read_sheet("Suppliers")
  stopif(any(!rules$Enabled%in%c("Yes","No"))||any(!rules$Mode%in%c("Exact","Prefix")),"Check supplier rule settings")
  aliases<-supplier_map(rules)
  stopif(any(aliases$Supplier==""|aliases$Watch==""|aliases$norm==""),"Check for blank supplier mapping")
  check_unique(distinct(aliases,Supplier,Watch),"Supplier")
  groups<-read_sheet("Chart suppliers") |> arrange(Order)
  check_unique(groups,"Supplier");check_unique(groups,"Label")
  stopif(!setequal(groups$Order,as.character(1:6))||nrow(groups)!=6||
    !all(groups$Supplier%in%aliases$Supplier)||any(nchar(groups$Label)>17),"Review six supplier labels")
  ids<-c("D01","D02","D03","D04","D05","D08","D09","G03","G04","G05","G09","A01","A05","A07")
  stopif(!all(ids%in%p$ID),"A paper rule is missing an enabled ID. Review R/selection.R.")
  list(panel=p,charts=ch,coverage=coverage,cohort=leaders,groups=groups,
       aliases=aliases,tech=read_sheet("Technology"),mfr=read_sheet("Platforms"),
       fingerprint=digest::digest(vapply(files,sha,character(1),USE.NAMES=FALSE),algo="sha256"))
}
# Only the settings used for collection and tagging affect reuse. Editing the
# instructions or formatting in the control file leaves those settings intact.
same_definitions <- function(a,b) {
  fields <- setdiff(names(a),"fingerprint")
  length(fields)>0L && setequal(fields,setdiff(names(b),"fingerprint")) &&
    identical(a[fields],b[fields])
}
asof_check<-function(d) {
  stopif(!grepl("^[0-9]{4}-(0[1-9]|1[012])$",d)||last_day(d)>=Sys.Date(),"Select a completed month in YYYY-MM format.")
}
pull_control<-function(p,hits,papers,m,asof,ids) {
  map(ids,function(id){
    q<-p$query[p$ID==id]
    control<-search_ids(q,first_day(m),last_day(m),asof)
    expected<-setdiff(control$ids,papers$books$pmid)
    got<-hits$pmid[hits$ID==id & hits$pmid%in%papers$papers$pmid[papers$papers$month==m]]
    tibble(ID=id,edat_month=m,esearch=length(expected),xml=length(got),
      only_search=length(setdiff(expected,got)),only_xml=length(setdiff(got,expected)))
  }) |> bind_rows()
}
# Start from the most recent eligible snapshot to avoid downloading unchanged history.
# The normalized archive has no abstract text. Preserve its flags only for unchanged PMIDs.
seed_path<-function(root,end) {
  if(!dir.exists(root))return(NULL)
  paths<-list.dirs(root,full.names=TRUE,recursive=FALSE)
  key<-substr(basename(paths),1,7)
  valid<-grepl("^[0-9]{4}-[01][0-9]",key)&key<=end&key>=shift(end,-33)&
    file.exists(file.path(paths,"source_tables.rds")) & file.exists(file.path(paths,"SHA256"))
  if(!any(valid))return(NULL)
  paths<-paths[valid]
  paths[order(substr(basename(paths),1,7),file.info(file.path(paths,"source_tables.rds"))$mtime,decreasing=TRUE)[1]]
}
unchanged_articles<-function(seed,query,history) {
  if(is.null(seed)||!length(history))return(character())
  old<-seed$hits;new<-query$hits;by<-c("ID","pmid")
  changed<-union(anti_join(old,new,by=by)$pmid,anti_join(new,old,by=by)$pmid)
  candidates<-seed$papers$pmid[seed$papers$month%in%history]
  setdiff(candidates,union(query$recent_ids,changed))
}
collect<-function(end,inputs="inputs",asof=as.character(Sys.Date()),reuse=TRUE,seed_file=NULL) {
  asof_check(end);cfg<-get_inputs(inputs)
  freeze<-shift(end,-3);base<-months_to(end,38)
  # Check the monthly release before any expensive download.
  mt<-pull_mts(base,asof)
  states<-states_pull(asof,inputs)
  europe<-pull_europe(end,asof,state_herd(states$long))
  health<-health_pull(end,asof,inputs)
  states$agencies<-agency_pull(end,asof)
  seed<-if(reuse&&!is.null(seed_file))load_snapshot(seed_file) else NULL
  if(!is.null(seed)&&(!same_definitions(seed$cfg,cfg)||!identical(seed$mention_rules,grant_dictionary())||seed$end>end||seed$asof>asof)) {
    message("No matching source definitions for the selected snapshot. Rebuilding under this workbook.")
    seed<-NULL
  }
  hist<-if(is.null(seed))character() else intersect(base[base<freeze],seed$mts$month)
  fresh<-setdiff(base,hist)
  if(length(hist))message("Reusing ",length(hist)," government history months from ",seed_file,". Re-querying ",length(fresh)," months.")
  a<-pull_nih(fresh,asof,freeze);fed<-pull_usa(fresh,asof,freeze);ns<-pull_nsf(fresh,asof,freeze)
  if(length(hist)){
    a<-bind_rows(filter(seed$nih,month%in%hist),a) |>arrange(notice,appl_id)
    fed$data<-bind_rows(fed$data,filter(seed$fed$data,month%in%hist))
    fed$audit<-bind_rows(fed$audit,filter(seed$fed$audit,month%in%hist))
    ns$data<-bind_rows(ns$data,filter(seed$nsf,month%in%hist))
    ns$audit<-bind_rows(ns$audit,filter(seed$nsf_status,month%in%hist))
  }
  a<-eligible_nih(a)
  # Use the current search definitions throughout. New or reclassified PMIDs are always hydrated.
  s<-search_panel(cfg$panel,base,asof,freeze)
  stopif(any(!s$audit$warnings%in%c("","No items found.")),
         "Check PubMed query translations. Run audit_searches() to review warnings.")
  keep<-unchanged_articles(seed,s,hist)
  prior_file<-file.path(cache_home,"latest_metadata.rds")
  prior<-if(reuse&&file.exists(prior_file))readRDS(prior_file) else NULL
  same_vintage<-!is.null(prior)&&identical(prior$vintage,asof)
  # Hydrate again across all four current months on a new retrieval date.
  if(length(keep))message("Reusing metadata and flags for ",length(keep)," unchanged earlier articles.")
  pm<-fetch_pm(setdiff(s$hits$pmid,keep),asof,prior,if(same_vintage)"9999-12" else if(length(keep))"0000-00" else freeze)
  pm$vintage<-asof
  controls<-pull_control(cfg$panel,s$hits,pm,end,asof,cfg$panel$ID)
  stopif(any(controls$only_search+controls$only_xml>0),"Check PubMed date boundaries and in-flight index changes")
  background<-pubmed_background(base,asof,freeze)
  if(reuse)saveRDS(pm,prior_file,compress=FALSE)
  h<-s$hits |>filter(!pmid%in%pm$books$pmid)
  art<-paper_labels(pm$papers,filter(h,!pmid%in%keep),cfg$panel) |>
    mutate(first_affiliation=str_squish(str_replace_all(first_affiliation,"[^ ]+@[^ ]+",""))) |>select(-abstract)
  raw_grants<-pm$grants
  if(length(keep)){
    art<-bind_rows(art,filter(seed$papers,pmid%in%keep)) |>arrange(desc(month),desc(score),desc(edat),pmid)
    raw_grants<-bind_rows(raw_grants,seed$grants |>filter(pmid%in%keep) |>select(pmid,grant_id,agency,country))
  }
  # Recompute matches because the 38-month NIH universe moves forward.
  g<-link_nih(raw_grants,filter(a,reason=="In scope"))
  stopif(!setequal(h$pmid,art$pmid),"Paper labels missing")
  provenance<-tibble(month=base,route=if_else(base%in%hist,"Saved history","API or response cache"),
      source_snapshot=if_else(base%in%hist,if(is.null(seed))"" else basename(seed_file),""),
      article_flags_reused=as.integer(table(factor(art$month[art$pmid%in%keep],levels=base))))
  list(mention_rules=grant_dictionary(),end=end,asof=asof,core_asof=asof,cfg=cfg,europe=europe,health=health,states=states,nih=a,mts=mt,nsf=ns$data,nsf_status=ns$audit,fed=fed,
       background=background,papers=art,grants=g,hits=h,search=s$audit,books=pm$books,
       excluded_hits=anti_join(s$hits,h,by=c("ID","pmid")),control=controls,provenance=provenance)
}

audit_searches<-function(end,inputs="inputs",dest="search_audit.csv") {
  asof_check(end);cfg<-get_inputs(inputs)
  a<-search_panel(cfg$panel,months_to(end,38),as.character(Sys.Date()),shift(end,-3))
  csv(a$audit,dest)
}
analyse<-function(s) {
  m<-s$end;cfg<-s$cfg;monthlist<-months_to(m,38)
  a<-nih_metrics(s$nih,s$mts,monthlist)
  b<-breadth(s$nih,monthlist,cfg$cohort)
  inst<-instrument_table(s$nih,cfg$tech,cfg$mfr)
  pp<-paper_metrics(s$papers,s$hits,cfg$panel,monthlist)
  pp$all<-pp$all |> left_join(s$background,by="month") |> mutate(per_100k=1e5*trailing/all_3m)
  u<-s$fed$data |> left_join(tag_suppliers(s$fed$data$recipient,cfg$aliases),by=c("recipient"="vendor"),relationship="many-to-one")
  fed<-fed_metrics(u,m)
  ns<-s$nsf |> group_by(month) |> summarise(records=n(),mri=sum(mri),
    std=sum(transaction=="Standard Grant"),continuing=sum(transaction=="Continuing Grant"),.groups="drop") |>
    complete(month=monthlist,fill=list(records=0L,mri=0L,std=0L,continuing=0L)) |>
    arrange(month) |> mutate(three=r3(records),prior=lag(three,12),growth=ratio(three,prior))
  # Confirm true-zero months came from an explicit queried window, not a join on incomplete data.
  check_unique(s$nih,"appl_id");check_unique(s$nsf,"id");check_unique(u,c("key","action","mod"))
  stopif(!setequal(s$hits$pmid,s$papers$pmid)||any(!s$grants$pmid%in%s$papers$pmid),"Citation join failed")
  stopif(sum(s$search$records)!=nrow(s$hits)+nrow(s$excluded_hits),"PubMed hit audit failed")
  stopif(!identical(as.integer(sum(a$notices)),as.integer(sum(s$nih$reason=="In scope"))),"Award audit failed")
  stopif(any(abs(s$fed$audit$rebuild-s$fed$audit$api_net)>.015),"Procurement reconciliation failed")
  windows<-list(nih=a$month,treasury=s$mts$month,procurement=s$fed$audit$month,
                pubmed=s$background$month,nsf=s$nsf_status$month)
  stopif(!all(map_lgl(windows,~setequal(.x,monthlist)&&length(.x)==38L)),"Incomplete month coverage")
  stopif(!all(s$nsf_status$records==ns$records[match(s$nsf_status$month,ns$month)]),"NSF month counts disagree")
  stopif(is.null(s$europe$annual)||!identical(s$europe$cut,europe_end(m)),
       "Use a snapshot with the correct European cut or run a fresh collection.")
  europe<-europe_metrics(s$europe)
  top<-select_reading(s)
  out<-list(nih=a,breadth=b,instruments=inst,publications=pp,federal=fed,contracts=u,
            nsf=ns,shortlist=top,europe=europe,health=health_metrics(s$health,s$europe,m))
  out$states<-state_metrics(s)
  out$states$agencies<-agency_metrics(s,out$health)
  out$coverage<-coverage_table(s,out)
  out
}
