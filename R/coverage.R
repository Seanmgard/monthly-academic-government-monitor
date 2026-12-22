# One row per coverage name. The three data sources stay in their native units.
# A blank means an applicable screen is absent. A configured screen with no hits gives zero.
coverage_table<-function(s,d) {
  m<-s$end
  now<-months_to(m,3);prior<-months_to(shift(m,-12),3)
  cfg<-s$cfg;panel<-cfg$panel
  issuers<-cfg$coverage |> select(Ticker,Company,Source)
  named<-panel |> filter(Scope=="Named") |> select(ID,Ticker=Tickers)
  themes<-panel |> filter(Scope=="Theme") |> select(ID,Ticker=Tickers) |>
    separate_rows(Ticker,sep=" +") |> distinct()
  owners<-cfg$aliases |> distinct(Supplier,Ticker=Watch)
  check_unique(owners,"Supplier")
  p<-s$papers |> filter(in_panel,month%in%c(now,prior)) |>
    transmute(pmid,current=month%in%now,comparison,
              linked=pmid%in%s$grants$pmid[s$grants$match_in_window])
  x<-s$hits |> inner_join(p,by="pmid",relationship="many-to-one")
  pub<-x |> inner_join(named,by="ID",relationship="many-to-one") |> distinct(Ticker,pmid,.keep_all=TRUE) |>
    group_by(Ticker) |> summarise(named_now=sum(current),named_prior=sum(!current),
      comparison_now=sum(current&comparison),nih_linked_now=sum(current&linked),.groups="drop")
  broad<-x |> inner_join(themes,by="ID",relationship="many-to-many") |> distinct(Ticker,pmid,.keep_all=TRUE) |>
    group_by(Ticker) |> summarise(theme_now=sum(current),theme_prior=sum(!current),.groups="drop")
  contracts<-d$contracts |>filter(month%in%c(now,prior)) |>
    inner_join(owners,by=c("supplier"="Supplier"),relationship="many-to-one") |>
    group_by(Ticker) |> summarise(federal_usd_now=sum(obligation[month%in%now]),
      federal_usd_prior=sum(obligation[month%in%prior]),.groups="drop")
  w<-months_to(m,12);v<-months_to(shift(m,-12),12)
  inst<-d$instruments |> filter(month%in%c(w,v)) |> select(appl_id,month,platform) |>
    separate_rows(platform,sep=" [|] ") |> inner_join(owners,by=c("platform"="Supplier"),relationship="many-to-one") |>
    distinct(Ticker,appl_id,.keep_all=TRUE) |> group_by(Ticker) |>
    summarise(s10_now=sum(month%in%w),s10_prior=sum(month%in%v),.groups="drop")
  inst_tickers<-owners$Ticker[owners$Supplier%in%cfg$mfr[[1]]]
  names<-issuers |> left_join(pub,by="Ticker") |> left_join(broad,by="Ticker") |>
    left_join(contracts,by="Ticker") |>left_join(inst,by="Ticker") |>
    mutate(across(c(named_now,named_prior,comparison_now,nih_linked_now),~if_else(Ticker%in%named$Ticker,coalesce(.x,0L),NA_integer_)),
       across(c(theme_now,theme_prior),~if_else(Ticker%in%themes$Ticker,coalesce(.x,0L),NA_integer_)),
       across(starts_with("federal_"),~if_else(Ticker%in%owners$Ticker,coalesce(.x,0),NA_real_)),
       across(c(s10_now,s10_prior),~if_else(Ticker%in%inst_tickers,coalesce(.x,0L),NA_integer_)),
       named_yoy=ratio(named_now,named_prior),s10_end=m) |>
    select(Ticker,Company,named_now,named_prior,named_yoy,comparison_now,nih_linked_now,theme_now,theme_prior,
       federal_usd_now,federal_usd_prior,s10_now,s10_prior,s10_end,Source)
  check_unique(names,"Ticker")
  names
}
# Forward list based on the last observed parent RP notice. A scheduled end does not
# establish a funding loss. RePORTER end dates can move after a renewal or extension.
project_watch<-function(s) {
  candidates<-s$nih |> filter(reason=="In scope",mechanism=="RP",type%in%c("1","2","5"),
      !is.na(core),nzchar(core)) |>
    arrange(desc(notice),desc(appl_id)) |> distinct(core,.keep_all=TRUE) |>
    mutate(scheduled_end=ym(project_end)) |>
    filter(scheduled_end%in%months_to(shift(s$end,6),6)) |>
    transmute(scheduled_end,core,appl_id,org,institute,activity,last_notice=notice,last_type=type,
       project_end,myf,last_notice_usd=amount,title,url=paste0("https://reporter.nih.gov/project-details/",appl_id))
  check_unique(candidates,"core")
  candidates |> arrange(scheduled_end,desc(last_notice_usd))
}
# One row per matched core. The last award is an entry point for looking up the project,
# not an assertion that the displayed application funded any given PubMed record.
matched_cores<-function(s) {
  links<-s$grants |> filter(match_in_window) |> distinct(core,pmid) |>
    inner_join(select(s$papers,pmid,month),by="pmid",relationship="many-to-one") |>
    group_by(core) |>summarise(current_papers=sum(month==s$end),all_papers=n(),
      current_pmids=join_txt(pmid[month==s$end]),.groups="drop")
  rows<-s$nih |> filter(reason=="In scope") |>semi_join(links,by="core") |>
    arrange(notice,appl_id) |>group_by(core) |>
    summarise(applications=n(),first_notice=first(notice),last_notice=last(notice),
      last_app=last(appl_id),last_org=last(org),last_title=last(title),.groups="drop") |>
    mutate(url=paste0("https://reporter.nih.gov/project-details/",last_app))
  check_unique(rows,"core")
  stopif(!setequal(rows$core,links$core),"Check grant core coverage")
  links |>inner_join(rows,by="core",relationship="one-to-one") |>
    select(core,url,current_papers,current_pmids,all_papers,applications,first_notice,last_notice,last_app,last_org,last_title) |>
    arrange(desc(current_papers),desc(all_papers),core)
}
