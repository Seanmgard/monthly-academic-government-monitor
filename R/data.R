# Authoritative register, common observation table, release checks and source-level exports.
source_register<-function(s) {
  p<-s$cfg$panel
  base<-tibble(
    source=c("U.S. Treasury","NIH RePORTER","PubMed","NSF Award Search","USAspending"),
    figures=c("1","2, 4, 5","3, 8, 9 + papers","6","7"),
    url=access_urls[1:5],
    product=c("Monthly Treasury Statement, Table 5","RePORTER v2 Projects","NCBI E-utilities",
              "Research.gov Award API v1","Search API v2"),
    time_field=c("record_date","award_notice_date","EDAT / PubStatus=pubmed","date","Action Date"),
    measure=c("NIH current_month_net_outly_amt in USD. One record per calendar month.",
      "Positive parent grant dollars and application IDs. New RP awards are Type 1. Split on multiyear_award_flag. S10 is a subset. Search project titles and abstracts using nih_mention_rules.",
      "Distinct screened article PMIDs by month of entry. Total PubMed records provide the comparison. Reviews stay in the main series.",
      "Count distinct NSF IDs across all fields. Flag Major Research Instrumentation with title and program keywords.",
      "Sum signed transaction obligations for HHS and VA prime contracts, including negative modifications. Match six fixed recipient groups."),
    population=c("classification_desc = National Institutes of Health. Agency-wide net cash outlays.",
      "NIH, fiscal year matches notice, no subproject, CO OR OT RC RP SB TI TR mechanisms. Exclude OT2 and OT3.",
      sprintf("%d searches. %d named, %d theme, %d affiliation. Remove books, preprints, flagged notices and affiliation-only hits.",
           nrow(p),sum(p$Scope=="Named"),sum(p$Scope=="Theme"),sum(p$Scope=="Institution")),
      "agency = NSF. dateStart to dateEnd inclusive. Reported obligations are cumulative and excluded from flow measures.",
      "Award type A, B, C or D. PSC 6640, laboratory equipment and supplies. All in-scope recipients count toward the total."),
    pull=c("Repull all 38 months after the Treasury release.","Monthly. Requery the most recent four months.",
      "Monthly. Refresh recent searches and metadata. Recheck every current-month result set.",
      "Monthly. Requery the most recent four months.","Monthly. Requery the most recent four months and reconcile transaction totals."),
    endpoint=c(mts_url,nih_url,paste0(eutils,"esearch.fcgi | ",eutils,"efetch.fcgi"),nsf_url,
      paste0(usa_base,"{spending_by_transaction, spending_by_transaction_count, spending_over_time}/")),
    first_month=shift(s$end,-37),last_month=s$end,assembled=s$core_asof,
    rows=c(nrow(s$mts),nrow(s$nih),nrow(s$papers),nrow(s$nsf),nrow(s$fed$data)),
    unit=c("agency months","returned applications","unique articles before screening","NSF IDs","contract actions"))
  bind_rows(base,eu_register(s))
}
eu_register<-function(s){
  e<-s$europe
  daily<-tibble(
    source=c("EC CORDIS","UKRI Gateway to Research"),
    figures="10",url=access_urls[6:7],
    product=c("Horizon Europe, project / organization / legalBasis CSVs","Gateway to Research v3, awards and organisations"),
    time_field=c("ecSignatureDate","startDate, ISO date as supplied"),
    measure=c("Positive netEcContribution in EUR by recipient country. Group on EC signature. Count distinct projects. Combine HES and REC only for the Health comparison. Retain both components.",
      "Full totalGrantValue in GBP by start date. Distinct /1 references, split by MR or BB code. Includes entries without a named funder. No cash series."),
    population=c("EU27 HES (education) and REC (research organisations). Health subset uses legalBasis HORIZON.2.1 or a child. Keep signed history across statuses.",
      "UK lead, type Academic. Research Grant or Research and Innovation. Match MR or BB after any UKRI/ prefix in financeAwardId. All funder names."),
    pull=c("Monthly full archive. Rolling year through issue less two months. Repull 48 months.",
       "Monthly. Page all start years covering 48 months. Check organisation type and release date. Same window as CORDIS."),
    endpoint=c(cordis_url,paste0(gtr_base,"/awards | ",gtr_base,"/organisations/{leadOrgId}")),
    first_month=e$months[1],last_month=e$cut,assembled=s$core_asof,
    rows=c(sum(e$eu$reason=="In scope"),sum(e$uk$reason=="In scope")),
    unit=c("HES + REC allocations","eligible starts"))
  if(is.null(e$uk))daily<-slice(daily,1L)
  a<-e$annual;v<-herd_info(herd_panel(a,s$end))
  bind_rows(daily,tibble(source="Eurostat",figures="10 companion",url=access_urls[8],
     product="rd_e_gerdfund, funding source and performer",time_field="Annual performance year",
     measure="R&D in higher education and government institutions. Separate all-source from domestic government-funded expenditure.",
     population="A, MIO_EUR. EU27 HES and GOV. TOTAL, GOV, GOV_GUF, GOV_DIR and ROW_EC. Keep flags and distinct common years.",
     pull=paste0("Check monthly. Annual data only. Spending ",v$year,". Funding mix ",v$mix,". Updated ",unique(a$updated),"."),
     endpoint=paste0(stat_root,stat_query[1]),
     first_month="2016",last_month=as.character(max(s$states$long$year[s$states$long$dataset=="rd_e_gerdfund"])),assembled=s$states$asof,
     rows=sum(s$states$long$dataset=="rd_e_gerdfund"),unit="annual observations or flags"),health_register(s),state_register(s))
}
monthly_grid<-function(s,d) {
  u<-d$contracts |>group_by(month) |>summarise(HHS=sum(obligation[department=="HHS"]),VA=sum(obligation[department=="VA"]),
     net_obligations=sum(obligation),actions=n(),.groups="drop")
  d$nih |> select(month,outlays,awards,new_rp,renew_rp,cont_rp,myf_usd,non_myf,myf_share,new_rp_usd,new_rp_myf,new_rp_myf_usd,s10,s10_usd,contact_pis,all_pis) |>
    left_join(select(d$breadth$summary,month,higher,pct_up,cohort_usd=current,cohort_yoy=growth),by="month") |>
    left_join(select(d$nsf,month,nsf=records,mri),by="month") |>left_join(u,by="month") |>
    left_join(select(d$publications$all,month,pubmed=screened,all_pubmed),by="month") |>
    mutate(across(c(outlays,awards,new_rp,new_rp_usd,new_rp_myf,new_rp_myf_usd,nsf,net_obligations,pubmed,all_pubmed),r3,.names="{.col}_3m"),
       across(ends_with("_3m"),yoy,.names="{.col}_yoy"),
       mean_grant=safe_avg(new_rp_usd_3m,new_rp_3m),
       avg_ex_myf_usd=safe_avg(new_rp_usd_3m-new_rp_myf_usd_3m,new_rp_3m-new_rp_myf_3m),
       avg_ex_myf_yoy=yoy(avg_ex_myf_usd),s10_12m=as.numeric(stats::filter(s10,rep(1,12),sides=1)),
       s10_usd_12m=as.numeric(stats::filter(s10_usd,rep(1,12),sides=1)))
}
history_revisions<-function(cur,s,prior_path=NULL,eu=FALSE){
  # An optional overlap report compares saved releases. Never use old values to backfill the latest issue.
  empty<-tibble(month=character(),measure=character(),previous=numeric(),latest=numeric(),difference=numeric(),previous_run=character())
  if(is.null(prior_path))return(empty)
  old_file<-file.path(prior_path,"data",if(eu)"europe_monthly.csv" else "monthly.csv")
  if(!file.exists(old_file))return(empty)
  old<-suppressMessages(read_csv(old_file,progress=FALSE,show_col_types=FALSE))
  series<-c("outlays","awards","new_rp","s10","s10_usd","nsf","net_obligations","pubmed","all_pubmed")
  if(eu)series<-c("eu_eur","health_eur","projects","health_projects","rec_eur","uk_gbp","mr_gbp","bb_gbp","starts","mr_starts","bb_starts","unlabelled_gbp","unlabelled_starts")
  if(!all(c("month",series)%in%names(old)))return(empty)
  gather<-function(tab,name)tab |> select(month,all_of(series)) |>
    pivot_longer(-month,names_to="measure",values_to=name)
  gather(cur,"latest") |>inner_join(gather(old,"previous"),by=c("month","measure")) |>
    mutate(difference=latest-previous,previous_run=basename(prior_path)) |>
    filter(abs(difference)>.005) |>select(all_of(names(empty))) |>arrange(desc(month),measure)
}
validation_table<-function(s,d,ctx) {
  x<-s$nih |>filter(reason=="In scope");p<-s$papers;h<-s$hits;ns<-s$nsf
  m<-s$end;r<-months_to(m,3);v<-months_to(m,12)
  count<-function(label,a,b,unit="records",tol=0) {
    tibble(check=label,actual=as.numeric(a),expected=as.numeric(b),unit=unit,
       result=if(is.finite(a)&&is.finite(b)&&abs(a-b)<=tol)"PASS" else "FAIL")
  }
  check<-function(label,flag)count(label,as.integer(isTRUE(flag)),1,"true")
  test<-bind_rows(
    count("Monthly Treasury Statement coverage",n_distinct(s$mts$month),38,"months"),
    count("Treasury cash reconciliation",sum(d$nih$outlays),sum(s$mts$outlays),"USD",.01),
    count("Distinct NIH application IDs",n_distinct(s$nih$appl_id),nrow(s$nih)),
    count("Eligible grant notices",sum(d$nih$notices),nrow(x)),
    count("Grant text screened once per eligible notice",sum(!is.na(x$mention_ids)&!is.na(x$abstract_available)),nrow(x)),
    check("Grant text rulebook matches the snapshot",identical(s$mention_rules,grant_dictionary())),
    check("At least 95 percent abstract coverage by FY",all(grant_text_coverage(s$nih)$coverage>=.95)),
    count("NIH multiyear split reconciles",sum(d$nih$myf_usd+d$nih$non_myf),sum(x$amount),"USD",.01),
    count("Legitimate multiyear flags",sum(x$myf%in%c("Y","N")),nrow(x)),
    count("S10 applications",n_distinct(d$instruments$appl_id),sum(x$activity=="S10")),
    count("Fixed cohort across every month",nrow(d$breadth$detail),50*38,"org-months"),
    check("All academic recipients represented",all(d$breadth$summary$recipients==50)),
    count("NSF response windows, including zeros",n_distinct(s$nsf_status$month),38,"months"),
    count("NSF award IDs tie to reported rows",n_distinct(ns$id),sum(s$nsf_status$records)),
    count("USAspending time windows",n_distinct(s$fed$audit$month),38,"months"),
    count("Contract counts tie to the API",nrow(s$fed$data),sum(s$fed$audit$api_actions)),
    count("Largest monthly contract difference",max(abs(s$fed$audit$rebuild-s$fed$audit$api_net)),0,"USD",.015),
    count("PMID plus topic pairs, including books",nrow(h)+nrow(s$excluded_hits),sum(s$search$records)),
    count("PubMed XML articles with a search match",n_distinct(h$pmid),nrow(p)),
    count("No unapproved query warnings",sum(!s$search$warnings%in%c("","No items found.")),0),
    count("Current-month searches rechecked",n_distinct(s$control$ID),nrow(s$cfg$panel),"queries"),
    count("Recheck differences by PMID",sum(s$control$only_search+s$control$only_xml),0),
    count("PubMed benchmark months",n_distinct(s$background$month),38,"months"),
    check("No preprints or flagged notices in total",!any(p$in_panel & (p$preprint|p$notice))),
    count("Every PMID in the grant links is present",sum(!s$grants$pmid%in%p$pmid),0),
    count("F1. Latest three months of net outlays",sum(s$mts$outlays[s$mts$month%in%r]),ctx$summary$current[1]*1e9,"USD",.01),
    count("F2. Latest three months of grants",sum(x$amount[x$month%in%r]),ctx$summary$current[2]*1e9,"USD",.01),
    count("F3. Unique screened records",n_distinct(p$pmid[p$month%in%r&p$in_panel]),ctx$summary$current[3]),
    count("F4. New RP notices",sum(x$month%in%r&x$type=="1"&x$mechanism=="RP"),ctx$summary$current[4]),
    count("F5. Fixed categories cover all S10 awards",sum(ctx$ex[[5]]$latest),sum(x$month%in%v&x$activity=="S10")),
    count("F6. NSF current three-month record count",sum(ns$month%in%r),ctx$summary$current[6]),
    count("F7. HHS + VA obligations",sum(tail(ctx$ex[[7]]$HHS+ctx$ex[[7]]$VA,1))*1e6,
        sum(s$fed$audit$api_net[s$fed$audit$month%in%r]),"USD",.02),
    count("F8. Six fixed themes",nrow(ctx$ex[[8]]),6,"themes"),
    count("F9. Three named platform screens",length(ctx$keys[[9]]),3,"platforms"))
  ids<-s$cfg$charts$ID
  featured<-map_dfr(ids,function(id){
    hit<-h$pmid[h$ID==id]
    q<-d$publications$topics |>filter(ID==id,month==m)
    count(paste0(id,". Three-month PMID reconciliation"),sum(p$pmid%in%hit&p$month%in%r&p$in_panel),q$trailing)
  })
  bind_rows(test,featured,validate_europe(s,d,ctx,count,check),health_checks(s,d,ctx,count,check),state_checks(s,d,ctx,count,check)) |> mutate(actual=round(actual,4),expected=round(expected,4))
}
source_tables<-function(s,d,ctx,prior=NULL) {
  p<-s$papers;m<-s$end;monthly<-monthly_grid(s,d)
  reading<-p |>filter(month==m) |>
    select(pmid,url,title,score,in_panel,journal,edat,epub,issue_date,first_author,read_first,named,topics,
           named_tickers,watch_tickers,workflows,comparison,clinical_evidence,review_article,preprint,notice,
           first_affiliation,doi,older_deposit,types)
  metrics<-map_dfr(seq_along(ctx$tables),function(i)ctx$tables[[i]] |>mutate(figure=i,.before=1))
  vintage<-if(!is.null(s$provenance))s$provenance else tibble(month=monthly$month,route="API or response cache",source_snapshot="",article_flags_reused=0L)
  c(list(nih_mention_rules=s$mention_rules,nih_matches=grant_matches(s$nih,s$mention_rules),
       nih_text_coverage=grant_text_coverage(s$nih),sources=source_register(s),validation=validation_table(s,d,ctx),monthly=monthly,history_source=vintage,
       revisions=bind_rows(history_revisions(monthly,s,prior),history_revisions(d$europe$monthly,s,prior,TRUE),annual_revisions(s$europe$annual,prior),health_revisions(s$health,d$health,prior),state_revisions(d,prior)),
       eurostat_herd=s$europe$annual,europe_monthly=d$europe$monthly,europe_countries=d$europe$countries,eu_country_months=d$europe$geo_month,
       uk_grant_summary=d$europe$british,europe_releases=s$europe$releases,cordis_archive=s$europe$cordis,
       cordis_allocations=s$europe$eu,cordis_scope=d$europe$eu_screen,
       uk_awards=s$europe$uk,uk_scope=d$europe$uk_screen,uk_query_audit=s$europe$gtr,
       indicators=ctx$summary,figure_tables=metrics,
       coverage=d$coverage,treasury=s$mts,nih_monthly=d$nih,nih_notices=s$nih,
       nih_scope=s$nih |>count(reason,name="applications"),top50_breadth=d$breadth$summary,
       top50_panel=d$breadth$detail,upcoming_project_ends=project_watch(s),s10_grants=d$instruments,
       nsf_monthly=d$nsf,nsf_awards=s$nsf,nsf_audit=s$nsf_status,
       contracts=d$contracts,contracts_audit=s$fed$audit,contracts_monthly=d$federal$monthly,
       supplier_obligations=d$federal$supplier,departments=d$federal$department,
       pubmed_monthly=d$publications$all,workflow_monthly=d$publications$flow,
       topic_monthly=d$publications$topics,reading=reading,shortlist=d$shortlist,featured=ctx$feature,
       papers=p,pubmed_hits=s$hits,grants=s$grants,matched_cores=matched_cores(s),
       query_definitions=s$cfg$panel,search_log=s$search,pubmed_controls=s$control,
       books_excluded=s$books,excluded_hits=s$excluded_hits,chart_topics=s$cfg$charts,
       supplier_groups=s$cfg$groups,supplier_aliases=s$cfg$aliases,
       technology_terms=s$cfg$tech,platform_terms=s$cfg$mfr,academic_cohort=s$cfg$cohort),health_exports(s$health,d$health,s$europe),state_exports(s,d,prior))
}
write_tables<-function(tab,folder) {
  dest<-mkdir(file.path(folder,"data"))
  stopif(any(tab$validation$result!="PASS"),"Data checks failed.")
  index<-imap_dfr(tab,function(x,k) {
    name<-paste0(k,if(nrow(x)>5000)".csv.gz" else ".csv")
    path<-csv(x,file.path(dest,name))
    tibble(file=name,rows=nrow(x),columns=ncol(x),sha256=sha(path))
  })
  csv(index,file.path(dest,"manifest.csv"))
  invisible(index)
}

validate_europe<-function(s,d,ctx,count,check) {
  e<-s$europe;q<-d$europe;g<-q$monthly;n<-q$countries;u<-q$british
  raw<-e$eu |>filter(month%in%months_to(e$cut,12),activityType=="HES")
  uk<-e$uk |>filter(reason=="In scope",month%in%months_to(e$cut,12))
  t<-ctx$tables[[10]];ex<-ctx$ex[[10]]
  country_totals<-q$geo_month |>filter(activityType=="HES") |>
    group_by(month) |>summarise(allocated=sum(eur),.groups="drop") |>arrange(month)
  # Rebuild the whole plotted history from monthly flows without a rolling-window function.
  compare<-function(y,vals) {
    changes<-map_dbl(ex$period,function(end){
      amount<-function(k)sum(y[g$month%in%months_to(k,12)])
      amount(end)/amount(shift(end,-12))-1
    })
    all(is.finite(changes))&&max(abs(changes-vals))<1e-9
  }
  bind_rows(count("European series coverage",n_distinct(g$month),48,"months"),
    check("Europe uses the two-month lag",identical(tail(g$month,1),shift(s$end,-2))&&ctx$eu_end==e$cut),
    check("European releases dated after the cut",all(e$releases$release>as.character(last_day(e$cut))&
      e$releases$release<=s$asof)),
    count("Eurostat common-year country coverage",sum(n$herd_eur>0&n$gov_eur>=0),27,"countries"),
    check("Eurostat funding share bounds",all(n$gov_share>=0&n$gov_share<=1)),
    count("Eurostat EU27 expenditure weights",sum(n$herd_share),1,"share",.00000001),
    check("Eurostat separate, complete common years",n_distinct(n$herd_year)==1&&n_distinct(n$mix_year)==1&&all(n$mix_year<=n$herd_year)),
    count("Eurostat latest spend matches source",sum(n$herd_eur),sum(e$annual$eur[e$annual$source=="TOTAL"&e$annual$year==n$herd_year[1]]),"EUR",.01),
    count("Eurostat government component matches source",sum(n$gov_eur),sum(e$annual$eur[e$annual$source=="GOV"&e$annual$year==n$mix_year[1]]),"EUR",.01),
    count("EU27 countries in the fixed panel",n_distinct(n$country),27,"countries"),
    count("EU27 HES and REC country history",nrow(q$geo_month),48*27*2,"rows"),
    count("EU27 monthly country allocation residual",max(abs(g$eu_eur-country_totals$allocated)),0,"EUR",.01),
    check("Horizon Health is a subset of HES",all(g$health_eur<=g$eu_eur&g$health_eur>=0)),
    count("F10. HES net allocations from source rows",sum(raw$netEcContribution),t$current[1]*1e9,"EUR",.01),
    count("F10. Health allocations from source rows",sum(raw$netEcContribution[raw$health]),t$current[4]*1e6,"EUR",.01),
    count("Horizon projects in Europe backup",n_distinct(raw$projectID),ctx$europe$current$projects_12m),
    count("EU27 HES prior country total",sum(n$hes_eur_prior),t$prior[1]*1e9,"EUR",.01),
    count("EU27 REC country total",sum(n$rec_eur),tail(g$rec_eur_12m,1),"EUR",.01),
    count("UKRI code and award page reconciliation",sum(e$gtr$records[e$gtr$code%in%c("MR","BB")]),nrow(e$uk)),
    check("UKRI award and organisation releases match",all(e$uk$org_release==e$uk$data_release)),
    check("UKRI original UK academic leads",all(uk$country=="United Kingdom"&uk$type=="Academic"&endsWith(uk$financeAwardId,"/1"))),
    count("F10. Value of UK academic-led starts",sum(uk$totalGrantValue),t$current[3]*1e6,"GBP",.01),
    count("UK starts by unique reference",n_distinct(uk$financeAwardId),ctx$europe$current$starts_12m),
    count("MR and BB value split",ctx$europe$current$mr_gbp_12m+ctx$europe$current$bb_gbp_12m,t$current[3]*1e6,"GBP",.01),
    count("UKRI funding name status reconciliation",max(abs(u$gbp-u$named_councils_gbp-u$other_named_gbp-u$missing_funder_gbp)),0,"GBP",.01),
    check("F10. All 24 EU27 growth points",compare(g$eu_eur,ex$eu27_yoy)),
    check("F10. All 24 Health growth points",compare(d$states$participants$monthly$both,ex$health_yoy)),
    check("F10. All 24 UK growth points",compare(g$uk_gbp,ex$uk_yoy)))
}

annual_revisions<-function(annual,prior=NULL) {
  if(is.null(prior))return(NULL)
  f<-file.path(prior,"data","eurostat_herd.csv")
  if(!file.exists(f))return(NULL)
  previous<-suppressMessages(read_csv(f,show_col_types=FALSE,progress=FALSE)) |>
    select(year,country,source,previous=eur)
  annual |>select(year,country,source,latest=eur) |>
    inner_join(previous,by=c("year","country","source"),relationship="one-to-one") |>
    transmute(month=as.character(year),measure=paste("HERD",country,source,"eur",sep="_"),
       previous,latest,difference=latest-previous,previous_run=basename(prior)) |>
    filter(abs(difference)>.005) |>arrange(desc(month),measure)
}
