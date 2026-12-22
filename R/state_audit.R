# Count a family of official releases once per country. The programme dictionary
# identifies every individual series, and the file manifest carries every URL.
state_register<-function(s){
  a<-s$states
  k<-names(stat_query)[-1L]
  z<-a$long
  base<-tibble(source=paste0("Eurostat · ",c("Field","Cost","Performer","Mode","COFOG")),
    figures="EU27",url=stat_link(k),product=k,time_field="Year",
    measure=c("Medical and health sciences FORD3, natural sciences FORD1. All funding sources.",
      "Capital expenditure CAP and its instruments and equipment subset CAP_INSTRM. All fields and sources.",
      "University hospitals and institutes. Central and regional government and government-controlled non-profits.",
      "Government R&D appropriations by funding mode. Keep institutional, project and total separate.",
      "General government health R&D expenditure. Total, gross fixed capital formation and intermediate consumption."),
    population=c("Higher education and government performers. Use both only where both reported.",
      "HES and GOV performers separately. Combine only where both reported.",
      "HEST_UNIHOS, HEST_UNIRI, GOV_CTL, GOV_REG and GOV_NPI where available.",
      "INST, PRJ, TOTAL. All objectives. These are budget modes, not a medical allocation.",
      "COFOG GF0705, sector S13, items TE, P51G, P2. Distinct accounting basis from NABS budgets."),
    pull=paste("Monthly release check. Annual EUR. Updated",a$files$updated[match(k,a$files$file)]),
    endpoint=paste0(stat_root,stat_query[k]),
    first_month=map_chr(k,~as.character(min(z$year[z$dataset==.x]))),
    last_month=map_chr(k,~as.character(max(z$year[z$dataset==.x&is.finite(z$eur)]))),
    assembled=a$asof,rows=map_int(k,~sum(z$dataset==.x)),unit="annual observations or flags")
  c<-a$cohesion
  co<-tibble(source="EC · DG REGIO",figures="EU27",url=coh_site,product="Cohesion policy 2021–27 · 3git-md5z",
    time_field="tod_cycle. Check tod_reference_version.",
    measure="Cumulative eligible cost of selected operations and eligible expenditure declared. EU and national share. Track change against previous complete cycle.",
    population="ERDF and JTF Intervention Field 004, 008, 012. Public research centres and higher education. All fields.",
    pull=paste("Monthly release check. No addition of cumulative cycles. Updated",a$files$updated[a$files$file=="cohesion"]),
    endpoint=coh_root,first_month=min(c$period),last_month=max(c$period),assembled=a$asof,rows=nrow(c),unit="programme rows over cycles")
  m<-programme_dictionary();p<-a$agencies
  local<-map_dfr(agency_codes,function(k){
    x<-m |>filter(country==k)
    t<-p$data |>filter(country==k)
    ok<-p$status$loaded[p$status$country==k]
    tibble(source=paste0(k," · ",x$source[1]),figures="EU27",url=x$url[1],
       product=join_txt(x$series,", "),time_field=paste(x$frequency[1],x$basis[1],sep=" · "),
       measure=x$method[1],population=paste(x$name[1],join_txt(x$label,", "),sep=" · "),
       pull=paste(if(ok)"Checked" else "Unavailable",a$asof,"· see programme dictionary and file register."),
       endpoint=x$endpoint[1],first_month=if(ok)min(t$period) else NA_character_,
       last_month=if(ok)max(t$period) else NA_character_,assembled=a$asof,rows=nrow(t),unit="programme observations")
  })
  bind_rows(base,co,local)
}
state_history<-function(d){
  a<-d$states
  annual<-a$wide |>select(-name,-flags,-public_share) |>pivot_longer(-c(year,country),names_to="field",values_to="latest") |>
     transmute(month=as.character(year),measure=paste("EU27",country,field,sep="_"),latest)
  coh<-a$co$history |>select(period,country,plan,selected,declared,fixed_selected,fixed_declared) |>
     pivot_longer(-c(period,country),names_to="field",values_to="latest") |>
     transmute(month=period,measure=paste("REGIO",country,field,sep="_"),latest)
  ag<-a$agencies$series |>transmute(month=period,measure=paste(series,currency,sep="_"),latest=value)
  health<-a$participants$awards |>group_by(month,country) |>summarise(latest=sum(netEcContribution),.groups="drop") |>
    complete(country=names(eu27),month=a$participants$monthly$month,fill=list(latest=0)) |>
    transmute(month,measure=paste0(country,"_Horizon_Health"),latest)
  x<-bind_rows(annual,coh,ag,health) |>arrange(month,measure)
  check_unique(x,c("month","measure"));x
}
state_revisions<-function(d,prior){
  if(is.null(prior))return(NULL)
  f<-file.path(prior,"data",c("eu27_history.csv.gz","eu27_history.csv"))
  if(!any(file.exists(f)))return(NULL)
  old<-read_csv(f[file.exists(f)][1],col_types=cols(month="c",measure="c",latest="d"),progress=FALSE) |>
       rename(previous=latest)
  state_history(d) |>inner_join(old,by=c("measure","month"),relationship="one-to-one") |>
      filter(xor(is.na(previous),is.na(latest))|abs(latest-previous)>.005) |>
      transmute(month,measure,previous,latest,difference=latest-previous,previous_run=basename(prior)) |>
      arrange(desc(month),measure)
}
state_exports<-function(s,d,prior=NULL){
  r<-s$states;z<-d$states;v<-z$participants;g<-r$agencies;q<-z$agencies
  more<-g[setdiff(names(g),c("data","files","audit","status"))]
  c(list(eu27_updates=state_updates(s,d,prior),eu27_summary=z$year,eu27_history=state_history(d),eu27_annual=z$wide,eu27_reporting=z$coverage,
      eu27_pairs=z$comparisons,eu27_values=r$long,eu27_files=r$files,
      cohesion_countries=z$co$current,cohesion_cycles=z$co$eu,cohesion_history=z$co$history,
      cohesion_programmes=z$co$programmes,cohesion_lines=r$cohesion,cohesion_checks=coh_compare(r$cohesion,r$control),
      health_recipients=v$entities,health_country_totals=v$countries,health_participants=v$awards,
      health_examples=v$examples,health_participant_months=v$monthly,health_allocation=v$eu,
      local_institutes=q$institutes,local_keys=local_keys(),national_countries=q$main,national_comparisons=q$all,national_dictionary=q$dictionary,
      national_history=q$series,national_institutes=q$named,national_data=g$data,
      national_status=q$status,national_files=g$files,national_filters=g$audit),more)
}
state_checks<-function(s,d,ctx,count,check){
  r<-s$states;z<-d$states;w<-z$year;v<-z$participants;g<-r$agencies;q<-z$agencies
  p<-v$countries;h<-v$awards
  t<-if(!is.null(ctx$tables))ctx$tables[[10]][c(4,5,2,6,7),] else eu_health_rows(v,s$europe$cut)
  a<-r$long |>filter(year==w$year[1],dataset=="rd_e_gerdfund",detail=="GOV")
  c<-z$co$current;b<-filter(r$cohesion,period==c$period[1]);u<-tail(z$co$eu,1L)
  x<-v$examples
  ctrl<-coh_compare(r$cohesion,r$control)
  code_check<-function(i)check(paste0("Domestic release or disclosed gap · ",eu27[i]),{
    row<-filter(q$main,country==i)
    if(row$loaded)all(is.finite(row$value),nzchar(row$period),nzchar(row$currency),row$checked<=s$asof)
    else all(is.na(row$value),is.na(row$prior),nzchar(row$message))
  })
  bind_rows(
    count("EU27 reference years match government funding coverage",sum(is.finite(w$public_both+w$total_both)),27,"countries"),
    count("Government-funded education and government performers",sum(a$eur),sum(w$public_both),"EUR",.01),
    check("Government-funded fraction is bounded",all(w$public_share>=0&w$public_share<=1)),
    count("All-source expenditure common year",sum(is.finite(w$recent_total)),27,"countries"),
    count("NABS 07 common year in country summaries",sum(is.finite(w$budget_recent)),27,"countries"),
    check("Combined equipment requires two reporters",all(is.na(z$wide$equipment_both)==
           (is.na(z$wide$equipment_gov)|is.na(z$wide$equipment_hes)))),
    check("Combined medical series requires two reporters",all(is.na(z$wide$medical_both)==
           (is.na(z$wide$medical_gov)|is.na(z$wide$medical_hes)))),
    check("Eurostat missing amounts have disclosure flags",all(is.finite(r$long$eur)|nzchar(r$long$flag))),
    count("All EC reporting cells tie to the grouped API",sum(ctrl$match),nrow(ctrl),"cells"),
    count("Cohesion member states",n_distinct(c$country),27,"countries"),
    count("Cohesion programmes in current cycle",nrow(z$co$programmes),n_distinct(b$programme),"programmes"),
    count("Cohesion declared expenditure",sum(c$declared),sum(b$declared),"EUR",.01),
    count("Cohesion total eligible cost selected",sum(c$selected),sum(b$selected),"EUR",.01),
    count("Cohesion fixed investment",sum(c$fixed_selected,na.rm=TRUE),sum(b$selected[b$field=="004"]),"EUR",.01),
    count("Cohesion fixed, intangible and activity totals",u$fixed_selected+u$intangibles+u$activity,u$selected,"EUR",.01),
    count("Change in cumulative selection by country",sum(c$delta_selected),u$delta_selected,"EUR",.01),
    count("Horizon participants by member state",n_distinct(p$country),27,"countries"),
    count("Horizon fixed health example in each state",n_distinct(x$country),27,"countries"),
    count("Unique legal identifiers in the example panel",n_distinct(x$organisationID),27,"PICs"),
    count("Fixed example institutions reconcile to source",sum(x$eur_now,na.rm=TRUE),
       sum(h$netEcContribution[h$period=="Latest"&h$organisationID%in%x$organisationID]),"EUR",.01),
    count("F10. Horizon Health recipients",n_distinct(h$organisationID[h$period=="Latest"]),t$current[5],"PICs"),
    count("F10. Horizon Health projects",n_distinct(h$projectID[h$period=="Latest"]),t$current[4],"projects"),
    count("F10. Horizon Health by recipient",sum(v$entities$eur_now),t$current[3]*1e6,"EUR",.01),
    count("F10. Horizon Health by member state",sum(p$eur_prior),t$prior[3]*1e6,"EUR",.01),
    count("F10. Research organisation funding",sum(p$rec_now),t$current[2]*1e6,"EUR",.01),
    count("F10. Combined Health split",sum(t$current[1:2])*1e6,t$current[3]*1e6,"EUR",.01),
    check("Programme currencies align within comparisons",all(q$all$currency[!is.na(q$all$prior)]%in%unique(c("EUR",g$data$currency)))),
    count("Domestic primary rows",nrow(q$main),27,"countries"),
    check("Domestic file hashes present",all(str_detect(g$files$sha256,"^[0-9a-f]{64}$"))),
    check("Domestic releases have unique names",!anyDuplicated(q$all$series)),
    check("Open years and partial reports withheld",!any(q$series$eligible&q$series$comment!="")),
    check("No zero fill on unavailable domestic series",all(is.na(q$all$value[!q$all$loaded]))),
    map_dfr(names(eu27),code_check))
}

# The displayed period can be unchanged even when a value was revised upstream.
# Keep this operating log outside the issue hash so rerunning the same data is reproducible.
state_updates<-function(s,d,prior=NULL){
  a<-d$states;x<-a$agencies;w<-a$year;k<-tail(a$co$eu,1L)
  group<-function(id,label,period,value,basis,url,coverage=27L)
    tibble(id,area="EU27",measure=label,period=as.character(period),value,currency="EUR",basis,coverage,url)
  dom<-x$main |>transmute(id=series,area=name,measure=label,period,value,currency,basis,coverage=NA_integer_,url)
  inst<-x$institutes |>filter(!is.na(series)) |>transmute(id=paste0("REF_",series),area=name,measure=institution,
        period,value,currency,basis,coverage=NA_integer_,url)
  context<-bind_rows(
    group("EC_HEALTH","Horizon Health",s$europe$cut,a$participants$eu$eur_now,"Rolling 12 months",access_urls[6]),
    group("REGIO_SELECTED","Selected eligible cost",k$period,k$selected,"Cumulative",coh_site),
    group("REGIO_DECLARED","Declared expenditure",k$period,k$declared,"Cumulative",coh_site),
    group("PUBLIC_FUNDS","Domestic public funding",w$year[1],sum(w$public_both),"Performance year",stat_link("rd_e_gerdfund")),
    group("ALL_FUNDS","All-source R&D",w$total_year[1],sum(w$recent_total),"Performance year",stat_link("rd_e_gerdfund")),
    group("HEALTH_PLAN","Health R&D budget",w$budget_year[1],sum(w$budget_recent),"Budget year",gb_site),
    group("HEALTH_SPEND","Government health R&D",w$accounts_year[1],eu_sum(w$accounts_recent),
          "COFOG expenditure",stat_link("gov_10a_exp"),sum(is.finite(w$accounts_recent))),
    group("MEDICAL","Medical sciences",w$year[1],eu_sum(w$medical_both),"Both sectors",
          stat_link("rd_e_gerdsc"),sum(is.finite(w$medical_both))),
    group("INSTRUMENTS","Instruments and equipment",w$year[1],eu_sum(w$equipment_both),"Both sectors",
          stat_link("rd_e_gerdcost"),sum(is.finite(w$equipment_both))))
  now<-bind_rows(context,dom,inst) |>mutate(checked=s$asof,issue=s$end)
  check_unique(now,"id")
  file<-if(is.null(prior))"" else file.path(prior,"data","eu27_updates.csv")
  prev<-if(file.exists(file))read_csv(file,show_col_types=FALSE,progress=FALSE,
       col_types=cols(.default="c",value="d",coverage="i")) else now[0,]
  then<-prev |>transmute(id,last_issue=issue,last_check=checked,seen_period=period,seen_value=value,
         seen_basis=basis,seen_currency=currency,seen_coverage=coverage)
  now |>left_join(then,by="id",relationship="one-to-one") |>
     mutate(status=case_when(!is.finite(value)~"Unavailable",
        is.na(last_check)~"First observation",
        !is.finite(seen_value)~"Restored",
        seen_basis!=basis|seen_currency!=currency~"Basis changed",
        period<seen_period~"Older period",
        period>seen_period~"New period",
        coverage!=seen_coverage~"Coverage changed",
        abs(value-seen_value)>.005~"Revised",
        TRUE~"Unchanged"),
       revision=if_else(status=="Revised",value-seen_value,NA_real_)) |>
     select(area,measure,status,period,currency,value,seen_period,seen_value,revision,basis,coverage,url,checked,last_check,
             issue,last_issue,id,seen_basis,seen_currency,seen_coverage)
}

