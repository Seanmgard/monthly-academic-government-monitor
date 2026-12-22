# Fixed geography, status-preserving annual layers and separately dated programme data.
state_order<-tibble(country=names(eu27),name=unname(eu27))
state_wide<-function(long,gbard,issue){
  y<-as.integer(substr(issue,1,4))-1L
  z<-bind_rows(long |>select(country,year,sector,detail,eur,flag),
        gbard |>filter(country%in%names(eu27)) |>transmute(country,year,sector="GB",detail=objective,eur,flag)) |>
    filter(year<=y) |>mutate(column=paste(sector,detail,sep="_"))
  check_unique(z,c("country","year","column"))
  vals<-expand_grid(year=seq(min(z$year),y),country=names(eu27)) |>
    left_join(z |>select(country,year,column,eur) |>pivot_wider(names_from=column,values_from=eur),
        by=c("country","year"),relationship="one-to-one")
  flag_table<-z |>filter(nzchar(flag)) |>group_by(year,country) |>
     summarise(flags=join_txt(paste0(column,"=",flag),", "),.groups="drop")
  vals |>left_join(flag_table,by=c("year","country")) |>
    transmute(country,name=unname(eu27[country]),year,
      public_hes=HES_GOV,public_gov=GOV_GOV,public_both=HES_GOV+GOV_GOV,
      total_hes=HES_TOTAL,total_gov=GOV_TOTAL,total_both=HES_TOTAL+GOV_TOTAL,
      public_share=if_else(total_both>0,public_both/total_both,NA_real_),
      health_budget=GB_NABS07,rd_budget=GB_TOTAL,guf_medical=GB_NABS123,other_medical=GB_NABS133,
      health_accounts=S13_TE,health_fixed_capital=S13_P51G,health_intermediate=S13_P2,
      medical_hes=HES_FORD3,medical_gov=GOV_FORD3,medical_both=HES_FORD3+GOV_FORD3,
      natural_hes=HES_FORD1,natural_gov=GOV_FORD1,natural_both=HES_FORD1+GOV_FORD1,
      equipment_hes=HES_CAP_INSTRM,equipment_gov=GOV_CAP_INSTRM,equipment_both=HES_CAP_INSTRM+GOV_CAP_INSTRM,
      capital_hes=HES_CAP,capital_gov=GOV_CAP,capital_both=HES_CAP+GOV_CAP,
      hospitals=HES_HEST_UNIHOS,centres=HES_HEST_UNIRI,central_gov=GOV_GOV_CTL,regional_gov=GOV_GOV_REG,
      controlled_nonprofit=GOV_GOV_NPI,institutional_budget=GBARD_INST,project_budget=GBARD_PRJ,
      general_hes=HES_GOV_GUF,direct_hes=HES_GOV_DIR,ec_hes=HES_ROW_EC,ec_gov=GOV_ROW_EC,
      flags=coalesce(flags,"")) |>arrange(year,name)
}
state_last<-function(x,v,minimum=27L) {
  y<-x |>filter(if_all(all_of(v),is.finite)) |>count(year) |>filter(n>=minimum) |>pull(year)
  stopif(!length(y),"No comparison year for ",paste(v,collapse=", "))
  max(y)
}
state_coverage<-function(x){
  # Each series has a release year and its own finite observations. Latest pairs are
  # consecutive calendar years only. Never roll observations into unreported years.
  z<-x |>select(-flags) |>pivot_longer(-c(country,name,year),names_to="series",values_to="value") |>
     arrange(country,series,year) |>group_by(country,name,series) |>
     mutate(prior=lag(value),yoy=ratio(value,prior),n_years=sum(is.finite(value)))
  z |>filter(if(any(is.finite(value)))year==max(year[is.finite(value)]) else year==max(year)) |>
    mutate(year=if_else(is.finite(value),year,NA_integer_),prior=if_else(is.finite(value),prior,NA_real_),
      unit=if_else(series=="public_share","fraction","EUR")) |>ungroup() |>arrange(series,name)
}
coh_rollup<-function(a,issue){
  x<-a |>filter(period<=issue)
  available<-x |>group_by(period) |>summarise(n=n_distinct(country),.groups="drop") |>
     filter(n==length(eu27)) |>pull(period) |>sort()
  stopif(length(available)<2L,"No two complete cohesion reporting cycles")
  latest<-max(available);prior<-available[length(available)-1]
  keep<-x |>filter(period%in%available)
  group_sum<-function(z)z |> summarise(programmes=n_distinct(programme),rows=n(),
       plan=sum(plan),eu_plan=sum(eu_plan),
       fixed_selected=if(any(field=="004"))sum(selected[field=="004"]) else NA_real_,
       fixed_declared=if(any(field=="004"))sum(declared[field=="004"]) else NA_real_,
       intangibles=if(any(field=="008"))sum(selected[field=="008"]) else NA_real_,
       activity=if(any(field=="012"))sum(selected[field=="012"]) else NA_real_,
       selected=sum(selected),declared=sum(declared),older=sum(carried),under_review=sum(review),.groups="drop") |>
       mutate(declared_share=if_else(selected>0,declared/selected,NA_real_),
           selected_share=if_else(plan>0,selected/plan,NA_real_))
  totals<-keep |>group_by(period) |>group_sum() |>arrange(period) |>
      mutate(delta_selected=selected-lag(selected),delta_declared=declared-lag(declared))
  all<-keep |>group_by(period,country) |>group_sum() |>arrange(country,period) |>group_by(country) |>
      mutate(name=unname(eu27[country]),prior_period=lag(period),selected_prior=lag(selected),declared_prior=lag(declared),
          delta_selected=selected-selected_prior,delta_declared=declared-declared_prior) |>ungroup() |>arrange(period,name)
  pgm<-x |>filter(period==.env$latest) |>group_by(country,programme,title) |>
    group_sum() |>arrange(country,desc(selected),programme)
  stopif(anyDuplicated(pgm$programme)>0,"Check changes in CCI and title mapping")
  l<-all |>filter(period==.env$latest) |>left_join(all |>filter(period==.env$prior) |>
     select(country,prior_older=older,prior_review=under_review),by="country",relationship="one-to-one") |>
      mutate(flag=paste0(if_else(older>0,"B",""),if_else(under_review>0,"R",""),
                         if_else(prior_older+prior_review>0,"*","")))
  list(current=l,history=all,eu=totals,programmes=pgm)
}
state_participants<-function(e){
  # Multiple participant rows for one project and PIC can have different order numbers.
  # Sum their distinct net amounts, count the project once. Never forward-fill signed grants.
  r<-e$eu |>filter(reason=="In scope") |>select(country,name,activityType,organisationID,month,ecSignatureDate,
      projectID,order,role,netEcContribution,health,project_status,endOfParticipation)
  check_unique(r,c("projectID","organisationID","order"))
  id<-r |>distinct(country,name,activityType,organisationID)
  check_unique(id,"organisationID")
  h<-r |>filter(health) |>arrange(desc(ecSignatureDate),country,projectID,organisationID,order) |>
     mutate(period=case_when(month%in%tail(e$months,12L)~"Latest",month%in%e$months[25:36]~"Prior",TRUE~"Earlier"),
        url=paste0("https://cordis.europa.eu/project/id/",projectID))
  summarize_ids<-function(d)d |>summarise(all_48m=sum(netEcContribution),eur_48m=sum(netEcContribution[health]),
      health_projects_48m=n_distinct(projectID[health]),latest_health=if(any(health))max(month[health]) else NA_character_,
      all_prior=sum(netEcContribution[month%in%e$months[25:36]]),
      all_now=sum(netEcContribution[month%in%tail(e$months,12)]),
      eur_prior=sum(netEcContribution[health&month%in%e$months[25:36]]),
      eur_now=sum(netEcContribution[health&month%in%tail(e$months,12)]),
      projects_prior=n_distinct(projectID[health&month%in%e$months[25:36]]),
      projects_now=n_distinct(projectID[health&month%in%tail(e$months,12)]),.groups="drop") |>
       mutate(yoy=ratio(eur_now,eur_prior),delta=eur_now-eur_prior,all_yoy=ratio(all_now,all_prior))
  byid<-r |>group_by(organisationID) |>summarize_ids() |>left_join(id,by="organisationID",relationship="one-to-one") |>
     arrange(country,desc(eur_now),desc(eur_48m),organisationID) |>group_by(country) |>
     mutate(health_rank=if_else(eur_now>0,row_number(),NA_integer_)) |>ungroup() |>
     select(country,organisationID,name,activityType,health_rank,everything())
  bystate<-r |>group_by(country) |>summarize_ids()
  freq<-byid |>group_by(country) |>summarise(orgs_48m=sum(eur_48m>0),orgs_now=sum(eur_now>0),
     orgs_prior=sum(eur_prior>0),higher=sum(eur_now>eur_prior),lower=sum(eur_now<eur_prior),
     hes_now=sum(eur_now[activityType=="HES"]),rec_now=sum(eur_now[activityType=="REC"]),
     hes_prior=sum(eur_prior[activityType=="HES"]),rec_prior=sum(eur_prior[activityType=="REC"]),.groups="drop")
  leader<-byid |>filter(health_rank==1L) |>transmute(country,pic=organisationID,leader=name,
      sector=activityType,leader_eur=eur_now,leader_prior=eur_prior,leader_projects=projects_now)
  bystate<-state_order |>left_join(bystate,by="country") |>left_join(freq,by="country") |>left_join(leader,by="country") |>
      mutate(leader_share=if_else(eur_now>0,leader_eur/eur_now,NA_real_))
  monthly<-r |>group_by(month) |>summarise(health_hes=sum(netEcContribution[health&activityType=="HES"]),
     health_rec=sum(netEcContribution[health&activityType=="REC"]),
     both=health_hes+health_rec,projects=n_distinct(projectID[health]),funded=n_distinct(organisationID[health]),
     .groups="drop") |>arrange(month) |>
      mutate(across(c(health_hes,health_rec,both),~as.numeric(stats::filter(.x,rep(1,12),sides=1)),.names="{.col}_12m"),
           across(ends_with("_12m"),yoy,.names="{.col}_yoy"))
  eu<-r |>summarize_ids()
  list(entities=byid,awards=h,countries=bystate,monthly=monthly,eu=eu)
}
state_metrics<-function(s) {
  a<-s$states
  w<-state_wide(a$long,s$health$gbard,s$end)
  cov<-state_coverage(w)
  bench<-state_last(w,c("public_both","total_both"))
  full<-state_last(w,"total_both")
  hyear<-state_last(w,"health_budget")
  counts<-state_last(w,"health_accounts",24L)
  year<-w |>filter(.data$year==bench) |>
    left_join(w |>filter(.data$year==full) |>select(country,recent_total=total_both),by="country") |>
    left_join(w |>filter(.data$year==hyear) |>select(country,budget_recent=health_budget),by="country") |>
    left_join(w |>filter(.data$year==counts) |>select(country,accounts_recent=health_accounts),by="country") |>
    mutate(total_year=full,budget_year=hyear,accounts_year=counts)
  cohort<-function(metric){
    pair<-w |>select(country,year,value=all_of(metric)) |>arrange(country,year) |>group_by(country) |>
      mutate(prior=lag(value)) |>ungroup()
    pair |>group_by(year) |>summarise(metric=metric,reported=sum(is.finite(value)),matched=sum(is.finite(value+prior)),
        total=if(any(is.finite(value)))sum(value,na.rm=TRUE) else NA_real_,
        pair_now=if(matched>0)sum(value[is.finite(prior)],na.rm=TRUE) else NA_real_,
        pair_prior=if(matched>0)sum(prior[is.finite(value)],na.rm=TRUE) else NA_real_,.groups="drop") |>
       mutate(pair_yoy=ratio(pair_now,pair_prior))
  }
  comparisons<-map_dfr(setdiff(names(w),c("name","country","year","flags","public_share")),cohort)
  people<-state_participants(s$europe)
  people$examples<-state_examples(s$europe,people$entities,a$roster)
  list(wide=w,coverage=cov,year=year,comparisons=comparisons,
       co=coh_rollup(a$cohesion,s$end),participants=people)
}
# One fixed health research participant per country. Selection never changes with the ranking.
# Use the current legal name from CORDIS alongside the cut-off label and source name in the lookup.
state_roster<-function(inputs){
  file<-file.path(inputs,"EU27_institutions.csv")
  z<-txt_csv(file)
  require_cols(z,c("country","organisationID","institution","source_name","activityType"))
  check_unique(z,"country");check_unique(z,"organisationID")
  stopif(!setequal(z$country,names(eu27))||any(!str_detect(z$organisationID,"^[0-9]{9}$"))||
       any(!z$activityType%in%c("REC","HES"))||any(!nzchar(z$institution)),"Review the EU27 health reference file")
  z
}
state_examples<-function(e,entities,roster){
  check_unique(roster,"country");check_unique(roster,"organisationID")
  registry<-e$eu |>filter(organisationID%in%roster$organisationID) |>
       distinct(organisationID,country,activityType,name)
  check_unique(registry,"organisationID")
  x<-roster |>left_join(registry,by=c("country","organisationID","activityType"),relationship="one-to-one")
  stopif(any(is.na(x$name)&x$organisationID%in%registry$organisationID),"A reference PIC changed sector or country. Review the entity.")
  out<-x |>left_join(entities |>select(-name),by=c("country","organisationID","activityType"),relationship="one-to-one") |>
    mutate(status=case_when(is.na(name)~"PIC missing from archive",name!=source_name~"Name changed",
           is.na(all_48m)~"Outside 48 months",TRUE~"Matched"),
      across(c(all_48m,eur_48m,health_projects_48m,all_prior,all_now,eur_prior,eur_now,projects_prior,projects_now,delta),
        ~if_else(!is.na(name)&is.na(.x),0,.x))) |>arrange(match(country,names(eu27)))
  out
}

state_context<-function(a){
  v<-a$participants
  list(year=a$year,comparisons=a$comparisons,co=a$co$current,cycles=a$co$eu,
       countries=v$countries,health=v$eu,examples=v$examples,agencies=a$agencies$main,
       programme=a$agencies$all,health_monthly=v$monthly,local=a$agencies$institutes)
}
eu_health_rows<-function(v,m){
  g<-v$countries
  p<-v$monthly[match(c(shift(m,-12),m),v$monthly$month),]
  pair<-function(label,x)row_value(label,x[1]/1e6,x[2]/1e6,"eurM")
  bind_rows(pair("Health HES (€M)",p$health_hes_12m),pair("Health REC (€M)",p$health_rec_12m),
       pair("Health total (€M)",p$both_12m),row_value("Health projects",v$eu$projects_prior,v$eu$projects_now),
       row_value("Health recipients",sum(g$orgs_prior),sum(g$orgs_now)))
}

