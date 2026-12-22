# Optional EU-only close. Use the shared collectors, cohort, transforms, validation
# and renderers. Neither this entry point nor the main one schedules a future run.
eu_from_cordis<-function(end,asof,c){
  cut<-europe_end(end);months<-months_to(cut,48L)
  stamp<-as.Date(c$audit$archive_date)
  stopif(length(stamp)!=1L||is.na(stamp)||stamp<=last_day(cut)||stamp>as.Date(asof)||
      stamp<as.Date(asof)-63||ym(c$audit$latest_signature)<=cut,"Check the CORDIS release date and coverage.")
  eu<-c$rows |>mutate(reason=case_when(is.na(month)~"No EC signature date",
           !month%in%months~"Outside analysis window",TRUE~"In scope"))
  stopif(!setequal(eu$month[eu$reason=="In scope"],months),"Incomplete EC grant window.")
  list(cut=cut,months=months,eu=eu,cordis=c$audit,
       releases=tibble(source="CORDIS",release=as.character(stamp),
              release_basis="Oldest of the three archive member dates",assembled=asof,report=end,cut=cut,
              lag_months=2L,first_month=months[1]))
}
collect_eu<-function(end,asof=as.character(Sys.Date()),inputs="inputs"){
  asof_check(end)
  st<-states_pull(asof,inputs)
  e<-eu_from_cordis(end,asof,cordis_pull(asof))
  e$annual<-state_herd(st$long)
  h<-health_pull(end,asof,inputs)
  st$agencies<-agency_pull(end,asof)
  list(end=end,asof=asof,core_asof=asof,europe=e,health=h,states=st)
}
europe_only<-function(s){
  r<-s[c("end","asof","core_asof","europe","health","states")]
  r$europe<-r$europe[c("cut","months","eu","cordis","releases","annual")]
  r$europe$releases<-filter(r$europe$releases,source=="CORDIS")
  stopif(is.null(r$states$agencies)||r$europe$cut!=europe_end(r$end)||
        !setequal(r$europe$months,months_to(r$europe$cut,48)),"Use a snapshot with all EU27 data.")
  r
}
eu_analysis<-function(s,reviewed=FALSE,prior=NULL){
  d<-list(health=health_metrics(s$health,s$europe,s$end),states=state_metrics(s))
  d$states$agencies<-agency_metrics(s,d$health)
  ctx<-list(end=s$end,asof=s$asof,core_asof=s$core_asof,eu_end=s$europe$cut,health=d$health,
         states=state_context(d$states),reviewed=reviewed)
  count<-function(label,a,b,unit="records",tol=0)tibble(check=label,actual=as.numeric(a),
       expected=as.numeric(b),unit=unit,result=if(is.finite(a)&&is.finite(b)&&abs(a-b)<=tol)"PASS" else "FAIL")
  check<-function(label,flag)count(label,as.integer(isTRUE(flag)),1,"true")
  valid<-bind_rows(health_checks(s,d,ctx,count,check),state_checks(s,d,ctx,count,check)) |>
       mutate(across(c(actual,expected),~round(.x,4)))
  stopif(any(valid$result!="PASS"),"EU27 check failed. ",paste(valid$check[valid$result!="PASS"],collapse=", "))
  z<-c(list(sources=eu_register(s),validation=valid,europe_releases=s$europe$releases,
       cordis_archive=s$europe$cordis,cordis_allocations=s$europe$eu,eurostat_herd=s$europe$annual,
       revisions=bind_rows(tibble(month=character(),measure=character(),previous=numeric(),latest=numeric(),
                         difference=numeric(),previous_run=character()),health_revisions(s$health,d$health,prior),
                         state_revisions(d,prior))),
       health_exports(s$health,d$health,s$europe),state_exports(s,d,prior))
  list(ctx=ctx,z=z)
}
run_eu<-function(mode=c("replay","refresh"),end=NULL,snapshot="snapshot/2026-11",output="eu_output",
             snapshot_root="eu_snapshot",inputs="inputs",reviewed=FALSE){
  mode<-match.arg(mode)
  if(mode=="refresh"){
    if(is.null(end))end<-shift(ym(Sys.Date()),-1)
    s<-collect_eu(end,inputs=inputs)
    reviewed<-FALSE
  }else{
    s<-europe_only(load_snapshot(snapshot))
    stopif(!is.null(end)&&s$end!=end,"Snapshot and issue months differ.")
  }
  out<-eu_analysis(s,reviewed,latest_run(output,FALSE))
  if(mode=="refresh")snapshot<-save_snapshot(s,snapshot_root)
  ctx<-out$ctx;z<-out$z
  mkdir(output);dest<-next_path(output,paste0(s$end,"_",s$asof))
  tmp<-mkdir(tempfile(".building_",tmpdir=output))
  write_tables(z,tmp)
  name<-eu27_name(ctx)
  review_book(ctx,z,file.path(tmp,paste0(name,".xlsx")),eu_only=TRUE)
  lead<-if(ctx$reviewed)"" else "DRAFT_"
  state_pages(ctx,file.path(tmp,paste0(lead,name,".pdf")))
  institutes_page(ctx,file.path(tmp,paste0(lead,"Health_Institute_Funding_",s$end,".pdf")))
  writeLines(c(paste("Mode",mode),paste("Issue",s$end),paste("Assembled",s$asof),
        paste("Snapshot",snapshot),paste("Snapshot SHA256",sha(file.path(snapshot,"source_tables.rds"))),
        paste("Checks",nrow(z$validation)),paste("Reviewed",ctx$reviewed)),file.path(tmp,"build.txt"))
  stopif(!file.rename(tmp,dest),"Could not promote the EU issue.")
  writeLines(basename(dest),file.path(output,"LATEST.txt"))
  message("Completed EU27 close. ",nrow(z$validation)," checks. Snapshot ",snapshot)
  invisible(list(directory=dest,snapshot=snapshot))
}
