# European commitments. Never mix currencies or treat UK lead values as local receipts.
gtr_base <- "https://gtr.ukri.org/api/v3"
gtr_categories <- c("Research Grant","Research and Innovation")
gtr_pages <- function(year,asof) {
  page_get <- function(i) {
    x <- decode(fetch(paste("gtr/v3",asof,"research2",year,i,sep="/"),paste0(gtr_base,"/awards"),
      list(year=year,category=gtr_categories,.multi="explode",size=100L,page=i),spacing=.55),FALSE)
    p <- x$paging
    stopif(is.null(p)||p$page!=i||p$size!=100L||p$totalPages!=ceiling(p$totalSize/100)||
      length(x$awardList)!=min(100,p$totalSize-(i-1)*100),"UKRI paging error for ",year)
    x
  }
  first<-page_get(1L)
  n<-first$paging$totalSize
  stopif(n<1,"No UKRI data for ",year)
  message(year, " • ",n, " research grants")
  pages<-map(seq_len(first$paging$totalPages),function(i)if(i==1)first else page_get(i))
  stamp<-unique(map_chr(pages,~scalar(.x$common$lastDataRefreshDate)))
  stopif(length(stamp)!=1||anyNA(stamp)||any(map_int(pages,~.x$paging$totalSize)!=n),"Inconsistent UKRI releases")
  fields<-c("id","fundingOrgName","grantCategory","grantRefNumber","financeAwardId","leadOrgId","leadOrgName",
            "startDate","endDate","projectStatus","totalGrantValue","uiPath")
  rows<-unlist(lapply(pages,function(x)x$awardList),recursive=FALSE)
  a<-as_tibble(setNames(lapply(fields,function(k)vapply(rows,function(x)as.character(scalar(x$awardListItem[[k]])),character(1))),fields)) |>
    mutate(totalGrantValue=as.numeric(totalGrantValue),startDate=substr(startDate,1,10),endDate=substr(endDate,1,10),data_release=stamp)
  check_unique(a,"id")
  stopif(nrow(a)!=n||anyNA(a[c("leadOrgId","startDate","fundingOrgName","grantCategory")])||
           any(!a$grantCategory%in%gtr_categories|substr(a$startDate,1,4)!=as.character(year)),"UKRI query mismatch")
  a
}
gtr_org <- function(id,asof) {
  stopif(!grepl("^[0-9a-fA-F-]{36}$",id),"Unexpected UKRI organisation ID")
  x<-decode(fetch(paste("gtr/v3",asof,"organisations",id,sep="/"),
                 paste0(gtr_base,"/organisations/",id),spacing=.55),FALSE)
  stopif(!identical(x$organisationListItem$id,id),"UKRI organisation ID mismatch")
  tibble(leadOrgId=id,org_name=scalar(x$organisationListItem$name),
    type=scalar(x$type),country=scalar(x$country),org_release=scalar(x$common$lastDataRefreshDate))
}
gtr_pull <- function(years,asof) {
  a<-map_dfr(years,~gtr_pages(.x,asof))
  check_unique(a,"id")
  a<-a |>mutate(code=sub("/.*","",sub("^UKRI/","",financeAwardId)))
  b<-a |>filter(code%in%c("MR","BB"))
  ids<-sort(unique(b$leadOrgId))
  message(length(ids), " lead organisations")
  o<-map_dfr(ids,~gtr_org(.x,asof))
  check_unique(o,"leadOrgId")
  audit<-a |>group_by(year=substr(startDate,1,4),grantCategory,fundingOrgName,code,data_release) |>
    summarise(records=n(),.groups="drop")
  list(rows=left_join(b,o,by="leadOrgId",relationship="many-to-one"),audit=audit)
}

cordis_url <- "https://cordis.europa.eu/data/cordis-HORIZONprojects-csv.zip"
eu27 <- c(AT="Austria",BE="Belgium",BG="Bulgaria",HR="Croatia",CY="Cyprus",CZ="Czechia",
  DK="Denmark",EE="Estonia",FI="Finland",FR="France",DE="Germany",EL="Greece",HU="Hungary",
  IE="Ireland",IT="Italy",LV="Latvia",LT="Lithuania",LU="Luxembourg",MT="Malta",NL="Netherlands",
  PL="Poland",PT="Portugal",RO="Romania",SK="Slovakia",SI="Slovenia",ES="Spain",SE="Sweden")
europe_end <- function(report) shift(report,-2L)
# Free text in the bulk CSV is not uniformly escaped. Use the exporter’s exact quoted field
# boundaries and reject a changed schema, invalid line width or ambiguous record boundary.
cordis_fields <- function(path,fields,record_start='^"[0-9]+";"') {
  dat<-readLines(path,warn=FALSE,encoding="UTF-8")
  dat[1]<-sub("^\ufeff","",dat[1])
  h<-strsplit(substr(dat[1],2,nchar(dat[1])-1),'";"',fixed=TRUE)[[1]]
  rows<-dat[-1];idx<-which(grepl(record_start,rows,perl=TRUE))
  stopif(!length(idx)||idx[1]!=1L||anyDuplicated(h)>0||!all(fields%in%h),"Unexpected CORDIS schema in ",basename(path))
  if(length(idx)<length(rows)) {
    ends<-c(idx[-1]-1L,length(rows))
    for(k in which(idx<ends))rows[idx[k]]<-paste(rows[idx[k]:ends[k]],collapse=" ")
    rows<-rows[idx]
  }
  stopif(any(!endsWith(rows,'"')),"Unterminated field in ",basename(path))
  # Keep terminal empty fields by retaining the final quote until after splitting.
  pieces<-strsplit(sub('^"',"",rows),'";"',fixed=TRUE)
  stopif(any(lengths(pieces)!=length(h)),"Unexpected field count in ",basename(path))
  q<-matrix(unlist(pieces,use.names=FALSE),ncol=length(h),byrow=TRUE,dimnames=list(NULL,h))
  q[,length(h)]<-sub('"$',"",q[,length(h)])
  as_tibble(q[,fields,drop=FALSE])
}
cordis_pull <- function(asof) {
  bytes<-fetch(paste0("cordis/",asof,"/horizon"),cordis_url)
  f<-tempfile(fileext=".zip");tmp<-mkdir(tempfile())
  on.exit(unlink(c(f,tmp),recursive=TRUE),add=TRUE)
  writeBin(bytes,f)
  files<-c("project.csv","organization.csv","legalBasis.csv")
  info<-utils::unzip(f,list=TRUE)
  stopif(any(table(factor(info$Name,levels=files))!=1L),"CORDIS tables missing or repeated")
  date<-min(substr(as.character(info$Date[info$Name%in%files]),1,10))
  utils::unzip(f,files=files,exdir=tmp)
  p<-cordis_fields(file.path(tmp,files[1]),c("id","status","ecSignatureDate","frameworkProgramme","ecMaxContribution"))
  h<-cordis_fields(file.path(tmp,files[3]),c("legalBasis","projectID"),'^"[^"]+";"')
  o<-cordis_fields(file.path(tmp,files[2]),c("projectID","organisationID","name","activityType","country",
     "role","order","ecContribution","netEcContribution","endOfParticipation"))
  check_unique(p,"id")
  stopif(any(!o$projectID%in%p$id)||any(!h$projectID%in%p$id)||any(p$frameworkProgramme!="HORIZON")||
       !all(names(eu27)%in%o$country)||"GR"%in%o$country,"Check CORDIS participant or country keys")
  euros<-function(z) {
    n<-suppressWarnings(as.numeric(sub(",",".",z,fixed=TRUE)))
    stopif(any(z!=""&!is.finite(n))||any(n<0,na.rm=TRUE),"Unrecognized or negative CORDIS amount")
    n
  }
  p$ecMaxContribution<-euros(p$ecMaxContribution)
  o$netEcContribution<-euros(o$netEcContribution);o$ecContribution<-euros(o$ecContribution)
  stopif(any(is.na(o$netEcContribution)&coalesce(o$ecContribution,0)>0),"Missing net allocation for a funded CORDIS participant")
  # Mark each project once. A project can have several Health codes and many different participants.
  health_ids<-unique(h$projectID[grepl("^HORIZON[.]2[.]1([.]|$)",h$legalBasis)])
  stopif(!length(health_ids),"CORDIS Health programme key missing")
  a<-o |>filter(country%in%names(eu27),activityType%in%c("HES","REC"),netEcContribution>0) |>
    left_join(p |>transmute(projectID=id,project_status=status,ecSignatureDate,health=id%in%health_ids),
               by="projectID",relationship="many-to-one") |>
    mutate(month=na_if(ym(ecSignatureDate),""),name=str_squish(name)) |>
    select(month,ecSignatureDate,projectID,organisationID,order,name,country,activityType,role,netEcContribution,
           health,project_status,endOfParticipation)
  check_unique(a,c("projectID","organisationID","order"))
  stopif(any(!is.na(a$month)&is.na(as.Date(a$ecSignatureDate,format="%Y-%m-%d"))),"Unrecognized signature date")
  audit<-tibble(archive_date=date,sha256=sha(f),project_rows=nrow(p),participant_rows=nrow(o),
      legal_rows=nrow(h),latest_signature=max(p$ecSignatureDate),health_ids=length(health_ids),
      net_all_participants=sum(o$netEcContribution,na.rm=TRUE),max_all_projects=sum(p$ecMaxContribution,na.rm=TRUE),
      undated_projects=sum(!nzchar(p$ecSignatureDate)),undated_eu_hes_rows=sum(is.na(a$month)&a$activityType=="HES"),
      undated_eu_hes_eur=sum(a$netEcContribution[is.na(a$month)&a$activityType=="HES"]),missing_net_rows=sum(is.na(o$netEcContribution)),
      undated_eu_rec_rows=sum(is.na(a$month)&a$activityType=="REC"),
      undated_eu_rec_eur=sum(a$netEcContribution[is.na(a$month)&a$activityType=="REC"]))
  list(rows=a,audit=audit)
}

# The complete panel is refreshed on each new as-of date. A two-calendar-month
# lag keeps the publication cut stable despite uneven reporting calendars.
europe_join <- function(report,asof,cordis,gtr) {
  cut<-europe_end(report);months<-months_to(cut,48)
  eu<-cordis$rows;uk<-gtr$rows
  release<-unique(c(gtr$audit$data_release,uk$data_release,uk$org_release))
  stopif(anyNA(release)||length(release)!=1L,"UKRI data release changed during retrieval. Re-fetch under a new cache.")
  stamps<-as.Date(c(cordis$audit$archive_date,release))
  stopif(anyNA(stamps)||any(stamps<=last_day(cut)|stamps>as.Date(asof)|stamps<as.Date(asof)-63)||
          ym(cordis$audit$latest_signature)<=cut||max(ym(uk$startDate))<cut,
          "Incomplete European coverage. Check the dates of both releases before trying again.")
  check_unique(uk,"id");check_unique(uk,"financeAwardId")
  stopif(any(!grepl("^(UKRI/)?(MR|BB)/[^/]+/[0-9]+$",uk$financeAwardId)),
         "Review UKRI finance ID format before continuing")
  stopif(any(!uk$grantCategory%in%gtr_categories)||!all(uk$code%in%c("MR","BB"))||
         !all(unique(substr(months,1,4))%in%gtr$audit$year)||
         sum(gtr$audit$records[gtr$audit$code%in%c("MR","BB")])!=nrow(uk),
         "Review the UKRI category and code reconciliation")
  # '/1' is a deliberately limited original-reference screen. Never infer a missing funder.
  uk<-uk |>mutate(month=ym(startDate),funder_unavailable=fundingOrgName=="UKRI Funder Unavailable",
       reason=case_when(!month%in%months~"Outside analysis window",
         !endsWith(financeAwardId,"/1")~"Later reference suffix",
         is.na(country)|is.na(type)~"Missing organisation class or country",
         country!="United Kingdom"~"Non-UK lead",type!="Academic"~"Non-academic lead",
         is.na(totalGrantValue)|totalGrantValue<=0~"Value missing or nonpositive",TRUE~"In scope"),
       url=paste0("https://gtr.ukri.org",uiPath)) |>select(-uiPath)
  stopif(any(uk$reason=="Value missing or nonpositive"),"Incomplete original UK grant amount")
  eu<-eu |>mutate(reason=case_when(is.na(month)~"No EC signature date",
           !month%in%months~"Outside analysis window",TRUE~"In scope"))
  list(cut=cut,months=months,eu=eu,uk=uk,cordis=cordis$audit,gtr=gtr$audit,
       releases=tibble(source=c("CORDIS","UKRI"),release=as.character(stamps),
         release_basis=c("Oldest of the three archive member dates","lastDataRefreshDate on all pages"),
         assembled=asof,report=report,cut=cut,lag_months=2L,first_month=months[1]))
}
pull_europe <- function(report,asof,annual=NULL) {
  message("Refreshing Horizon Europe allocations and UKRI awards through ",europe_end(report))
  years<-as.integer(unique(substr(months_to(europe_end(report),48),1,4)))
  c<-cordis_pull(asof)
  u<-gtr_pull(years,asof)
  x<-europe_join(report,asof,c,u)
  x$annual<-if(is.null(annual))herd_pull(asof) else annual
  x
}
europe_metrics <- function(e) {
  m<-e$cut;mm<-e$months
  ev<-e$eu |>filter(reason=="In scope")
  a<-ev |>filter(activityType=="HES")
  rec<-ev |>filter(activityType=="REC")
  b<-e$uk |>filter(reason=="In scope")
  stopif(!identical(mm,months_to(m,48))||!all(mm%in%a$month)||!all(mm%in%b$month)||
    any(b$country!="United Kingdom"|b$type!="Academic")||any(a$netEcContribution<=0)||
    any(!ev$country%in%names(eu27)),"European history has a gap or an invalid record")
  check_unique(ev,c("projectID","organisationID","order"))
  check_unique(b,"financeAwardId")
  # Each recipient value goes into one geography. Across countries projects can repeat.
  gr<-a |>group_by(month) |>summarise(eu_eur=sum(netEcContribution),projects=n_distinct(projectID),
      health_eur=sum(netEcContribution[health]),health_projects=n_distinct(projectID[health]),.groups="drop")
  rr<-rec |>group_by(month) |>summarise(rec_eur=sum(netEcContribution),.groups="drop")
  uk<-b |>group_by(month) |>summarise(uk_gbp=sum(totalGrantValue),starts=n(),
      mr_gbp=sum(totalGrantValue[code=="MR"]),bb_gbp=sum(totalGrantValue[code=="BB"]),
      mr_starts=sum(code=="MR"),bb_starts=sum(code=="BB"),
      unlabelled_gbp=sum(totalGrantValue[funder_unavailable]),
      unlabelled_starts=sum(funder_unavailable),.groups="drop")
  annual<-function(x)as.numeric(stats::filter(x,rep(1,12),sides=1))
  mo<-tibble(month=mm) |>left_join(gr,by="month") |>left_join(uk,by="month") |>left_join(rr,by="month") |>
    mutate(rec_eur=coalesce(rec_eur,0),across(where(is.numeric),annual,.names="{.col}_12m"),
           across(ends_with("_12m"),yoy,.names="{.col}_yoy"))
  limits<-c(shift(m,-12),m)
  reg<-function(end) {
    right<-months_to(end,12)
    aa<-a |>filter(month%in%right)
    ee<-aa |>group_by(country) |>summarise(hes_eur=sum(netEcContribution),projects=n_distinct(projectID),
           health_eur=sum(netEcContribution[health]),recipients=n_distinct(organisationID),.groups="drop")
    rc<-rec |>filter(month%in%right) |>group_by(country) |>summarise(rec_eur=sum(netEcContribution),.groups="drop")
    tibble(country=names(eu27),name=unname(eu27)) |>left_join(ee,by="country") |>left_join(rc,by="country") |>
      mutate(across(where(is.numeric),~coalesce(.x,0)),share=hes_eur/sum(hes_eur))
  }
  countries<-inner_join(reg(limits[1]),reg(m),by=c("country","name"),suffix=c("_prior","")) |>
    transmute(name,country,hes_eur_prior,hes_eur,hes_yoy=ratio(hes_eur,hes_eur_prior),
       delta_eur=hes_eur-hes_eur_prior,share,health_eur_prior,health_eur,health_yoy=ratio(health_eur,health_eur_prior),
       projects_prior,projects,recipients_prior,recipients,rec_eur_prior,rec_eur,rec_yoy=ratio(rec_eur,rec_eur_prior)) |>
    arrange(name)
  weights<-herd_panel(e$annual,e$releases$report[1])
  countries<-left_join(countries,weights,by="country",relationship="one-to-one")
  geo_month<-ev |>group_by(month,country,activityType) |>
      summarise(eur=sum(netEcContribution),health_eur=sum(netEcContribution[health]),
           projects=n_distinct(projectID),institutions=n_distinct(organisationID),.groups="drop") |>
      complete(month=mm,country=names(eu27),activityType=c("HES","REC"),
             fill=list(eur=0,health_eur=0,projects=0L,institutions=0L)) |>
      mutate(name=unname(eu27[country])) |>arrange(month,country,activityType)
  uk_series<-function(end) {
    bb<-b |>filter(month%in%months_to(end,12))
    bind_rows(bb,mutate(bb,code="Combined")) |>group_by(code) |>
      summarise(gbp=sum(totalGrantValue),starts=n(),mean_gbp=mean(totalGrantValue),median_gbp=median(totalGrantValue),
                missing_funder=sum(funder_unavailable),missing_funder_gbp=sum(totalGrantValue[funder_unavailable]),
                named_councils_gbp=sum(totalGrantValue[fundingOrgName%in%c("MRC","BBSRC")]),
                other_named_gbp=sum(totalGrantValue[!fundingOrgName%in%c("MRC","BBSRC")&!funder_unavailable]),
                .groups="drop")
  }
  british<-inner_join(uk_series(limits[1]),uk_series(m),by="code",suffix=c("_prior","")) |>
      mutate(gbp_yoy=ratio(gbp,gbp_prior),starts_yoy=ratio(starts,starts_prior),
        avg_yoy=ratio(mean_gbp,mean_gbp_prior),median_yoy=ratio(median_gbp,median_gbp_prior),
        missing_funder_share=missing_funder_gbp/gbp) |>
      select(code,gbp_prior,gbp,gbp_yoy,starts_prior,starts,starts_yoy,mean_gbp_prior,mean_gbp,avg_yoy,
             median_gbp_prior,median_gbp,median_yoy,missing_funder,missing_funder_gbp,missing_funder_share,everything()) |>
      arrange(match(code,c("Combined","MR","BB")))
  stopif(nrow(british)!=3L||nrow(countries)!=27L,"European geography or finance-code coverage failed")
  list(monthly=mo,countries=countries,british=british,geo_month=geo_month,
       uk_screen=e$uk |>count(reason,name="records"),
       eu_screen=e$eu |>group_by(activityType,reason) |>summarise(allocations=n(),eur=sum(netEcContribution),.groups="drop"))
}

# Annual context only. Eurostat's higher education *performers* include all fields
# and sources of funds. No interpolation and no conversion of spending to awards.
herd_url<-"https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/rd_e_gerdfund"
herd_query<-list(lang="en",unit="MIO_EUR",sectperf="HES",sinceTimePeriod="2019")
herd_pull<-function(asof) {
  x<-decode(fetch(paste0("eurostat/",asof,"/rd_e_gerdfund_v1"),herd_url,query=herd_query),FALSE)
  dims<-unlist(x$id);sizes<-as.integer(unlist(x$size))
  stopif(!setequal(dims,c("freq","sectperf","sectfund","unit","geo","time"))||
       length(sizes)!=length(dims)||!identical(x$source,"ESTAT"),"Check Eurostat dimensions")
  # JSON-stat uses zero-based flat offsets, with the last dimension changing first.
  vals<-unlist(x$value,use.names=TRUE);status<-unlist(x$status,use.names=TRUE)
  pos<-as.numeric(names(vals))
  stopif(!length(vals)||length(pos)!=length(vals)||anyNA(pos)||any(pos<0|pos>=prod(sizes)),
    "Expected a sparse Eurostat JSON-stat object")
  axes<-setNames(vector("list",length(dims)),dims)
  for(j in rev(seq_along(dims))) {
    index<-unlist(x$dimension[[dims[j]]]$category$index)
    stopif(length(index)!=sizes[j]||!setequal(as.integer(index),seq_len(sizes[j])-1L),"Eurostat category index error")
    axes[[j]]<-names(index)[match(pos%%sizes[j],index)]
    pos<-pos%/%sizes[j]
  }
  flags<-if(length(status))unname(status[names(vals)]) else rep("",length(vals))
  z<-as_tibble(axes) |>mutate(eur=as.numeric(vals)*1e6,flag=coalesce(as.character(flags),"")) |>
     filter(geo%in%names(eu27),sectfund%in%c("GOV","TOTAL")) |>
     transmute(year=as.integer(time),country=geo,sector=sectperf,source=sectfund,frequency=freq,
        eur,flag,updated=substr(x$updated,1,10),unit=unit)
  stopif(!nrow(z)||!all(z$sector=="HES"&z$unit=="MIO_EUR"&z$frequency=="A")||
         any(z$updated>asof)||anyNA(z),"Unexpected Eurostat units or dates")
  check_unique(z,c("country","year","source"))
  z |> select(-unit) |>arrange(year,country,source)
}
herd_panel<-function(annual,report) {
  # Compare one complete common year per measure. Never mix individual countries' latest years.
  wide<-annual |>filter(year<as.integer(substr(report,1,4)),country%in%names(eu27)) |>
    select(country,year,source,eur,flag) |>
    pivot_wider(names_from=source,values_from=c(eur,flag))
  require_cols(wide,c("eur_TOTAL","eur_GOV","flag_TOTAL","flag_GOV"),"Eurostat data")
  ready<-wide |>group_by(year) |>summarise(all_countries=n_distinct(country)==27&&all(is.finite(eur_TOTAL)&eur_TOTAL>0),
     all_gov=all_countries&&all(is.finite(eur_GOV)&eur_GOV>=0&eur_GOV<=eur_TOTAL),.groups="drop")
  stopif(!any(ready$all_gov)||!any(ready$all_countries),"Missing an EU27 common year for the higher education R&D baseline")
  latest<-max(ready$year[ready$all_countries]);mix<-max(ready$year[ready$all_gov])
  main<-wide |>filter(year==latest) |>transmute(country,herd_year=year,herd_eur=eur_TOTAL,
      herd_share=eur_TOTAL/sum(eur_TOTAL),herd_flag=flag_TOTAL)
  gov<-wide |>filter(year==mix) |>transmute(country,mix_year=year,base_eur=eur_TOTAL,
      gov_eur=eur_GOV,gov_share=eur_GOV/eur_TOTAL,gov_flag=flag_GOV,base_flag=flag_TOTAL)
  inner_join(main,gov,by="country",relationship="one-to-one") |>arrange(country)
}
herd_info<-function(countries) {
  c<-countries
  list(year=unique(c$herd_year),qualifier=if(any(grepl("p",c$herd_flag)))"provisional" else "reported",
       total=sum(c$herd_eur),mix=unique(c$mix_year),gov=sum(c$gov_eur),base=sum(c$base_eur),
       gov_share=sum(c$gov_eur)/sum(c$base_eur),
       de_fr=sum(c$herd_share[c$country%in%c("DE","FR")]),
       de_fr_horizon=if("share"%in%names(c))sum(c$share[c$country%in%c("DE","FR")]) else NA_real_)
}
