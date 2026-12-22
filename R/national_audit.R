# Six national and cross-country sources supplement the existing eight public feeds.
health_register<-function(s) {
  h<-s$health;v<-h$files;p<-h$fr_subsidies
  get_stamp<-function(k)v$updated[v$dataset==k][1]
  tibble(
    source=c("BMFTR · Germany","Federal Förderkatalog","Direction du Budget · France",
       "ANR · France","French research ministry","Eurostat · GBARD"),
    figures=c("Institutes","Institutes","Institutes","Institutes","Institutes","Institutes"),
    url=c(de_site,foe_site,h$fr_budget_site,anr_site,
       "https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-structures-recherche-publiques-actives/information/",gb_site),
    product=c("BMFTR table 1.2.2","Public project catalogue, CSV export","PLF operator annexes and initial budgets",
       "ANR_01 DGDS projects and partners since 2010","Active public units, RNSR","gba_nabsfin07"),
    time_field=c("IST actual or SOLL plan, fiscal year","Laufzeit von, project start","LFI N−1 against original PLF N. BI is separate.",
      "Projet.T0 scientifique","Creation year and roster vintage","Budget year, nominal EUR"),
    measure=c("Institutional support, published overall amount. Keep federal and state components. Compare the latest adjacent same-status years.",
      "Sum the federal share of positive direct project records. Count unique FKZ. Show five exact recipients within the broad total. Reporting starts at least 60 days after approval.",
      "Compare LFI and PLF payment credits in euros. P172 Inserm operating subsidy. INCa operating subsidy P204 and transfers P172. Keep initial investment separate.",
      "Sum positive ANR amounts by partner code and start month. Keep only ANR as source and France as location. Count unique projects and funded units separately.",
      "Fixed public research units with code 5 and creation before 2024. Inserm SIREN 180036048 within SIRET. An affiliation does not imply a payment to the parent.",
      "NABS07 health objective in millions of euros. Separate NABS123 and 133 medical research under general knowledge. No addition to programme or institute funding."),
    population=c("DKFZ, HMGU, MDC, HZI, DZNE and BIH. Other all-discipline funders are context only.",
      "AA prefix. Domestic legal recipient, all ministries, all sectors. Direct funding only. Five-centre subset omits BIH. Charité is reported separately.",
      "Programme lines for Inserm and INCa. CNRS and ANR programme 172 serve as context. CP only. Retain a proposal as a proposal.",
      "DGDS actions only. Join RNSR once. Joint labs included. Excludes DGPIE, unmatched units, own funds and missing values. No project-level gross-up.",
      "1,453 public biology, medicine and health units. Of those, 423 name Inserm among their supervising bodies. Use one fixed lookup in all months.",
      "27 member states and Eurostat's own EU27 aggregate. Annual health-purpose budget, all recipients. Require common adjacent years and all countries."),
    pull=c(paste("Checked monthly. Budget release",get_stamp("German institutes")),
      "Requery the full 48-month window. Validate the export against the search count. Two-month lag. Recent commitments are revisable.",
      paste("Discover latest PLF monthly. Release",get_stamp("subsidy"),"Check against the action file."),
      paste("Matched monthly archives dated",get_stamp("ANR projets"),"Recompute 48 months. Two-month lag."),
      "Fixed roster from 16 Dec 2026, verified offline on every run. Rebase all history together if changing it.",
      paste("Check monthly. No interpolation. Last release",get_stamp("EU health budgets"))),
    endpoint=c(de_table_url,foe_url,paste0(plf_root,"/",sub(".*/dataset/([^/]+)/.*","\\1",h$fr_budget_site),"/exports/csv"),
       anr_url,fr_registry_url,paste0(gb_url,"?unit=MIO_EUR&nabs07=NABS07&nabs07=NABS123&nabs07=NABS133&nabs07=TOTAL&sinceTimePeriod=2016&lang=en")),
    first_month=c(as.character(min(h$de_budget$year)),h$months[1],as.character(p$lfi_year[1]),h$months[1],"2026-12-16",as.character(min(h$gbard$year))),
    last_month=c(as.character(max(h$de_budget$year)),h$cut,as.character(p$plf_year[1]),h$cut,"2026-12-16",as.character(max(gb_panel(h$gbard,s$end)$year))),
    assembled=h$checked,rows=c(nrow(h$de_budget),sum(h$de_grants$reason=="In scope"),nrow(p),
       sum(h$fr_grants$reason=="In scope"),sum(h$fr_registry$eligible),nrow(h$gbard)),
    unit=c("institution-years","in-scope FKZ","CP channel rows","positive partner records","fixed units","observations"))
}
health_exports<-function(h,q,e) {
  list(health_sources=h$files,health_grants=q$grants,health_monthly=q$monthly,
    de_institutional=h$de_budget,de_comparison=q$de,de_grants=h$de_grants,de_lookup=de_entities,
    de_screen=h$de_grants |>group_by(reason) |>summarise(records=n(),eur=sum(eur),.groups="drop"),
    fr_budget_lines=h$fr_subsidies,fr_comparison=q$fr,fr_investment=h$fr_initial,fr_payments=h$fr_payment,
    fr_registry=h$fr_registry,fr_partner_awards=h$fr_grants,fr_projects=h$fr_projects,fr_anr_audit=h$fr_audit,
    fr_screen=h$fr_grants |>group_by(reason) |>summarise(records=n(),eur=sum(eur,na.rm=TRUE),.groups="drop"),
    health_gbard=h$gbard,health_countries=q$eu,horizon_institutes=q$named,
    fr_lab_panel=lab_panel(h),horizon_institute_months=q$named_monthly,horizon_institute_projects=ec_panel_records(e),
    health_history=health_values(h,q))
}

health_checks<-function(s,d,ctx,count,check) {
  h<-s$health;q<-d$health;g<-q$grants
  v<-h$de_grants;f<-h$fr_grants
  reg<-filter(h$fr_registry,eligible)
  r<-f |>filter(source=="ANR",country=="France",eur>0,rnsr%in%reg$rnsr)
  a<-v |>filter(month%in%h$months,startsWith(code,"AA"),country=="Deutschland",route=="Direkte Projektförderung",eur>0)
  scope<-list(a,filter(a,recipient%in%de_entities$recipient[1:5]),r,
    filter(r,rnsr%in%reg$rnsr[reg$inserm]))
  b<-q$de[1,]
  plan<-filter(h$de_budget,year%in%c(b$year,b$prior_year),id%in%de_entities$id[1:6])
  aa<-h$fr_projects |>left_join(f |>group_by(project) |>summarise(rollup=sum(eur,na.rm=TRUE),.groups="drop"),by="project")
  gr<-filter(q$eu,country!="EU27_2020")
  labs<-lab_panel(h)
  funded<-filter(labs,inserm,records>0)
  im<-q$named_monthly |>filter(month==h$cut)
  source_g<-filter(h$gbard,year==gr$year[1],objective=="NABS07",country!="EU27_2020")
  inst<-s$europe$eu |>filter(month%in%months_to(h$cut,12),organisationID%in%ec_institutes$organisationID)
  vr<-q$monthly |>filter(month==h$cut) |>arrange(match(id,names(nat_labels)))
  screen<-map_dfr(seq_along(scope),function(j) {
    x<-scope[[j]];i<-j+3L;name<-unname(nat_labels[j]);m<-months_to(h$cut,12)
    current<-x$eur[x$month%in%m];prior<-x$eur[x$month%in%months_to(shift(h$cut,-12),12)]
    series<-q$monthly |>filter(id==names(nat_labels)[j])
    calc<-map_dbl(h$months,~sum(x$eur[x$month==.x]))
    bind_rows(count(paste(name,"• 48 monthly amounts"),max(abs(series$eur-calc)),0,"EUR",.01),
      count(paste(name,"• prior comparison"),g$eur_prior[j],sum(prior),"EUR",.01),
      count(paste(name,"• current comparison"),g$eur[j],sum(current),"EUR",.01),
      count(paste(name,"• positive records"),g$records[j],length(current)),
      count(paste(name,"• excluding largest in each year"),g$ex_largest_yoy[j],
        ratio(sum(current)-max(current),sum(prior)-max(prior)),"ratio",.0000001))
  })
  bind_rows(
    check("Domestic windows match European grant cutoff",h$cut==ctx$eu_end&&identical(h$months,s$europe$months)),
    check("All national source dates on or before assembly",all(h$files$updated<=s$asof)),
    count("German search results match the CSV export",nrow(v),h$files$count[h$files$dataset=="German health grants"]),
    count("Unique federal grant references",n_distinct(v$reference),nrow(v)),
    count("German grant scope",sum(v$reason=="In scope"),nrow(a)),
    check("Five centre names reviewed across all four years",all(five_ids%in%v$id)&&!any(v$id=="BIH",na.rm=TRUE)),
    count("German adjacent institute years on the same basis",sum(plan$basis==b$basis),12,"institute-years"),
    count("Six German institutions, latest year",sum(plan$total[plan$year==b$year]),b$total,"EUR",.1),
    count("Six German institutions, prior year",sum(plan$total[plan$year==b$prior_year]),b$prior,"EUR",.1),
    count("Federal and state splits at published precision",max(abs(plan$federal+plan$states-plan$total)),0,"EUR",100001),
    count("French subsidy totals tie to action detail",max(abs(h$fr_subsidies$plf_eur-h$fr_subsidies$detail_eur)),0,"EUR",.01),
    check("French proposal and initial law are adjacent",all(q$fr$plf_year==q$fr$lfi_year+1L)),
    count("INCa operating and transfer credits",q$fr$plf_eur[2],sum(q$fr$plf_eur[3:4]),"EUR",.01),
    count("Inserm initial payment credits",sum(h$fr_payment$eur[1:3]),h$fr_payment$eur[4],"EUR",.01),
    count("Unique ANR partner codes",n_distinct(f$reference),nrow(f)),
    count("Project to partner join retains all rows",nrow(f),sum(h$fr_projects$partners)),
    count("ANR partner table rollups reproduced",max(abs(aa$partners_eur-aa$rollup)),0,"EUR",.01),
    count("ANR amount gaps explicitly recorded",sum(aa$flag=="Amounts differ"),h$fr_audit$discrepant_projects,"projects"),
    count("Positive funding on missing project keys",h$fr_audit$unmatched_eur,0,"EUR",.01),
    count("ANR project coverage before lab filter",n_distinct(aa$month),48,"months"),
    count("French fixed biology, medicine and health panel",n_distinct(reg$rnsr),1453,"units"),
    count("Inserm supervision via SIREN",sum(reg$inserm),423,"units"),
    count("Double-check supervision via UAI",sum(str_detect(coalesce(reg$uai,""),"(^|,)0755364Y(,|$)")!=reg$inserm),0),
    count("ANR records in the fixed roster",sum(f$reason=="In scope"),nrow(r)),
    count("Countries with comparable GBARD funding",nrow(gr),27,"countries"),
    count("Health objective budgets match Eurostat by country",max(abs(gr$eur-source_g$eur[match(gr$country,source_g$country)])),0,"EUR",.01),
    count("ANR roster to funded partner award amounts",sum(labs$eur),g$eur[3],"EUR",.01),
    count("Inserm-linked lab totals to ANR partner awards",sum(funded$eur),g$eur[4],"EUR",.01),
    count("Funded Inserm-linked labs",nrow(funded),g$units[4],"labs"),
    count("Exact CORDIS ID panel",n_distinct(q$named$organisationID),16,"institutes"),
    count("Institute history covers 16 IDs in each of 48 months",nrow(q$named_monthly),16*48,"rows"),
    count("Horizon institute histories to current values",
       max(abs(im$eur_12m-q$named$eur[match(im$id,q$named$id)])),0,"EUR",.01),
    count("Current CORDIS panel net funding",sum(inst$netEcContribution),sum(q$named$eur),"EUR",.01),
    count("Domestic 12-month totals vs. source rows",max(abs(vr$eur_12m-g$eur)),0,"EUR",.01),
    count("Domestic 12-month project counts",max(abs(vr$projects_12m-g$projects)),0,"projects"),screen)
}
