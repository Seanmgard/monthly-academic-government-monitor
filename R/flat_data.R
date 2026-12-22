# The full workbook is a set of independent source tables. Never join a monthly
# total onto detail records or expand papers by the number of grants or topics.
data_names <- c("PubMed"="tblPubMed","NIH"="tblNIH","NSF"="tblNSF",
                "Contracts"="tblContracts","US monthly"="tblUSMonthly",
                "European grants"="tblEuropeanGrants","EU funding"="tblEUFunding")
# Use calendar dates in Excel. Keep native years, budget periods and call codes
# as text where the source reports less than a full date.
data_date <- function(x) {
  if(inherits(x,"Date"))return(x)
  x[x==""]<-NA_character_
  days<-unique(x)
  d<-as.Date(days,"%Y-%m-%d")
  stopif(any(!is.na(days)&(is.na(d)|format(d,"%Y-%m-%d")!=days)),"Unexpected full date. Check the release.")
  d[match(x,days)]
}
data_month <- function(x)data_date(paste0(x,"-01"))

# One row per PMID. Each list is a distinct set. The long junction files keep
# exact many-to-many pairs for users who need them.
group_text <- function(keys,ids,values){
  use<-!is.na(ids)&!is.na(values)&nzchar(values)
  if(!any(use))return(rep(NA_character_,length(keys)))
  groups<-split(values[use],ids[use])
  v<-vapply(groups,function(x)paste(unique(x),collapse=" | "),character(1))
  unname(v[match(keys,names(v))])
}
paper_table <- function(z) {
  h<-z$pubmed_hits;g<-z$grants
  # Preserve EDAT, the paper's own dates and the actual search classifications.
  # A PMID remains in the table even if it failed the publication screen.
  p<-z$papers |>arrange(desc(edat),desc(pmid))
  hit<-which(g$match_in_window %in% TRUE)
  p |> transmute(
    month=data_month(month), pmid, in_panel, topics, named, named_tickers,
    watch_tickers, title, journal, edat=data_date(edat), first_author,
    workflows, search_ids=group_text(pmid,h$pmid,h$ID),
    grant_ids=group_text(pmid,g$pmid,g$grant_id),
    matched_cores=group_text(pmid,g$pmid[hit],g$core[hit]),
    grant_agencies=group_text(pmid,g$pmid,g$agency),
    first_affiliation,mesh,types,review_article,preprint,notice,corrections,older_deposit,comparison,clinical_evidence,
    epub=data_date(epub),issue_date,doi,url)
}
nih_table <- function(z) {
  # Retain the existing notice-date, parent-grant, mechanism and FY filters.
  # Use static organisation identifiers and the existing S10 classification.
  x<-z$nih_notices |>filter(reason=="In scope") |>
      left_join(select(z$s10_grants,appl_id,technology,platform,replace_upgrade),
                by="appl_id",relationship="one-to-one") |>
      arrange(desc(notice),desc(amount),appl_id)
  rank<-z$academic_cohort$rank[match(x$org_id,z$academic_cohort$org_id)]
  x |> transmute(
    month=data_month(month),appl_id,award_usd=amount,org,institute,activity,
    mechanism,type,myf,core,notice=data_date(notice),fy,project,title,
    org_id,state,country,org_class,org_type,
    cohort_rank=if_else(org_type=="10"&country=="UNITED STATES",.env$rank,NA_integer_),
    direct_usd=direct,indirect_usd=indirect,funding,technology,platform,replace_upgrade,
    project_start=data_date(project_start),project_end=data_date(project_end),
    budget_start=data_date(budget_start),budget_end=data_date(budget_end),
    contact_pi_id,pi_ids,opportunity,
    grant_mentions=grant_labels(mention_ids,z$nih_mention_rules),
    platform_owners=grant_labels(mention_ids,z$nih_mention_rules,TRUE),abstract_available)
}
nsf_table <- function(z) {
  z$nsf_awards |>arrange(desc(award_date),id) |>
    transmute(month=data_month(month),award_id=id,org,program,mri,
      estimated_cost_usd=estimated_cost,cumulative_obligations_usd=cumulative_obligations,
      award_date=data_date(award_date),transaction,title,url)
}
contract_table <- function(z) {
  z$contracts |>arrange(desc(action),desc(obligation),key,mod) |>
    transmute(month=data_month(month),department,obligation_usd=obligation,
      supplier,recipient,agency,action_date=data_date(action),award_id,modification=mod,
      award_type,psc,uei,description,award_key=key,url)
}
monthly_inputs <- function(z) {
  # These observations exist only at source-month level. Keep even zero months.
  z$treasury |>
    left_join(select(z$pubmed_monthly,month,all_pubmed),by="month",relationship="one-to-one") |>
    left_join(select(z$nsf_audit,month,response_records),by="month",relationship="one-to-one") |>
    left_join(select(z$contracts_audit,month,api_actions,api_net),by="month",relationship="one-to-one") |>
    arrange(desc(month)) |>
    transmute(fy=fy_of(month),month=data_month(month),nih_net_outlays_usd=outlays,
        pubmed_entries=all_pubmed,nsf_awards=response_records,contract_actions=api_actions,
        contract_obligations_usd=api_net,nih_gross_outlays_usd=gross,
        nih_fytd_usd=fytd,nih_prior_fytd_usd=prior_fytd,treasury_line=as.character(line_code_nbr)) |>
    relocate(fy,.after=nih_prior_fytd_usd)
}
europe_grant_table <- function(z) {
  # One row per reported funding event. EC amounts belong to the participant,
  # ANR to an eligible partner, Germany to a funding reference and UKRI to a lead.
  ec<-z$cordis_allocations |>filter(reason=="In scope") |>
    transmute(month,source="CORDIS",country,amount_eur=netEcContribution,
       institution=name,event_date=ecSignatureDate,basis="EC signature",sector=activityType,
       horizon_health=health,project_id=projectID,org_id=organisationID,reference=as.character(order),
       role,programme="Horizon Europe",status=project_status,
       reference_institute=z$health_examples$institution[match(organisationID,z$health_examples$organisationID)],
       url=paste0("https://cordis.europa.eu/project/id/",projectID))
  uk<-z$uk_awards |>filter(reason=="In scope") |>
    transmute(month,source="UKRI",country="UK",amount_gbp=totalGrantValue,
       institution=leadOrgName,event_date=startDate,basis="UK grant start",sector=type,
       project_id=financeAwardId,org_id=leadOrgId,reference=grantRefNumber,role="Lead",
       programme=code,status=projectStatus,funder=fundingOrgName,url)
  de<-z$de_grants |>filter(reason=="In scope") |>
    transmute(month,source="Foerderkatalog",country="DE",amount_eur=eur,
       institution=recipient,event_date=start,basis="Federal grant start",project_id=reference,
       role="Recipient",reference=code,programme,funder=ministry,
       reference_institute=z$de_lookup$label[match(id,z$de_lookup$id)],url)
  fr<-z$fr_partner_awards |>filter(reason=="In scope") |>
    transmute(month,source="ANR",country="FR",amount_eur=eur,
       institution=applicant,event_date=start,basis="ANR partner start",project_id=project,
       org_id=rnsr,reference,role="Partner",programme="DGDS",inserm_link=inserm,
       status=flag,funder="ANR",url)
  bind_rows(ec,uk,de,fr) |>arrange(desc(event_date),source,country,project_id,org_id,reference) |>
    mutate(month=data_month(month),event_date=data_date(event_date)) |>
    select(month,source,country,amount_eur,amount_gbp,institution,sector,horizon_health,
           event_date,basis,project_id,org_id,reference,role,programme,funder,reference_institute,
           inserm_link,status,url)
}

eu_funding_table <- function(z) {
  # Keep native periods and local currencies. Values belong to distinct series.
  # The 27 member states are individual rows. Area totals are intentionally excluded.
  labels<-c(INST="Institutional funding",PRJ="Project funding",TOTAL="All sources",
            P2="Intermediate consumption",P51G="Gross fixed capital formation",TE="Total expenditure",
            CAP="Capital expenditure",CAP_INSTRM="Instruments and equipment",GOV="Government source",
            GOV_GUF="General university funds",GOV_DIR="Direct government funding",ROW_EC="European Commission",
            GOV_CTL="Central government",GOV_REG="Regional government",GOV_NPI="Government-controlled non-profits",
            HEST_UNIHOS="University hospitals",HEST_UNIRI="University research institutes",
            FORD1="Natural sciences",FORD3="Medical and health sciences",NABS07="Health objective",
            NABS123="Medical sciences in general university funds",NABS133="Medical sciences in other general knowledge")
  family<-c(rd_e_gerdfund="R&D by funding source",gba_nabsfin07="R&D budget by objective",
            rd_e_gerdsc="R&D by field",rd_e_gerdcost="R&D by cost",rd_e_gerdins="R&D by institution",
            gba_fundmod="R&D budget by funding mode",gov_10a_exp="Government health R&D")
  e<-bind_rows(z$eu27_values,z$health_gbard |>filter(country%in%names(eu27)) |>
        transmute(dataset="gba_nabsfin07",country,year,sector="GBARD",detail=objective,eur,flag,updated)) |>
    transmute(country,period=as.character(year),source="Eurostat",series=dataset,
      measure=if_else(detail=="TOTAL"&sector=="GBARD","All R&D budgets",unname(labels[detail])),
      amount=eur,currency="EUR",frequency="Annual",basis=unname(family[dataset]),sector,detail,
      flag,updated,eligible=is.finite(eur))
  stopif(anyNA(e$measure)||anyNA(e$basis),"New Eurostat indicator. Assign its label before release.")
  n<-z$national_dictionary |>
    left_join(z$national_history,by=c("country","series"),relationship="one-to-many") |>
    left_join(z$national_status,by="country",relationship="many-to-one") |>
    transmute(country,period,source,series,measure=label,amount=value,currency,frequency,basis,
        detail=scope,national_headline=primary,eligible=coalesce(eligible,FALSE),
        flag=case_when(!loaded~message,is.na(period)~"No available release",series=="CY_RIF"&eligible~"Partial index",
              series=="RO_PCE"~"Call limit",TRUE~comment),records,reported)
  c<-z$cohesion_history |>
    select(country,period,plan,eu_plan,selected,declared,fixed_selected,fixed_declared,older,under_review) |>
    pivot_longer(c(plan,eu_plan,selected,declared,fixed_selected,fixed_declared),names_to="detail",values_to="amount") |>
    transmute(country,period,source="DG REGIO",series="3git-md5z",
       measure=recode(detail,plan="Planned cost",selected="Selected cost",declared="Declared spending",
                      eu_plan="Planned EU contribution",fixed_selected="Fixed assets in selected cost",
                      fixed_declared="Fixed assets in declared spending"),
       amount,currency="EUR",frequency="Reporting cycle",basis="Cumulative eligible cost",detail,
       flag=paste0(if_else(older>0,"B",""),if_else(under_review>0,"R","")),eligible=is.finite(amount))
  de<-z$de_institutional |>
    pivot_longer(c(federal,states),names_to="detail",values_to="amount") |>
    transmute(country="DE",period=as.character(year),source="BMFTR",series=paste0("DE_",id),
      measure=reported_name,amount,currency="EUR",frequency="Annual",
      basis=if_else(basis=="SOLL","Plan","Actual"),detail,eligible=is.finite(amount),updated)
  fr<-map_dfr(c("lfi","plf"),function(k)
    z$fr_budget_lines |>
      transmute(country="FR",period=as.character(.data[[paste0(k,"_year")]]),
         source="Direction du Budget",series=paste("FR",id,programme,sep="_"),
         measure=operator,amount=.data[[paste0(k,"_eur")]],currency="EUR",frequency="Annual",
         basis=if(k=="lfi")"Initial law" else "Proposed budget",detail=category,eligible=is.finite(amount)))
  # These budget schedules are different views. Exclude the payment subtotal.
  assets<-z$fr_investment |>
    transmute(country="FR",period=as.character(year),source="Direction du Budget",
       series=paste0("FR_",id,"_BI"),measure=id,amount=investment_eur,currency="EUR",
       frequency="Annual",basis="Initial budget",detail="Planned investment",eligible=is.finite(amount))
  pay<-z$fr_payments |> filter(category!="Total planned payment credits") |>
    transmute(country="FR",period=as.character(year),source="Direction du Budget",
       series=paste0("FR_",id,"_CP"),measure=id,amount=eur,currency="EUR",frequency="Annual",
       basis="Planned payment credits",detail=category,eligible=is.finite(amount))
  bind_rows(e,n,c,de,fr,assets,pay) |>
    mutate(country_name=unname(eu27[country]),updated=data_date(updated),
      national_headline=coalesce(national_headline,FALSE),
      category=case_when(series%in%z$national_dictionary$series~"National series",
        source=="Eurostat"~"Eurostat",source=="DG REGIO"~"Cohesion",TRUE~"Institute budget")) |>
    select(country,period,category,series,amount,currency,measure,source,frequency,basis,sector,
           detail,eligible,national_headline,flag,records,reported,country_name,updated) |>
    arrange(country,desc(period),source,series,sector,detail)
}

flat_tables <- function(z) {
  a<-list(PubMed=paper_table(z),NIH=nih_table(z),NSF=nsf_table(z),
    Contracts=contract_table(z),"US monthly"=monthly_inputs(z),
    "European grants"=europe_grant_table(z),"EU funding"=eu_funding_table(z))
  check_data_tables(a,z)
  a
}
check_data_tables <- function(a,z){
  stopif(!identical(names(a),names(data_names)),"Source table contract changed.")
  for(nm in names(a)){
    x<-a[[nm]]
    stopif(!nrow(x)||nrow(x)>=1048576L||anyDuplicated(tolower(names(x)))>0,
           "Review size or headers on ",nm)
    if("month"%in%names(x))stopif(anyNA(x$month)||!inherits(x$month,"Date"),"Missing observation month on ",nm)
  }
  check_unique(a$PubMed,"pmid");check_unique(a$NIH,"appl_id");check_unique(a$NSF,"award_id")
  check_unique(a$Contracts,c("award_key","modification","action_date"))
  us<-a[["US monthly"]];check_unique(us,"month")
  x<-a[["European grants"]];p<-a[["EU funding"]]
  check_unique(filter(x,source=="CORDIS"),c("project_id","org_id","reference"))
  check_unique(filter(x,source%in%c("UKRI","Foerderkatalog")),c("source","project_id"))
  check_unique(filter(x,source=="ANR"),"reference")
  stopif(any(is.na(x$amount_eur)==is.na(x$amount_gbp))||any((x$source=="UKRI")!=is.finite(x$amount_gbp)),
         "Review European grant currencies.")
  stopif(!setequal(p$country,names(eu27))||!all(z$national_dictionary$series%in%p$series)||
         !setequal(p$country[p$national_headline],names(eu27))||
         any(p$eligible & !is.finite(p$amount)),"EU funding coverage is incomplete.")
  stopif(anyDuplicated(p[c("country","period","source","series","sector","detail","basis")])>0,
         "Duplicate EU funding observation.")
  stopif(nrow(us)!=38L||anyNA(us[c("nih_net_outlays_usd","pubmed_entries","nsf_awards",
                    "contract_actions","contract_obligations_usd")]),"Missing monthly source totals.")
  stopif(nrow(a$PubMed)!=nrow(z$papers)||anyNA(a$PubMed$search_ids)||
           !setequal(a$PubMed$pmid,z$papers$pmid),"Check PMID consolidation.")
  stopif(any(!is.na(a$NIH$technology)!=(a$NIH$activity=="S10"))||
          any(!is.finite(a$NIH$award_usd)),"Check NIH award fields.")
  check_total<-function(month,amount,period,expected,label){
    agg<-tapply(amount,format(month,"%Y-%m"),sum)
    y<-as.numeric(agg[period]);y[!period%in%names(agg)]<-0
    stopif(!all(names(agg)%in%period)||anyNA(y)||anyNA(expected)||any(abs(y-expected)>.015),
           "Monthly tie-out failed for ",label)
  }
  m<-z$monthly$month
  check_total(a$PubMed$month,as.integer(a$PubMed$in_panel),m,z$monthly$pubmed,"PubMed")
  check_total(a$NIH$month,a$NIH$award_usd,m,z$monthly$awards,"NIH")
  check_total(a$NIH$month,rep(1,nrow(a$NIH)),z$nih_monthly$month,z$nih_monthly$notices,"NIH application count")
  check_total(us$month,us$nih_net_outlays_usd,m,z$monthly$outlays,"Treasury")
  check_total(us$month,us$pubmed_entries,m,z$monthly$all_pubmed,"PubMed denominator")
  check_total(a$NSF$month,rep(1,nrow(a$NSF)),format(us$month,"%Y-%m"),us$nsf_awards,"NSF")
  check_total(a$Contracts$month,a$Contracts$obligation_usd,format(us$month,"%Y-%m"),us$contract_obligations_usd,"USAspending")
  check_total(a$Contracts$month,rep(1,nrow(a$Contracts)),format(us$month,"%Y-%m"),us$contract_actions,"contract count")
  for(k in c("CORDIS","UKRI","Foerderkatalog","ANR")){
    target<-switch(k,CORDIS=with(z$europe_monthly,eu_eur+rec_eur),UKRI=z$europe_monthly$uk_gbp,
           Foerderkatalog=filter(z$health_monthly,id=="DE") |>arrange(month) |>pull(eur),
           ANR=filter(z$health_monthly,id=="FR") |>arrange(month) |>pull(eur))
    q<-filter(x,source==k)
    check_total(q$month,coalesce(q$amount_eur,q$amount_gbp),z$europe_monthly$month,target,k)
  }
  invisible(TRUE)
}


# Optional display window. It affects Excel only and never changes source evidence,
# rolling comparisons, attached EU reports or the research note.
check_excel_months <- function(n) {
  stopif(!is.null(n)&&(!is.numeric(n)||length(n)!=1L||!is.finite(n)||n<1||n>48||n!=as.integer(n)),
        "Use NULL for all available history or choose 1 to 48 whole months for Excel.")
}
excel_window <- function(tables,end,eu_end,excel_months=NULL) {
  check_excel_months(excel_months)
  if(is.null(excel_months))return(tables)
  imap(tables,function(t,k) {
    if(!"month"%in%names(t))return(t)
    last<-if(k=="European grants")eu_end else end
    start<-first_day(shift(last,1L-as.integer(excel_months)))
    t[t$month>=start,,drop=FALSE]
  })
}
table_grid <- function(tables) {
  unit<-c("One search-matched article per PMID. Filter in_panel for the note.",
    "One eligible parent grant notice per application ID. S10 is included.",
    "One award per NSF ID. Obligations are cumulative.",
    "One signed action. Negative modifications reduce obligations.",
    "One calendar month. Treasury, PubMed, NSF and USAspending monthly inputs.",
    "One reported allocation or grant. Filter source before summing within a currency.",
    "One series per country, native period, sector, basis and detail. Filter before aggregating.")
  imap_dfr(tables,function(t,k){
    y<-if("month"%in%names(t))format(t$month,"%Y-%m") else t$period
    y<-y[!is.na(y)]
    tibble(sheet=k,table=data_names[[k]],rows=nrow(t),columns=ncol(t),
      first_period=if(length(y))min(y) else "",last_period=if(length(y))max(y) else "",
      observation=unit[match(k,names(data_names))])
  })
}

