nih_url <- "https://api.reporter.nih.gov/v2/projects/search"
mts_url <- "https://api.fiscaldata.treasury.gov/services/api/fiscal_service/v1/accounting/mts/mts_table_5"
nih_fields <- c("ApplId","SubprojectId","FiscalYear","ProjectNum","Organization","AwardType",
 "ActivityCode","AwardAmount","PrincipalInvestigators","AgencyIcAdmin","OrganizationType",
 "AwardNoticeDate","MechanismCodeDc","CoreProjectNum","ProjectTitle","AbstractText","AgencyCode",
 "FundingMechanism","DirectCostAmt","IndirectCostAmt","MultiyearAwardFlag","BudgetStart",
 "BudgetEnd","ProjectEndDate","ProjectStartDate","OpportunityNumber","CovidResponse")
nih_part <- function(start,end,rev,offset=0L) {
  crit<-list(award_notice_date=list(from_date=as.character(start),to_date=as.character(end)),
             agencies=list("NIH"),exclude_subprojects=TRUE)
  body<-list(criteria=crit,limit=500L,offset=offset,include_fields=nih_fields,
             sort_field="appl_id",sort_order="asc")
  bytes<-fetch(paste("nihWithAbstract",rev,start,end,offset,sep="/"),nih_url,post=body,spacing=1.13)
  j<-decode(bytes)
  stopif(is.null(j$meta$total)||j$meta$offset!=offset,"Missing NIH response metadata")
  if(j$meta$total==0)return(list(total=0L,rows=NULL))
  x<-j$results
  require_cols(x,c("appl_id","subproject_id","award_notice_date","project_num","agency_code","award_amount",
                   "mechanism_code_dc","multiyear_award_flag","organization.org_name"),"RePORTER")
  stopif(nrow(x)!=min(j$meta$limit,j$meta$total-offset), "Incomplete NIH page")
  col<-function(n) if(n %in% names(x))x[[n]] else rep(NA_character_,nrow(x))
  pis<-x$principal_investigators
  pi_all<-map_chr(pis,function(p) if(is.data.frame(p))join_txt(p$profile_id,"|") else "")
  pi_contact<-map_chr(pis,function(p) if(is.data.frame(p))join_txt(p$profile_id[p$is_contact_pi %in% TRUE],"|") else "")
  out<-tibble(appl_id=as.character(x$appl_id), sub_id=as.character(x$subproject_id), fy=x$fiscal_year,
    project=x$project_num,core=x$core_project_num,activity=x$activity_code,type=as.character(x$award_type),
    notice=substr(x$award_notice_date,1,10),month=ym(notice),agency=x$agency_code,institute=col("agency_ic_admin.abbreviation"),
    mechanism=x$mechanism_code_dc,funding=x$funding_mechanism,
    amount=as.numeric(x$award_amount),direct=as.numeric(col("direct_cost_amt")),indirect=as.numeric(col("indirect_cost_amt")),
    myf=x$multiyear_award_flag,org=x$organization.org_name,org_id=as.character(col("organization.org_ipf_code")),
    org_type=as.character(col("organization_type.code")),org_class=col("organization_type.name"),
    country=col("organization.org_country"),state=col("organization.org_state"),
    pi_ids=pi_all,contact_pi_id=pi_contact, title=clean(x$project_title),
    budget_start=substr(col("budget_start"),1,10),budget_end=substr(col("budget_end"),1,10),
    project_start=substr(col("project_start_date"),1,10),project_end=substr(col("project_end_date"),1,10),
    opportunity=col("opportunity_number"),covid=as.character(col("covid_response")))
  require_cols(x,"abstract_text","RePORTER grant text")
  out<-bind_cols(out,grant_screen(out$title,x$abstract_text))
  stopif(anyNA(out$notice)||any(out$notice<as.character(start)|out$notice>as.character(end)),"NIH ignored date filter")
  list(total=j$meta$total,rows=out,limit=j$meta$limit)
}
nih_window <- function(a,b,rev) {
  x<-nih_part(a,b,rev)
  if(!x$total)return(tibble())
  if(x$total>14500L) {
    stopif(a==b,"NIH API daily cap reached, switch to ExPORTER")
    mid<-a+floor(as.numeric(b-a)/2)
    data<-bind_rows(nih_window(a,mid,rev),nih_window(mid+1,b,rev))
  } else {
    data<-x$rows
    if(x$total>x$limit) {
      more<-map(seq(x$limit,x$total-1L,by=x$limit),function(off) {
        part<-nih_part(a,b,rev,off)
        stopif(part$total!=x$total,"NIH vintage changed within page set. Rerun in a fresh cache.")
        part$rows
      })
      data<-bind_rows(data,more)
    }
  }
  stopif(nrow(data)!=x$total,"NIH record count differs from search")
  check_unique(data,"appl_id")
  data
}
pull_nih <- function(months,asof,freeze_before) {
  x<-map(rev(months),function(m){
    r<-revkey(m,asof,freeze_before)
    data<-cache_eval(paste(paste0("projects-",substr(digest::digest(grant_dictionary()),1,10)),r,m,sep="/"),function() nih_window(first_day(m),last_day(m),r))
    message("NIH ",m,"    ",nrow(data)," award notices")
    data
  }) |> bind_rows()
  check_unique(x,"appl_id")
  x |> arrange(notice,appl_id)
}
pull_mts <- function(months,asof) {
  q<-list(filter=paste0("record_date:gte:",first_day(min(months)),",record_date:lte:",last_day(max(months)),
          ",classification_desc:eq:National Institutes of Health"),'page[size]'=as.character(length(months)*3))
  j<-decode(fetch(paste0("mts/",asof,"/",min(months),"_",max(months)),mts_url,query=q))
  x<-j$data |> transmute(month=ym(record_date),outlays=as.numeric(current_month_net_outly_amt),line_code_nbr,
                  gross=as.numeric(current_month_gross_outly_amt),fytd=as.numeric(current_fytd_net_outly_amt),
                  prior_fytd=as.numeric(prior_fytd_net_outly_amt))
  check_unique(x,"month")
  stopif(!setequal(x$month,months)||anyNA(x$outlays),"Treasury MTS month incomplete. Use the latest fully published month.")
  arrange(x,month)
}
