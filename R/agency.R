# Country programmes are independent observations. Never convert, rank or sum across series.
# The first entry for a country is fixed for the print comparison, including on retrieval failure.
programme_dictionary<-function(){
  line<-function(series,source,label,basis,scope,method,url,endpoint=url,frequency="Annual"){
    tibble(country=substr(series,1,2),series,source,label,basis,scope,method,url,endpoint,frequency)
  }
  h<-bind_rows(
   line("AT_FWF","Austrian Science Fund","FWF health approvals","Approval date","Health",
       "Positive funding for Human Medicine, Health Sciences. Full project value including other tags. Exclude withdrawn projects.",fwf_info,fwf_api,"Rolling year"),
   line("BE_HEALTH","BELSPO · MERI","Health R&D budget","Final budget","Health",
       "Tables 2.2 to 7.2. NABS 07 current prices. Sum five authorities, check against national total. Exclude initial years marked i.",be_info,be_prefix),
   line("BE_PLAN","BELSPO · MERI","Health R&D initial plan","Initial budget","Health",
       "Same five authorities, only initial-year columns marked i. Never linked to final series for growth.",be_info,be_prefix),
   line("BE_SCI","BELSPO · MERI","Sciensano R&D subsidy","Final budget","Institute",
       "O&O component of Dotation Sciensano, final article series since 2019. The detailed vintage can lag national data.",be_info,be_detail),
   line("BE_SCI_I","BELSPO · MERI","Sciensano initial subsidy","Initial budget","Institute",
       "O&O component of Dotation Sciensano, initial-year suffix i only.",be_info,be_detail),
   line("BG_BAS","Bulgarian Academy of Sciences","Academy state transfer","Original budget","All fields",
       "Original state transfer to BAS in its annual report. Exclude later amendments. Require identical currency for comparison.",bg_info),
   line("HR_IP","Croatian Science Foundation","HRZZ health projects","Call year","Health",
       "IP projects tagged Biomedicine and health sciences. Full project value. Includes mixed disciplines and all recorded statuses.",hr_info,hr_link),
   line("CY_RIF","RIF via OpenAIRE","RIF indexed starts","Start year","All fields",
       "Partial index of RIF projects. Positive EUR funding. Use years with records in all four quarters and keep incomplete years in detail.",cy_source,cy_api),
   line("CZ_CORE","IS VaVaI · CEA","Health ministry institutes","Assigned","Health",
       "CEA recipient file. Ministry MZ0, VOZV institutional development, PRI assigned support. Czech organisations.",cz_info,paste0(cz_endpoint,cz_routes["czb"])),
   line("CZ_USED","IS VaVaI · CEA","Health institute spending","Reported use","Health",
       "Same CEA recipient file and MZ0 VOZV development support. CER-1 reported use. Keep separate from PRI.",cz_info,paste0(cz_endpoint,cz_routes["czb"])),
   line("CZ_MZ","IS VaVaI · CEP","Ministry project starts","Start date","Health",
       "State support over the full MZ0 project. Reconcile every participant amount including foreign partners to the project.",cz_info,paste0(cz_endpoint,cz_routes["czp"]),"Rolling year"),
   line("DK_MED","Statistics Denmark","Medical R&D funding","External funds","Health",
       "FOUOFF09. Public research survey, medical and health sciences. Research boards, other government and other public external sources.",dk_off,dk_off),
   line("DK_CAP","Statistics Denmark","Medical R&D capital","Expenditure","Health",
       "FOUOFF07. Medical and health sciences, capital expenditure in the public research survey. All sources.",dk_cap),
   line("DK_BUD","Statistics Denmark","Disease research plan","Appropriation","Health",
       "FOUBUD1. Central government appropriation by sector. Disease objective 070.",dk_budget),
   line("EE_ETAG","Estonian Research Council","New ETAG grants","First-year funds","All fields",
       "Table 8 by host. Funding in the specified year on newly awarded grants. Blank amounts excluded. Check against published totals.",ee_link),
   line("FI_RCF","Vipunen","Research Council income","Final accounts","All fields",
       "Research Council of Finland grant income at Finnish universities in final standalone accounts. Exclude provisional and consolidated accounts.",fi_info,fi_link),
   line("FR_ANR","ANR · DGDS","ANR health lab starts","Start date","Health",
       "Positive ANR shares for partners at French biology, medicine and health units. Fixed RNSR roster. Joint laboratories included.",anr_site,anr_url,"Rolling year"),
   line("DE_FK","Federal Förderkatalog","Federal health starts","Start date","Health",
       "AA health research prefix. Positive direct federal funding at domestic recipients across all sectors. Full grant per FKZ.",foe_site,foe_url,"Rolling year"),
   line("EL_ORD","EKT","Ordinary R&D budget","Preliminary","All fields",
       "Headline box for institutional R&D from the ordinary budget. Conflicting total on the same page. Do not combine components.",gr_info),
   line("EL_PIP","EKT","Public investment plan","Preliminary","All fields",
       "Public investment programme box only. Published total conflict and 2023 series break. No inferred residual.",gr_info),
   line("HU_NKKP","NKFIH","NKKP grants","Call year","All fields",
       "Awarded HUF for STARTING, ADVANCED and EXCELLENCE. Other calls excluded. Recent decisions can change.",hu_info),
   line("IE_RI","Research Ireland","Grant commitments","Start year","All fields",
       "Award Amount on Research Ireland commitments by actual start year, including negative entries. Exclude partial inaugural 2024 from comparisons.",ie_info,ie_link),
   line("IT_VQR","MUR · FFO","University VQR allocation","Allocation","All fields",
       "Ordinary financing fund. Table 1 column 9, research quality component. Validate institution rows against A+B+C.",it_hub),
   line("LV_HLTH","Latvia CSB","Health R&D budget","Budget","Health",
       "ZPR070 NABS 07. Higher education and government performers only. Check against the full national release. Overlaps Eurostat.",lv_info,lv_api),
   line("LT_LMT","Research Council of Lithuania","Council expenditure","YTD spending","All fields",
       "Consolidated 2+3 total expenditure, used column, including administration. Match equivalent year-to-date quarters.",lt_info,lt_info,"Quarterly"),
   line("LU_CORE","Luxembourg FNR","CORE awards","Final call","All fields",
       "CORE lead funding commitments in the latest two final calls. Keep the preliminary announcement separate.", "https://www.fnr.lu/",lu_api),
   line("LU_PRE","Luxembourg FNR","CORE early result","Preliminary","All fields",
       "Preliminary CORE call funding. No comparison to final results.","https://www.fnr.lu/",lu_api),
   line("MT_MED","Malta NSO","Medical R&D expenditure","Expenditure","Health",
       "Annual release, Table 4. Medical and health sciences. Higher education and government, all sources. Overlaps Eurostat.",mt_info),
   line("MT_EQUIP","Malta NSO","R&D equipment","Expenditure","All fields",
       "Table 3. Instruments and equipment, higher education and government. All fields and sources. Overlaps Eurostat.",mt_info),
   line("NL_NWO","NWO · NWOpen","Disclosed NWO awards","Reporting year","All fields",
       "Sum disclosed award_amount by reporting_year. Unreported values excluded. Main affiliation does not receive an attributed share.",nl_info,nl_link),
   line("PL_NCN","RAD-on · POL-on","NCN life sciences","Grant year","Life sciences",
       "NCN grantDate and nationalFunds. NZ1 to NZ9 includes agriculture. One amount per project reference. Omit conflicting amounts or years.",pl_info,pl_url),
   line("PT_FCT","FCT","FCT health approvals","Approval year","Health",
       "Medical and health sciences. Approved project funding by approval year. Proposer identifies the project, not an allocation to a partner.",pt_link),
   line("RO_PCE","UEFISCDI","Exploratory research","Call ceiling","All fields",
       "PCE call budget in RON. A maximum envelope. No value assumed for grants, payments or previous calls.",ro_info),
   line("SK_VV","APVV","VV medical projects","Call year","Health",
       "Medical science field in published general VV calls. Publication can lag. A call with no rows is unavailable.",sk_link),
   line("SI_ARIS","ARIS · SiRID","ARIS recipient spending","Actual funding","All fields",
       "SiRID-0038. All reported recipient rows, excluding aggregate code 0. Verify against published total. Oncology Institute Ljubljana is a subset.",si_link,si_api),
   line("ES_AES","ISCIII · BDNS","AES health awards","Award date","Health",
       "Annual Strategic Action in Health calls only. Positive grant decisions by fechaConcesion. Exclude subcalls. Pending calls can change the result.",es_info,es_grants,"Rolling year"),
   line("SE_VR","Swecris · VR","Research Council schedule","Scheduled","All fields",
       "Swedish Research Council, fundingAmountSek by project year. Exact duplicates removed. Karolinska subset verified against organisation feed.",swe_info,paste0(swe_api,swe_routes["vr"])),
   line("SE_FORTE","Swecris · Forte","Forte schedule","Scheduled","Health & welfare",
       "Forte health, working life and welfare funding. Project-year amounts after exact deduplication. Scheduled, not paid.",swe_info,paste0(swe_api,swe_routes["forte"]))
  ) |>group_by(country) |>mutate(primary=row_number()==1L,name=unname(eu27[country])) |>ungroup() |>
       select(country,name,series,primary,everything())
  check_unique(h,"series")
  stopif(!setequal(h$country,names(eu27)),"Review national coverage.")
  h
}
agency_codes<-setdiff(names(eu27),c("FR","DE"))
agency_read<-function(code,end,day){
  b<-ag_get(code,day)
  parser<-get(paste0(if(code=="SE")"sw" else tolower(code),"_parse"))
  x<-parser(b,end,day)
  m<-filter(programme_dictionary(),country==code)
  stopif(!nrow(x$data)||any(x$data$country!=code)||!all(x$data$series%in%m$series)||
      !any(x$data$series==m$series[m$primary])||!nrow(x$files)||!nrow(x$audit)||
      any(!str_detect(x$files$sha256,"^[a-f0-9]{64}$"))||
      any(!is.finite(x$data$amount)&!x$data$series%in%c("EE_ETAG","NL_NWO","CY_RIF"))||
      any(x$data$amount<0 & x$data$series!="IE_RI",na.rm=TRUE),
         "Check domestic series and coverage for ",code)
  x
}
agency_bind<-function(l,day,failures=character()){
  stopif(!setequal(c(names(l),names(failures)),agency_codes)||anyDuplicated(c(names(l),names(failures)))>0,
          "Missing country collection status")
  blank<-ag_base("xx","xx","xx","x",0) |>mutate(status="",scope="",event="",programme="",subset=FALSE) |>slice(0)
  out<-list(data=bind_rows(blank,map_dfr(l,"data")),files=bind_rows(
     tibble(country=character(),file=character(),url=character(),rows=integer(),sha256=character()),map_dfr(l,"files")),
     audit=bind_rows(tibble(country=character(),group=character(),published=integer(),screen=integer(),
          excluded=integer(),note=character()),map_dfr(l,"audit")))
  out$status<-tibble(country=agency_codes,checked=day,loaded=agency_codes%in%names(l),
          message=coalesce(unname(failures[agency_codes]),""))
  for(v in l)for(k in setdiff(names(v),c("data","files","audit")))out[[k]]<-v[[k]]
  out
}
agency_pull<-function(end,day,reader=agency_read){
  errors<-character();results<-list()
  for(k in agency_codes){
    message("Domestic release ",k)
    x<-tryCatch(reader(k,end,day),error=function(e){
      # Never save credential values or request headers.
      reason<-if(inherits(e,"httr2_error"))"HTTP request failed. Check publication and credentials." else
         substr(gsub("[\r\n]+"," ",conditionMessage(e)),1,180)
      if(str_detect(tolower(reason),"token|api.?key|authorization|password|bearer"))reason<-"Request failed. Check the local API credential."
      errors[k]<<-reason
      message("No current ",k," programme data. ",reason)
      NULL
    })
    if(!is.null(x))results[[k]]<-x
  }
  agency_bind(results,day,errors)
}

agency_metrics<-function(s,h){
  m<-programme_dictionary()
  p<-s$states$agencies
  cdate<-s$europe$cut
  w<-s$europe$months
  current_year<-ag_year(s$end)
  status<-bind_rows(p$status,tibble(country=c("DE","FR"),checked=s$health$checked,loaded=TRUE,message=""))
  x<-p$data
  rolled<-m$series[m$frequency=="Rolling year"]
  basis<-x |>mutate(bucket=case_when(!series%in%rolled~period,
       period%in%tail(w,12L)~w[48],period%in%w[25:36]~w[36],period%in%w[13:24]~w[24],
       period%in%w[1:12]~w[12],TRUE~NA_character_)) |>filter(!is.na(bucket))
  summary<-function(df)df |>summarise(records=n(),reported=sum(is.finite(amount)),
           value=if(reported)sum(amount,na.rm=TRUE) else NA_real_,
           known_hosts=n_distinct(institution,na.rm=TRUE),
           quarters=if(first(series)=="CY_RIF")n_distinct((as.integer(substr(event,6,7))-1)%/%3) else NA_integer_,
           .groups="drop") |>rename(period=bucket)
  ag<-basis |>group_by(country,series,bucket,currency) |>summary()
  extra<-map_dfr(c("DE","FR"),function(k){
     series_id<-if(k=="FR")"FR_ANR" else "DE_FK"
     g<-nat_frames_for_agency(s,k)
     map_dfr(c(12L,24L,36L,48L),function(i){
       z<-filter(g,month%in%w[(i-11):i])
       tibble(country=k,series=series_id,period=w[i],currency="EUR",records=nrow(z),
              reported=nrow(z),value=sum(z$eur),known_hosts=n_distinct(z$site),quarters=NA_integer_)
     })
  })
  series<-bind_rows(ag,extra) |>arrange(country,series,period) |>
    mutate(yr=as.integer(substr(period,1,4)),
       comment=case_when(is.na(value)~"No reported value",
         yr>current_year~"Later year",
         series=="CY_RIF"&quarters!=4~"Index does not cover all quarters",
         series=="IE_RI"&yr<2025~"Inaugural partial year",
         series%in%c("NL_NWO","PL_NCN","PT_FCT","IE_RI","CY_RIF")&yr>=current_year~"Open calendar year",
         TRUE~""),
       eligible=comment=="",
       preceding=paste0(yr-1L,substring(period,5L)))
  check_unique(series,c("series","period"))
  prev<-series |> filter(eligible) |> transmute(series,currency,preceding=period,prior=value,
                          prior_records=records,prior_reported=reported)
  latest<-series |>filter(eligible) |>group_by(series) |>slice_max(period,n=1,with_ties=FALSE) |>ungroup() |>
     left_join(prev,by=c("series","currency","preceding"),relationship="one-to-one") |>
     mutate(prior_period=if_else(is.na(prior),NA_character_,preceding),yoy=ratio(value,prior),delta=value-prior) |>
     select(-yr,-preceding,-comment,-eligible,-quarters)
  ab<-m |>left_join(latest,by=c("country","series"),relationship="one-to-one") |>
     left_join(status,by="country",relationship="many-to-one") |>
     mutate(caution=case_when(!loaded~"Unavailable this run. See collection log.",
         is.na(value)~"No eligible period in this release.",
         series=="CY_RIF"~"Partial index. Require starts in all four quarters.",
         series=="EL_ORD"|series=="EL_PIP"~"Total on source page differs from the text. Component only.",
         series=="IE_RI"~"2024 excluded. Net of signed adjustments.",
         series=="RO_PCE"~"Call limit only. No awards inferred.",
         series=="SK_VV"~"Latest populated medical call. Check the year.",
         series=="ES_AES"~"Decisions can cluster and arrive late.",
         series=="NL_NWO"~paste(reported,"of",records,"amounts reported."),
         series=="PL_NCN"~"Life sciences include agriculture. Ambiguous references excluded.",
         series%in%c("SE_VR","SE_FORTE")~"Scheduled amounts can be revised.",
         series=="DE_FK"~"All sectors. Large single awards can drive the change.",
         series=="FR_ANR"~"ANR partner shares in matched public units.",
         series%in%c("BG_BAS","CZ_CORE","IT_VQR","DK_BUD","LV_HLTH")~"Budget or allocation. Separate from cash.",
         series%in%c("HR_IP","HU_NKKP","LU_PRE")~"Recent calls can be revised.",
         !is.na(period)&as.integer(substr(period,1,4))<current_year-2~"Historical release. Check year.",
         TRUE~"")) |>
      select(country,name,series,primary,source,label,scope,basis,frequency,period,currency,value,prior_period,
             prior,yoy,delta,records,reported,prior_records,prior_reported,known_hosts,checked,loaded,caution,method,url,endpoint,message)
  named<-basis |>filter(subset%in%TRUE) |>mutate(entity=if_else(country=="SI","Institute of Oncology Ljubljana","Karolinska Institutet")) |>
     group_by(country,series,currency,entity,bucket) |>summary()
  also<-series |>filter(eligible) |>select(series,period,total=value)
  named<-named |>left_join(also,by=c("series","period")) |>
     mutate(share=if_else(total>0,value/total,NA_real_)) |>select(-quarters)
  main<-filter(ab,primary)
  stopif(!setequal(main$country,names(eu27))||nrow(main)!=27L,"Agency country coverage error.")
  z<-main |>filter(country%in%c("DE","FR")) |>left_join(h$grants |>select(country=id,eur,eur_prior),by="country")
  stopif(any(abs(z$value-z$eur)>.01|abs(z$prior-z$eur_prior)>.01),"Health programme mismatch.")
  out<-list(main=main,all=ab,dictionary=m,series=series |>select(-yr,-preceding),named=named,status=status)
  out$institutes<-local_institutes(s,h,out)
  out
}
nat_frames_for_agency<-function(s,k){
  if(k=="DE")s$health$de_grants |>filter(reason=="In scope") |>transmute(month,eur,site=recipient)
  else s$health$fr_grants |>filter(reason=="In scope") |>transmute(month,eur,site=rnsr)
}
