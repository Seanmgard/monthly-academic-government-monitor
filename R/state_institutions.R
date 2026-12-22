# These matches are independent of Horizon Health. They use the same display
# institution but the source key and attribution rule below, never the EC PIC in a
# domestic registry. No fuzzy linkage. Names must match a declared value in full.
local_def<-function(){
  tibble::tribble(
   ~country,~series,~method,~attribution,~local_label,~instrument,~notes,
   "BE","BE_SCI","Name","Direct","Sciensano","R&D subsidy","R&D component of the final subsidy. The detailed article vintage can lag the national total.",
   "CZ","CZ_CORE","ID","Direct","St Anne’s University Hospital","Core allocation","Assigned institutional development funding from the Health Ministry. VOZV, PRI.",
   "DE","DE_DKFZ","Budget","Direct","German Cancer Research Center","Institutional funds","Federal and state institutional support from BMFTR table 1.2.2. Compare the same budget status.",
   "FR","FR_INS","Budget","Direct","Inserm","Operating subsidy","Programme 172 operating support. Enacted LFI only. See the separate budget comparison for the later proposal.",
   "IE","IE_RI","Name","Direct","RCSI","Agency commitments","Research Ireland commitments at this research body by actual start year. Two explicit RCSI name variants.",
   "SI","SI_ARIS","ID","Direct","Institute of Oncology Ljubljana","Recipient funding","Actual funding for organisation 302. The amount is part of the ARIS total.",
   "AT","AT_FWF","Name","Linked","Medical University of Vienna","Lead institution","Full approved funding for health-tagged FWF projects led from the institution. The host may share it.",
   "HR","HR_IP","Name","Linked","Zagreb Medical Research Institute","Project host","Biomedicine and health IP projects. Full project amount in the latest populated institute call.",
   "NL","NL_NWO","Name","Linked","RIVM","Applicant affiliation","Disclosed amount for awards with this exact main applicant affiliation. No partner allocation assumed.",
   "PL","PL_NCN","ID","Linked","Medical University of Gdańsk","Project lead","Full NCN life-science project amounts with a single reported leader UUID and one unambiguous funding amount.",
   "PT","PT_FCT","Name","Linked","Instituto Ricardo Jorge","Project proposer","Full FCT medical and health project amount where the institute is the proponent.",
   "SK","SK_VV","Name","Linked","SAS Biomedical Research Center","Host and departments","Full medical VV projects of the centre and the five explicitly listed departments.",
   "SE","SE_VR","ID","Linked","Karolinska Institutet","Scheduled projects","VR project-year schedule for the organisation filter. Do not interpret this as a payment."
  )
}
local_keys<-function(){
  b<-"Biomedicínske centrum SAV, v. v. i."
  x<-list(BE="Sciensano",CZ="ico:00159816",DE="DKFZ",FR="Inserm_172_SCSP",
     IE=c("RCSI University of Medicine and Health Sciences","RCSI University of Medicine and Health Science (RCSI)"),
     SI="302",AT="Medizinische Universität Wien",HR="Institute for Medical Research and Occupational Health",
     NL="Rijksinstituut voor Volksgezondheid en Milieu",PL="d2d5f7a9-7583-4415-a4b9-516367b9efcb",
     PT="Instituto Nacional de Saúde Dr. Ricardo Jorge (INSARJ)",
     SK=c(b,paste0(b," - ",c("Neurobiologický ústav","Virologický ústav","Ústav experimentálnej endokrinológie",
           "Ústav experimentálnej onkológie","Ústav klinického a translačného výskumu"))),SE="202100-2973")
  tab<-imap_dfr(x,~tibble(country=.y,key=.x)) |>left_join(local_def(),by="country",relationship="many-to-one")
  check_unique(tab,c("country","series","key"));tab
}
local_institutes<-function(s,h,sets){
  g<-s$states$agencies$data;m<-local_def();keys<-local_keys()
  z<-sets$all;f<-filter(h$fr,tag=="Inserm_172_SCSP");d<-filter(h$de,id=="DKFZ")
  dg<-tibble(country="DE",series="DE_DKFZ",period=as.character(d$year),currency="EUR",value=d$total,
      prev=d$prior,prior_period=as.character(d$prior_year),reported=1L,
      basis=if(d$basis=="SOLL")"Budget plan" else "Actual",url=de_site)
  fg<-tibble(country="FR",series="FR_INS",period=as.character(f$lfi_year),currency="EUR",value=f$lfi_eur,
      prev=NA_real_,prior_period=NA_character_,reported=1L,basis="Enacted",url=h$fr_site$url[1])
  a<-map_dfr(which(m$method!="Budget"),function(i){
    q<-m[i,];v<-filter(g,series==q$series)
    hit<-keys$key[keys$country==q$country]
    inc<-if(q$method=="ID")v$institution_id%in%hit else v$institution%in%hit
    w<-filter(v,inc,is.finite(amount))
    if(!nrow(w))return(NULL)
    win<-s$europe$months
    # Austria follows the same rotation as the full FWF series.
    if(q$country=="AT")w$period<-win[ceiling(match(w$period,win)/12)*12]
    u<-filter(sets$series,series==q$series,eligible)
    b<-w |>filter(period%in%u$period) |> group_by(period,currency) |>
        summarise(value=sum(amount),reported=n(),.groups="drop") |>arrange(desc(period))
    if(!nrow(b))return(NULL)
    row<-b[1,]
    prior<-paste0(as.integer(substr(row$period,1,4))-1L,substring(row$period,5))
    p<-filter(b,period==prior,currency==row$currency)
    src<-filter(z,series==q$series)
    tibble(country=q$country,series=q$series,period=row$period,currency=row$currency,
       value=row$value,prev=if(nrow(p))p$value[1] else NA_real_,
       prior_period=if(nrow(p))p$period[1] else NA_character_,reported=row$reported,
       basis=src$basis,url=src$url)
  })
  view<-state_order |>left_join(s$states$roster |>select(country,institution,organisationID),by="country",
                   relationship="one-to-one") |>left_join(m,by="country",relationship="one-to-one") |>
      left_join(bind_rows(a,dg,fg),by=c("country","series"),relationship="one-to-one") |>
      left_join(z |>select(country,series,programme_period=period),by=c("country","series"),relationship="one-to-one") |>
      mutate(yoy=ratio(value,prev),older=if_else(!is.na(programme_period)&!is.na(period),period<programme_period,FALSE),
        status=case_when(is.na(series)~"No fixed domestic match",
          is.na(value)~"No eligible record",older~"Earlier match",TRUE~"Matched"),
        url=coalesce(url,sets$main$url[match(country,sets$main$country)]),
        notes=coalesce(notes,"The selected domestic programme has no verified match for this institution. Its link opens the national series."))
  stopif(nrow(view)!=27L||any(view$value<0,na.rm=TRUE),"Check institutional matches.")
  view
}
