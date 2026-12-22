# Separate ledgers, with local-currency award values in units. These measures overlap.
ag_num<-function(x,description) {
  v<-num_strict(x,description)
  stopif(any(!is.finite(v)),description," has an undisclosed amount.")
  v
}
ag_base<-function(cn,tag,ref,period,amount,org=NA_character_,org_id=NA_character_,link=NA_character_){
  tibble(country=cn,series=tag,reference=as.character(ref),period=as.character(period),amount=as.numeric(amount),
    currency=switch(cn,SE="SEK",CZ="CZK",PL="PLN",DK="DKK","EUR"),institution=org,institution_id=as.character(org_id),url=link)
}
ag_file<-function(country,code,url,b,n) {
  tibble(country,file=code,url,rows=n,sha256=hsh_raw(b))
}
ag_read<-function(b,keep,locale=readr::locale(encoding="UTF-8")){
  p<-do.call(cols_only,setNames(rep(list(col_character()),length(keep)),keep))
  x<-read_csv(b,col_types=p,na="",trim_ws=TRUE,num_threads=1,progress=FALSE,
     show_col_types=FALSE,name_repair="check_unique",locale=locale)
  require_cols(x,keep)
  stopif(nrow(problems(x))>0,"Review agency CSV encoding and layout")
  x
}
ag_window<-function(y)months_to(europe_end(y),48L)
ag_year<-function(asof)as.integer(substr(asof,1,4))
at_parse<-function(b,end,day){
  docs<-map(b,decode)
  files<-imap_dfr(b,~ag_file("AT",paste0("FWF_",.y),paste0(fwf_api,"?limit=1000&offset=",1000L*(.y-1),"&fields=",fwf_fields),
       .x,nrow(docs[[.y]]$results)))
  a<-map_dfr(docs,function(j)j$results |>transmute(id=id,doi=.data[["_str.grantdoi"]],approved=.data[["_date.approvaldate"]],
      status=.data[["_str.status.en"]],funding=as.numeric(.data[["_long.approvedamount"]]),
      areas=map_chr(.data[["_list.researchareas.en"]],join_txt),
      health=map_lgl(.data[["_list.researchareas.en"]],~"Human Medicine, Health Sciences"%in%.x),
      host=.data[["_str.principalinvestigator.researchinstitute.name"]],programme=.data[["_str.program.en"]],url=.data[["_str.url"]]))
  check_unique(a,"id")
  stopif(nrow(a)!=docs[[1]]$total||any(map_dbl(docs,"total")!=nrow(a))||max(ym(a$approved),na.rm=TRUE)<europe_end(end),
     "FWF release issue or coverage break")
  x<-a |>filter(ym(approved)%in%ag_window(end),health)
  check_unique(x,"doi")
  stopif(any(!x$status%in%c("Ended","Ongoing","Pending","Withdrawn")),"Review FWF project statuses")
  x<-x |>filter(status!="Withdrawn")
  g<-ag_base("AT","AT_FWF",x$doi,ym(x$approved),ag_num(x$funding,"FWF"),x$host,link=x$url) |>
    mutate(event=x$approved,scope=x$areas,programme=x$programme,status=x$status)
  list(data=g,files=files,audit=tibble(country="AT",group="FWF health approvals",published=nrow(a),
     screen=nrow(g),excluded=sum(a$health&a$status=="Withdrawn"&ym(a$approved)%in%ag_window(end)),
     note="Full project amounts for the health tag. Exclusions count withdrawn awards within the tag and window."))
}
sw_parse<-function(b,end,day){
  ki<-decode(b$ki)
  stopif(ki$organisationId[1]!="202100-2973"||ki$organisationNameEn[1]!="Karolinska Institutet",
    "Check Karolinska organisation identity")
  files<-ag_file("SE","KI_lookup",paste0(swe_api,swe_routes[1]),b$ki,1L)
  ids<-c(vr="202100-5208",forte="202100-5240")
  yrs<-as.character(seq(ag_year(end)-4L,ag_year(end)))
  src<-imap(b[-1],function(bytes,nm){
    iso<-ids[sub("ki_","",nm)]
    x<-decode(bytes)
    require_cols(x,c("fundingOrganisationId","fundingAmountSek","fundingStartDate","fundingEndDate","projectId"))
    stopif(!all(x$fundingOrganisationId==iso),"Unexpected Swecris funder")
    distinct_x<-x |>distinct() |>transmute(funder=fundingOrganisationId,id=projectId,
       year=substr(fundingStartDate,1,4),first=as.character(fundingStartDate),last=as.character(fundingEndDate),
       sek=as.numeric(fundingAmountSek)) |>filter(year%in%yrs)
    check_unique(distinct_x,c("id","year"))
    stopif(!setequal(yrs,distinct_x$year)||anyNA(distinct_x$sek),"Swecris lacks a schedule year")
    list(table=distinct_x,file=ag_file("SE",nm,paste0(swe_api,swe_routes[nm]),bytes,nrow(x)),
      audit=tibble(country="SE",group=nm,published=nrow(x),screen=nrow(distinct_x),excluded=sum(duplicated(x)),
        note="Exclusions are exact duplicates across the full response. Screen uses project-year rows in the five-year window."))
  })
  d<-map_dfr(names(ids),function(k) {
    total<-src[[k]]$table
    subi<-src[[paste0("ki_",k)]]$table
    stopif(nrow(anti_join(subi,total,by=names(total)))!=0,"Swecris KI record unmatched to council-year amount")
    own<-paste(total$id,total$year)%in%paste(subi$id,subi$year)
    ag_base("SE",paste0("SE_",toupper(k)),total$id,total$year,total$sek,
       ifelse(own,"Karolinska Institutet",NA_character_),ifelse(own,"202100-2973",NA_character_)) |>
        mutate(event=total$first,status="Scheduled funding",programme=k,subset=own)
  })
  list(data=d,files=bind_rows(files,map_dfr(src,"file")),audit=map_dfr(src,"audit"))
}
cz_parse<-function(b,end,day) {
  a<-ag_read(b$czb,c("poskytovatel","druh_podpory_kod","rok","stav_podpory","identifikacni_kod_prijemce",
       "nazev_prijemce_v_puvodnim_jazyce","kod_statu_sidla_prijemce","vyse_podpory"))
  p<-ag_read(b$czp,c("kod_projektu","poskytovatel","datum_zahajeni","statni_podpora_na_dobu_reseni","odkaz_na_isvavai.cz",
      "hlavni_vedni_obor_oecd","posledni_stav_projektu","nazev_organizace","ico"))
  u<-ag_read(b$czo,c("poradi","kod_projektu","poskytovatel","ucastnik","ico","nazev_ucastnika","zeme_sidla",
     "statni_podpora_pro_ucastnika_na_dobu_reseni","ROR"))
  status<-a |>filter(poskytovatel=="MZ0",druh_podpory_kod=="VOZV",as.integer(rok)>=ag_year(end)-5L,
                      as.integer(rok)<=ag_year(end),stav_podpory%in%c("PRI","CER-1"))
  check_unique(status,c("identifikacni_kod_prijemce","rok","stav_podpory"))
  stopif(any(status$kod_statu_sidla_prijemce!="CZ"),"Review health ministry recipient countries.")
  d<-ag_base("CZ",if_else(status$stav_podpory=="PRI","CZ_CORE","CZ_USED"),status$identifikacni_kod_prijemce,
       status$rok,ag_num(status$vyse_podpory,"CEA"),status$nazev_prijemce_v_puvodnim_jazyce,
       status$identifikacni_kod_prijemce) |>mutate(status=status$stav_podpory,programme="VOZV")
  starts<-p |>filter(ym(datum_zahajeni)%in%ag_window(end),poskytovatel=="MZ0")
  check_unique(starts,"kod_projektu")
  g<-ag_base("CZ","CZ_MZ",starts$kod_projektu,ym(starts$datum_zahajeni),
       ag_num(starts$statni_podpora_na_dobu_reseni,"CEP"),starts$nazev_organizace,starts$ico,starts[["odkaz_na_isvavai.cz"]]) |>
       mutate(event=starts$datum_zahajeni,scope=starts$hlavni_vedni_obor_oecd,status=starts$posledni_stav_projektu)
  shares<-u |>filter(kod_projektu%in%g$reference) |>
       transmute(row=poradi,reference=kod_projektu,country=zeme_sidla,recipient=ucastnik,ico,institution=nazev_ucastnika,
           amount=ag_num(statni_podpora_pro_ucastnika_na_dobu_reseni,"CEP recipient"),ror=ROR)
  check_unique(shares,"row")
  control<-shares |>group_by(reference) |>summarise(check=sum(amount),.groups="drop")
  stopif(!setequal(control$reference,g$reference)||any(abs(control$check[match(g$reference,control$reference)]-g$amount)>.015),
        "Czech participant shares do not tie to approved project totals.")
  check<-tibble(country="CZ",group=c("CEA PRI and CER-1","CEP MZ0 projects","CEP participants"),published=c(nrow(a),nrow(p),nrow(u)),
     screen=c(nrow(status),nrow(g),nrow(shares)),excluded=NA_integer_,
     note=c("Development support by institute and status.","State support over the life of each project.",
       "All shares, including non-Czech partners. Never added back to projects."))
  ff<-imap_dfr(c(czb=1,czp=2,czo=3),~ag_file("CZ",.y,paste0(cz_endpoint,cz_routes[.y]),b[[.y]],check$published[.x]))
  list(data=bind_rows(d,g),files=ff,audit=check,cz_shares=shares)
}
hr_parse<-function(b,end,day) {
  r<-xml_find_all(read_xml(b,options=c("NONET","NOBLANKS")),"/projects/project")
  get<-function(tag)str_squish(xml_text(xml_find_first(r,paste0("./",tag))))
  d<-tibble(id=get("id"),code=get("code"),instrument=get("proposal_type"),call=get("proposal_call"),
       field=get("scie_area_en"),host=get("institution_en"),reported=get("financ_value"),
       dates=get("duration"),status=get("status"))
  # The research projects (IP) instrument is present across calls. Installation projects (UIP)
  # and fellowship programmes follow different schedules and are outside this screen.
  s<-d |>filter(instrument=="IP",grepl("Biomedicine and health sciences",field,fixed=TRUE),
       as.integer(substr(call,1L,4L))>=ag_year(end)-6L,as.integer(substr(call,1L,4L))<=ag_year(end)) |>distinct()
  check_unique(s,"id");check_unique(s,"code")
  stopif(any(!str_detect(s$reported,"^[0-9.]+,[0-9]{2} eur$")),"Review Croatian IP amounts and currency.")
  x<-ag_num(str_replace(str_remove_all(str_remove(s$reported," eur$"),fixed(".")),fixed(","),"."),"HRZZ")
  g<-ag_base("HR","HR_IP",s$code,substr(s$call,1,4),x,s$host) |>mutate(scope=s$field,programme=s$call,
       event=s$dates,status=s$status)
  list(data=g,files=ag_file("HR","HRZZ",hr_link,b,nrow(d)),
    audit=tibble(country="HR",group="HRZZ IP",published=nrow(d),screen=nrow(g),excluded=NA_integer_,
       note="IP research projects tagged biomedicine and health. All current statuses. Compare recorded call cohorts."))
}
ie_parse<-function(b,end,day){
  keep<-c("Project ID","Programme Name","Research Body","Funder Name","Actual Start Date","Award Amount")
  x<-ag_read(b$awards,keep,readr::locale(encoding="windows-1252"))
  dt<-as.Date(x[["Actual Start Date"]],"%m/%d/%Y")
  check_unique(x,"Project ID")
  stopif(anyNA(dt)||!all(x[["Funder Name"]]=="Research Ireland")||!all(grepl("€",x[["Award Amount"]],fixed=TRUE)),
    "Verify Research Ireland award amount and date format.")
  v<-ag_num(str_remove_all(x[["Award Amount"]],"[€,[:space:]]"),"Research Ireland")
  g<-ag_base("IE","IE_RI",x[["Project ID"]],substr(dt,1,4),v,x[["Research Body"]]) |>
       mutate(programme=x[["Programme Name"]],event=as.character(dt)) |>filter(period<substr(end,1,4))
  list(data=g,files=bind_rows(ag_file("IE","CKAN",ie_link,b$metadata,1L),
       ag_file("IE","Research Ireland",b$url,b$awards,nrow(x))),
    audit=tibble(country="IE",group="Research Ireland",published=nrow(x),screen=nrow(g),excluded=nrow(x)-nrow(g),
      note="Only completed start years. Inaugural 2024 cohort is partial and never used for growth."))
}
fi_parse<-function(b,end,day) {
  # The official plan of accounts is in Finnish even in fields suffixed En.
  x<-decode(b)
  stopif(nrow(x)>=1e6||any(x$tietojoukkoPaivitettyPvm>day,na.rm=TRUE),"Check Vipunen row limit and publication date.")
  a<-x |>filter(konserni=="Ei",kooditAineisto=="L",tiliTaso0Fi=="Tuloslaskelma",
        tiliTaso5Fi=="Suomen Akatemia avustustuotot",statisticalYear<ag_year(end))
  check_unique(a,c("statisticalYear","kooditYliopisto"))
  g<-ag_base("FI","FI_RCF",a$kooditYliopisto,a$statisticalYear,ag_num(a$arvo,"Vipunen"),
      a$university,a$kooditYliopisto) |>mutate(scope=a$tiliTaso5Fi,status=a$tietojoukkoPaivitettyPvm)
  list(data=g,files=ag_file("FI","Vipunen",fi_link,b,nrow(x)),
       audit=tibble(country="FI",group="Academy income",published=nrow(x),screen=nrow(g),excluded=NA_integer_,
       note="Final standalone accounts. Research Council of Finland income at universities, all disciplines."))
}
nl_parse<-function(b,end,day) {
  all<-imap(b,function(chunk,yr){
    docs<-map(chunk,decode)
    m<-map_dfr(docs,function(q)as_tibble(q$meta[c("count","per_page","pages","page","date")]))
    stopif(!identical(as.integer(m$page),seq_along(docs))||length(unique(m$count))!=1L||
      any(substr(m$date,1,10)>day)||any(m$pages!=max(1,nrow(m))),"Check NWO pages and dates")
    files<-imap_dfr(chunk,~ag_file("NL",paste0("NWO_",yr,"_",.y),
           sprintf("%s?reporting_year=%s&per_page=250&page=%d",nl_link,yr,.y),.x,length(docs[[.y]]$projects$project_id)))
    z<-map_dfr(docs,function(q){
       if(!length(q$projects))return(tibble())
       p<-q$projects
       host<-map_chr(p$project_members,function(a){
          if(!is.data.frame(a))return(NA_character_)
          u<-unique(clean(a$organisation[a$role=="Main Applicant"]))
          if(length(u)==1&&nzchar(u))u else NA_character_
       })
       ag_base("NL","NL_NWO",p$project_id,p$reporting_year,p$award_amount,host,link=na_if(p$grant_id,"")) |>
         mutate(event=substr(p$start_date,1,10),programme=p$funding_scheme,scope=p$department)
    })
    stopif(nrow(z)!=m$count[1]||(nrow(z)>0&&any(z$period!=yr)),"NWO project count or reporting year mismatch.")
    list(data=z,files=files)
  })
  d<-map_dfr(all,"data")
  check_unique(d,"reference")
  stopif(any(d$amount<=0,na.rm=TRUE),"Unexpected nonpositive NWO amount")
  audit<-d |>group_by(period) |>summarise(country="NL",group=paste("NWO",first(period)),published=n(),
       screen=sum(is.finite(amount)),excluded=sum(is.na(amount)),
       note="Unreported values excluded. Reporting year only. Host is the main applicant affiliation, not a share.",.groups="drop") |>select(-period)
  list(data=d,files=map_dfr(all,"files"),audit=audit)
}
es_parse<-function(b,end,day) {
  calls<-es_roster(b$meta)
  res<-imap(b$bodies,function(pages,k){
    meta<-map(pages,decode)
    file<-imap_dfr(pages,~ag_file("ES",paste0("BDNS_",k,"_",.y),
          sprintf("%s?numeroConvocatoria=%s&page=%d&pageSize=500",es_grants,k,.y-1L),.x,meta[[.y]]$numberOfElements))
    n<-unique(map_int(meta,"totalElements"))
    stopif(length(n)!=1L||!identical(map_int(meta,"number"),seq_along(pages)-1L)||
      any(map_int(meta,"totalPages")!=if(n)length(meta) else 0)||n!=sum(file$rows),"Review BDNS pagination for ",k)
    if(!n)return(list(file=file,n=n))
    a<-map_dfr(meta,"content")
    stopif(nrow(a)!=n||any(a$numeroConvocatoria!=k|a$codigoInvente!="INV00003703"|a$fechaConcesion>day)||
          any(!startsWith(a$instrumento,"SUBVENCIÓN")),"AES call, instrument or issuer changed")
    id<-str_extract(a$beneficiario,"^[ABCDEFGHJNPQRSUVW][A-Z0-9]{8}(?= )")
    name<-if_else(!is.na(id),str_squish(sub("^[^ ]+ +[- ]*","",a$beneficiario)),NA_character_)
    z<-ag_base("ES","ES_AES",a$codConcesion,ym(a$fechaConcesion),ag_num(a$importe,"AES"),name,id,
           paste0("https://www.infosubvenciones.es/bdnstrans/GE/es/convocatoria/",k)) |>
       mutate(programme=k,event=a$fechaConcesion,status=a$fechaAlta,scope="AES annual grant call")
    list(file=file,data=z,n=n)
  })
  d<-map_dfr(res,"data");check_unique(d,"reference")
  calls$decisions<-unname(map_int(res,"n"))
  calls$through_cut<-vapply(calls$call,function(k)sum(d$programme==k&d$period%in%ag_window(end)),integer(1))
  stopif(max(calls$year)<ag_year(end)||any(calls$decisions==0&calls$year<ag_year(end)-1L),"Review annual AES call coverage")
  list(data=filter(d,period%in%ag_window(end)),files=bind_rows(ag_file("ES","AES_calls",es_calls,b$meta,decode(b$meta)$totalElements),
       map_dfr(res,"file")),es_calls=calls,
    audit=tibble(country="ES",group=paste("AES",calls$year),published=calls$decisions,screen=calls$through_cut,
       excluded=calls$decisions-calls$through_cut,note="ISCIII annual AES calls only. No decisions means pending or unreported."))
}
sk_parse<-function(b,end,day){
  calls<-sk_find(b$meta)
  res<-imap(b$bodies,function(pages,k){
    id<-calls$id[calls$call==k]
    z<-imap(pages,function(b,j) {
      h<-read_html(b,encoding="UTF-8")
      t<-xml_find_all(h,"//tr[count(td)=7]")
      url<-paste0(sk_link,"?select_index=",j-1L,"&project_calls%5B0%5D=",id,"&science=3061&order_by=project_number-ASC")
      file<-ag_file("SK",paste0("APVV_",id,"_",j),url,b,length(t))
      stopif(sk_pages(b)>=length(pages),"APVV has more pages than expected")
      if(!length(t)){
        stopif(!grepl("neboli nájdené žiadne financované projekty",xml_text(h),fixed=TRUE)||length(pages)!=1L,
              "Slovak project page missing or changed")
        return(list(file=file))
      }
      get<-function(i)str_squish(xml_text(xml_find_first(t,paste0("./td[",i,"]"))))
      stopif(!all(get(5)==k & get(6)=="Lekárske vedy")||!all(str_detect(get(1),"^APVV-")),
             "APVV call or field filter changed")
      g<-ag_base("SK","SK_VV",get(1),substr(get(5),4,7),ag_num(str_remove_all(get(4),"[[:space:]]"),"APVV"),
            get(3),link=url) |>mutate(scope=get(6),programme=get(5))
      list(file=file,data=g)
    })
    list(data=map_dfr(z,"data"),file=map_dfr(z,"file"))
  })
  d<-map_dfr(res,"data");check_unique(d,"reference")
  counts<-unname(map_int(res,~nrow(.x$data)))
  list(data=d,files=bind_rows(ag_file("SK","APVV_calls",sk_link,b$meta,nrow(calls)),map_dfr(res,"file")),
    audit=tibble(country="SK",group=calls$call,published=counts,screen=counts,excluded=0L,
       note=if_else(counts==0,"No published rows in this call. Never reported as zero funding.",
           "APVV medical science field. VV general call year. Release can lag the award.")))
}
