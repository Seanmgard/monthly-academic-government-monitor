# Additional official programme screens. Each has an explicit national scope and unit.
# Public read-only token endpoints are documented by each publisher. No token is saved.
fwf_info<-"https://www.fwf.ac.at/en/discover/open-api"
fwf_api<-"https://openapi.fwf.ac.at/indexes/projects/documents"
fwf_key<-"https://openapi.fwf.ac.at/fwfkey"
fwf_fields<-paste(c("id","_date.approvaldate","_date.startdate","_long.approvedamount","_str.grantdoi","_str.url",
    "_list.researchareas.en","_list.researchinstitutes","_str.status.en","_str.program.en",
    "_str.principalinvestigator.researchinstitute.name","_str.principalinvestigator.researchinstitute.ror"),collapse=",")
swe_info<-"https://www.vr.se/english/swecris/swecris-api.html"
swe_api<-"https://swecris-api.vr.se/v1/"
swe_routes<-c(ki="organisations/202100-2973",vr="fundings/funders/202100-5208",forte="fundings/funders/202100-5240",
     ki_vr="fundings/funders/202100-5208/organisations/202100-2973",ki_forte="fundings/funders/202100-5240/organisations/202100-2973")
api_open_read<-function(url,k,query=list()) {
  r<-request(url) |>req_user_agent("AcademicGovernmentMonitor/5.0 (public research reporting)") |>
    req_timeout(260) |>req_retry(max_tries=3)
  if(length(query))r<-do.call(req_url_query,c(list(r),query))
  pause_host(sub("^https?://([^/]+).*","\\1",url),1)
  req_auth_bearer_token(r,k) |>req_perform() |>resp_body_raw()
}
sw_open<-function(){
  k<-Sys.getenv("SWECRIS_TOKEN","")
  if(!nzchar(k)) {
    z<-rawToChar(get_bytes(swe_info))
    k<-unique(unlist(str_extract_all(z,"VRSwecrisAPI[0-9]+-[0-9]+")))
    stopif(length(k)!=1L,"Swecris test token changed. Set SWECRIS_TOKEN to a registered read token.")
  }
  k
}
fwf_raw<-function(asof){
  key<-trimws(rawToChar(get_bytes(fwf_key)))
  stopif(nchar(key)<10L||nchar(key)>500L||str_detect(key,"[<>]"),"See FWF Open API for read access.")
  chunks<-list();offset<-0L
  repeat{
    message("FWF project index at offset ",offset)
    b<-api_open_read(fwf_api,key,list(limit=1000L,offset=offset,fields=fwf_fields))
    j<-decode(b,FALSE)
    if(offset==0L)total<-j$total
    stopif(j$total!=total||j$offset!=offset||!length(j$results)||j$limit!=1000L,
        "The FWF index changed during collection. Retry the complete pull.")
    chunks[[length(chunks)+1L]]<-b
    offset<-offset+length(j$results)
    if(offset>=total)break
  }
  stopif(offset!=total,"FWF page count disagrees with the public API")
  chunks
}
sw_raw<-function(asof){
  k<-NULL
  imap(swe_routes,function(route,nm){
    message("Swecris ",nm)
    fetch_sw<-function(){if(is.null(k))k<<-sw_open();api_open_read(paste0(swe_api,route),k)}
    cache_eval(paste0("states/",asof,"/sw_",nm),fetch_sw)
  })
}

# National sources are cached by vintage. Export only non-personal fields needed for the analysis.
cz_endpoint<-"https://backup.isvavai.cz/dokumenty/opendata/"
cz_info<-"https://www.isvavai.cz/opendata"
cz_routes<-c(czb="CEA-prijemce.csv",czp="CEP-projekty.csv",czo="CEP-ucastnici.csv")
es_root<-"https://www.infosubvenciones.es/bdnstrans/api/"
es_info<-"https://www.infosubvenciones.es/bdnstrans/GE/es/concesiones"
es_calls<-paste0(es_root,"convocatorias/busqueda?page=0&pageSize=200&descripcion=ACCI%C3%93N%20ESTRAT%C3%89GICA%20EN%20SALUD")
es_grants<-paste0(es_root,"concesiones/busqueda")
hr_link<-"https://epp.hrzz.hr/sifarnici/?export=xml"
hr_info<-"https://hrzz.hr/en/funding/project-database/"
ie_link<-"https://data.gov.ie/api/3/action/package_show?id=research-ireland-grant-commitments"
ie_info<-"https://data.gov.ie/dataset/research-ireland-grant-commitments"
fi_link<-"https://api.vipunen.fi/api/resources/yo_talous2/data?limit=1000000"
fi_info<-"https://vipunen.fi/en-gb/"
nl_link<-"https://nwopen-api.nwo.nl/NWOpen-API/api/Projects"
nl_info<-"https://doi.org/10.5281/zenodo.14918287"
sk_link<-"https://www.apvv.sk/databaza-financovanych-projektov.html"
agn_fetch<-function(asof,nm,url){
  key<-paste0("states/",asof,"/ag_",nm,"_",substr(hsh_raw(charToRaw(url)),1,9))
  fetch(key,url,spacing=.85)
}
ie_raw<-function(asof) {
  meta<-agn_fetch(asof,"IE_meta",ie_link)
  x<-decode(meta,FALSE)$result
  r<-keep(x$resources,~endsWith(tolower(.x$url),".csv"))
  stopif(length(r)!=1L||!grepl("^https://(media[.]|www[.])?researchireland[.]ie/",r[[1]]$url)||
     substr(x$metadata_modified,1,10)>asof,"Check Research Ireland resource and date.")
  list(metadata=meta,awards=agn_fetch(asof,"IE",r[[1]]$url),url=r[[1]]$url)
}
nl_raw<-function(asof){
  yr<-as.integer(substr(asof,1,4))
  map(setNames((yr-3L):yr,(yr-3L):yr),function(y) {
    page<-function(i){
      url<-sprintf("%s?reporting_year=%d&per_page=250&page=%d",nl_link,y,i)
      agn_fetch(asof,paste0("NL_",y,"_",i),url)
    }
    b<-page(1L);m<-decode(b,FALSE)$meta
    stopif(is.null(m$count)||is.null(m$pages)||m$pages>75,"NWO API pagination has changed")
    if(m$pages<2)return(list(b))
    c(list(b),map(2:m$pages,page))
  })
}
es_roster<-function(b){
  z<-decode(b)
  stopif(is.null(z$content)||nrow(z$content)!=z$totalElements||z$totalPages!=1,"Check Spanish AES call count")
  ids<-z$content |>filter(codigoInvente=="INV00003703") |>
     mutate(call=as.character(numeroConvocatoria),published=fechaRecepcion,description=descripcion,
         year=as.integer(str_match(str_to_lower(descripcion),"(?:correspondiente al año |acción estratégica en salud )(20[0-9]{2})")[,2])) |>
     filter(year>=2022,grepl("subvenciones de la acción estratégica en salud",str_to_lower(description),fixed=TRUE)) |>
     select(call,published,year,description) |>arrange(year)
  check_unique(ids,"year");check_unique(ids,"call")
  stopif(!all(c("609489","682488","734336","801915","876727")%in%ids$call),"Review ISCIII annual AES call IDs")
  ids
}
es_raw<-function(asof) {
  b<-agn_fetch(asof,"ES_calls",es_calls)
  calls<-es_roster(b)
  bodies<-map(setNames(calls$call,calls$call),function(k){
    page<-function(i){
      url<-sprintf("%s?numeroConvocatoria=%s&page=%d&pageSize=500",es_grants,k,i)
      agn_fetch(asof,paste0("ES_",k,"_",i),url)
    }
    first<-page(0L);x<-decode(first,FALSE)
    stopif(is.null(x$totalElements)||is.null(x$totalPages)||x$totalPages>120,"Check Spanish concessions API for call ",k)
    if(x$totalPages<2L)return(list(first))
    c(list(first),map(seq_len(x$totalPages-1),page))
  })
  list(meta=b,bodies=bodies)
}
sk_find<-function(page){
  h<-read_html(page,encoding="UTF-8")
  opts<-xml_find_all(h,"//select[@name='project_calls[]']//option")
  med<-xml_text(xml_find_first(h,"//select[@name='science']/option[@value='3061']"))
  stopif(is.na(med)||med!="Lekárske vedy","Check the medical field in APVV")
  tibble(call=str_squish(xml_text(opts)),id=xml_attr(opts,"value")) |>
       filter(str_detect(call,"^VV [0-9]{4}$")) |>mutate(year=as.integer(substr(call,4,7))) |>arrange(desc(year)) |>slice_head(n=5)
}
sk_pages<-function(b) {
  h<-read_html(b,encoding="UTF-8")
  links<-xml_attr(xml_find_all(h,"//a[contains(@href,'select_index=')]"),"href")
  max(c(0L,as.integer(str_match(links,"select_index=(\\d+)")[,2])),na.rm=TRUE)
}
sk_raw<-function(asof) {
  b<-agn_fetch(asof,"SK_meta",sk_link)
  calls<-sk_find(b)
  stopif(nrow(calls)!=5,"Check APVV calls")
  bodies<-map(setNames(calls$id,calls$call),function(k){
    page<-function(i){
       url<-paste0(sk_link,"?select_index=",i,"&project_calls%5B0%5D=",k,"&science=3061&order_by=project_number-ASC")
       agn_fetch(asof,paste0("SK_",k,"_",i),url)
    }
    first<-page(0L);n<-sk_pages(first)
    stopif(n>25,"Check APVV pagination.")
    if(!n)return(list(first))
    c(list(first),map(seq_len(n),page))
  })
  list(meta=b,bodies=bodies)
}
ag_get<-function(code,asof) {
  switch(code,
     AT=cache_eval(paste0("states/",asof,"/Austria"),function()fwf_raw(asof)),
     SE=sw_raw(asof),
     CZ=imap(cz_routes,~agn_fetch(asof,.y,paste0(cz_endpoint,.x))),
     ES=es_raw(asof),HR=agn_fetch(asof,"HR",hr_link),IE=ie_raw(asof),
     BE=be_raw(asof),BG=bg_raw(asof),LT=lt_raw(asof),MT=mt_raw(asof),LU=lu_raw(asof),
     EL=agn_fetch(asof,"EL",gr_info),RO=agn_fetch(asof,"RO",ro_info),
     HU=hu_raw(asof),IT=it_raw(asof),LV=lv_raw(asof),
     DK=list(external=agn_fetch(asof,"DK_ext",dk_off),capital=agn_fetch(asof,"DK_cap",dk_cap),budget=agn_fetch(asof,"DK_budget",dk_budget)),
     SI=si_download(asof),EE=ee_raw(asof),PT=pt_raw(asof),CY=cy_raw(asof),PL=pl_grab(asof),
     FI=agn_fetch(asof,"FI",fi_link),NL=nl_raw(asof),SK=sk_raw(asof),
     stop("Unknown country ",code))
}
