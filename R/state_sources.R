# Pan-EU sources. One government funding observation belongs to one performer sector.
# Missing, suppressed and observed zero are distinct. Retain source flags in the long export.
stat_query<-c(
  rd_e_gerdfund="rd_e_gerdfund?unit=MIO_EUR&sinceTimePeriod=2016&lang=en",
  rd_e_gerdsc="rd_e_gerdsc?unit=MIO_EUR&sectperf=GOV&sectperf=HES&ford=FORD3&ford=FORD1&sinceTimePeriod=2016&lang=en",
  rd_e_gerdcost="rd_e_gerdcost?lang=en&unit=MIO_EUR&sinceTimePeriod=2016",
  rd_e_gerdins="rd_e_gerdins?lang=en&unit=MIO_EUR",
  gba_fundmod="gba_fundmod?lang=en&unit=MIO_EUR&sinceTimePeriod=2016",
  gov_10a_exp="gov_10a_exp?lang=en&unit=MIO_EUR&sector=S13&cofog99=GF0705&sinceTimePeriod=2016&na_item=TE&na_item=P51G&na_item=P2")
stat_root<-"https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"
stat_link<-function(k)paste0("https://ec.europa.eu/eurostat/databrowser/view/",k,"/default/table?lang=en")
coh_id<-"3git-md5z"
coh_site<-paste0("https://cohesiondata.ec.europa.eu/d/",coh_id)
coh_root<-paste0("https://cohesiondata.ec.europa.eu/resource/",coh_id,".csv")
coh_meta<-"https://cohesiondata.ec.europa.eu/api/views/3git-md5z.json"
coh_cost<-"total_eligiblecost_of_selectedoperations"
coh_spent<-"totalspendeligibleexpenditure_declared"
coh_where<-"category_code in ('004','008','012') AND fund in ('ERDF','JTF') AND dimension_type='Intervention Field'"
coh_select<-"ms,cci,programme_short_title,fund,category_region_name,tod_cycle,tod_reference_version,tod_status_short_name,priority_code,spec_obj_code,category_code,category_short_title,eu_amount,total_amount,total_eligiblecost_of_selectedoperations,totalspendeligibleexpenditure_declared,is_latest_tod_cycle"
coh_order<-"tod_cycle,ms,category_code,cci,priority_code,spec_obj_code,category_region_name,fund"
coh_group<-"tod_cycle,ms,category_code"
coh_control<-paste0(coh_group,",count(*),sum(total_amount),sum(",coh_cost,"),sum(",coh_spent,")")
coh_query<-function(audit=FALSE){
  x<-if(audit)list("$where"=coh_where,"$select"=coh_control,"$group"=coh_group,"$limit"="10000") else
      list("$select"=coh_select,"$where"=coh_where,"$limit"="10000","$order"=coh_order)
  paste0(coh_root,"?",paste0(names(x),"=",vapply(x,curl::curl_escape,character(1)),collapse="&"))
}
state_bins<-list(rd_e_gerdfund=c("sectperf","sectfund"),rd_e_gerdsc=c("ford","sectperf"),
   rd_e_gerdcost=c("expend","sectperf"),rd_e_gerdins="sectperf",gba_fundmod="fund",
   gov_10a_exp=c("sector","cofog99","na_item"))
state_parse<-function(k,b,asof) {
  x<-decode(b,FALSE)
  axes<-unlist(x$id);size<-as.integer(unlist(x$size))
  stopif(!setequal(axes,c("freq","unit","time","geo",state_bins[[k]]))||length(size)!=length(axes)||
     !identical(x$source,"ESTAT")||tolower(x$extension$id)!=k||substr(x$updated,1,10)>asof,"Check dimensions or release date for ",k)
  # Include status-only cells. Eurostat delivers sparse JSON-stat in row-major order.
  vals<-unlist(x$value,use.names=TRUE);st<-unlist(x$status,use.names=TRUE)
  ix<-union(names(vals),names(st));pos<-as.numeric(ix)
  stopif(!length(vals)||anyDuplicated(names(vals))>0||length(pos)<length(vals)||anyNA(pos)||any(pos<0|pos>=prod(size)),
         "Expected sparse JSON-stat values in ",k)
  dimx<-setNames(vector("list",length(axes)),axes)
  for(j in rev(seq_along(axes))) {
    ind<-unlist(x$dimension[[axes[j]]]$category$index)
    stopif(length(ind)!=size[j]||!setequal(as.integer(ind),seq_len(size[j])-1L),"Invalid index for ",k)
    dimx[[j]]<-names(ind)[match(pos%%size[j],ind)]
    pos<-pos%/%size[j]
  }
  flags<-if(length(st))unname(st[ix]) else rep("",length(ix))
  d<-as_tibble(dimx) |> mutate(eur=round(as.numeric(vals[ix])*1e6,2),flag=coalesce(as.character(flags),"")) |>
    filter(geo%in%names(eu27),as.integer(time)>=2016L)
  stopif(!nrow(d)||any(d$unit!="MIO_EUR"|d$freq!="A"),"Check annual frequency and units in ",k)
  z<-switch(k,
    rd_e_gerdfund=d |>filter(sectperf%in%c("HES","GOV"),sectfund%in%c("GOV","TOTAL","GOV_GUF","GOV_DIR","ROW_EC")) |>
       mutate(sector=sectperf,detail=sectfund),
    rd_e_gerdsc=d |>filter(sectperf%in%c("HES","GOV"),ford%in%c("FORD1","FORD3")) |>mutate(sector=sectperf,detail=ford),
    rd_e_gerdcost=d |>filter(sectperf%in%c("HES","GOV"),expend%in%c("CAP","CAP_INSTRM")) |>mutate(sector=sectperf,detail=expend),
    rd_e_gerdins=d |>filter(sectperf%in%c("HEST_UNIHOS","HEST_UNIRI","GOV_CTL","GOV_REG","GOV_NPI")) |>
       mutate(sector=if_else(startsWith(sectperf,"GOV"),"GOV","HES"),detail=sectperf),
    gba_fundmod=d |>filter(fund%in%c("INST","PRJ","TOTAL")) |>mutate(sector="GBARD",detail=fund),
    gov_10a_exp=d |>filter(sector=="S13",cofog99=="GF0705",na_item%in%c("TE","P2","P51G")) |>
       mutate(sector="S13",detail=na_item))
  z<-z |>transmute(dataset=k,country=geo,year=as.integer(time),sector,detail,eur,flag,
       updated=substr(x$updated,1,10)) |>arrange(year,country,sector,detail)
  stopif(nrow(z)==0L||any(!is.finite(z$eur)&z$flag=="")||any(z$eur<0&z$detail!="P51G",na.rm=TRUE),
         "Missing fields or unexpected sign in ",k)
  check_unique(z,c("country","year","sector","detail"))
  z
}
state_herd<-function(long){
  long |>filter(dataset=="rd_e_gerdfund",sector=="HES",detail%in%c("GOV","TOTAL"),year>=2019L,is.finite(eur)) |>
      transmute(year,country,sector,source=detail,frequency="A",eur,flag,updated) |>arrange(year,country,source)
}
coh_csv<-function(b) {
  x<-read_csv(b,col_types=cols(.default="c"),na="",trim_ws=TRUE,num_threads=1,progress=FALSE,
     show_col_types=FALSE,name_repair="check_unique")
  stopif(nrow(problems(x))>0||nrow(x)==0||nrow(x)>=10000L,"Cohesion data truncated or schema changed. Review limits.")
  x
}
coh_compare<-function(cells,check) {
  keys<-c("period","country","field")
  built<-cells |>group_by(period,country,field) |>
     summarise(records=n(),across(c(plan,selected,declared),sum),.groups="drop")
  check_unique(check,keys)
  full_join(built,check,by=keys,suffix=c("","_api"),relationship="one-to-one") |>
     mutate(match=coalesce(records==records_api & abs(plan-plan_api)<0.015 & abs(selected-selected_api)<0.015 &
           abs(declared-declared_api)<0.015,FALSE)) |>arrange(period,country,field)
}
coh_parse<-function(b,a,meta,asof){
  v<-decode(meta,FALSE)
  upd<-format(as.POSIXct(v$rowsUpdatedAt,origin="1970-01-01",tz="UTC"),"%Y-%m-%d",tz="UTC")
  stopif(!identical(v$id,coh_id)||length(upd)!=1L||upd>asof,"Inconsistent cohesion release metadata")
  cols<-strsplit(coh_select,",",fixed=TRUE)[[1]]
  z<-coh_csv(b);require_cols(z,cols,coh_id)
  money<-function(x)num_strict(x,"Cohesion EUR")
  period_key<-function(x)paste0(substr(x,1,4),"-",substr(x,5,6))
  d<-z |>transmute(period=period_key(tod_cycle),country=ms,programme=cci,title=programme_short_title,fund,
    region=category_region_name,priority=priority_code,objective=spec_obj_code,field=category_code,
    activity=category_short_title,eu_plan=money(eu_amount),plan=money(total_amount),
    selected=money(total_eligiblecost_of_selectedoperations),declared=money(totalspendeligibleexpenditure_declared),
    version=tod_reference_version,status=tod_status_short_name,latest=is_latest_tod_cycle=="Y",
    carried=period_key(tod_reference_version)<period,review=status!="Sent") |>
    arrange(period,country,field,programme,priority,objective,region,fund)
  check_unique(d,c("period","country","programme","fund","region","priority","objective","field"))
  stopif(anyNA(d)||!setequal(d$country,names(eu27))||!all(d$fund%in%c("ERDF","JTF"))||
     !setequal(d$field,c("004","008","012"))||any(!startsWith(d$activity,d$field))||
     any(!str_detect(d$period,"^[0-9]{4}-(0[1-9]|1[0-2])$"))||any(d$period>ym(asof))||
     any(period_key(d$version)>d$period)||any(d$latest!=(d$period==max(d$period)))||
     any(d$eu_plan<0|d$plan<0)||any(!str_detect(d$activity,regex("public research",ignore_case=TRUE))),
     "Review cohesion programme classification, date or missing amount")
  control<-coh_csv(a) |> transmute(period=period_key(tod_cycle),country=ms,field=category_code,
    records=as.integer(count),plan=money(sum_total_amount),selected=money(sum_total_eligiblecost_of_selectedoperations),
    declared=money(sum_totalspendeligibleexpenditure_declared)) |>arrange(period,country,field)
  stopif(!all(coh_compare(d,control)$match),"Cohesion fields do not tie to the independent publisher totals")
  list(cohesion=d,control=control,updated=upd)
}
states_pull<-function(asof,inputs_dir="inputs"){
  message("Checking all 27 member states against Eurostat and DG REGIO")
  read<-function(k,url)fetch(paste0("states/",asof,"/",k,"_",substr(hsh_raw(charToRaw(url)),1,10)),url,spacing=.65)
  inputs<-setNames(paste0(stat_root,stat_query),names(stat_query))
  urls<-c(inputs,cohesion=coh_query(),control=coh_query(TRUE),metadata=coh_meta)
  b<-imap(urls,~read(.y,.x))
  long<-map_dfr(names(inputs),~state_parse(.x,b[[.x]],asof))
  q<-coh_parse(b$cohesion,b$control,b$metadata,asof)
  log<-tibble(file=names(urls),url=unname(urls),checked=asof,sha256=unname(map_chr(b,hsh_raw)),
       updated=c(map_chr(names(inputs),~unique(long$updated[long$dataset==.x])),rep(q$updated,3)),
       records=c(map_int(names(inputs),~sum(long$dataset==.x)),nrow(q$cohesion),nrow(q$control),1L))
  list(long=long,cohesion=q$cohesion,control=q$control,files=log,asof=asof,roster=state_roster(inputs_dir))
}
