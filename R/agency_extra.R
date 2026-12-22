si_api<-"https://pxweb.aris-rs.si/api/v1/en/SiRIData/01_Znanost/01_Financiranje/SiRID-0038.px"
si_download<-function(asof){
  m<-agn_fetch(asof,"SI_meta",si_api)
  u<-decode(m,FALSE)$variables
  stopif(!identical(map_chr(u,"code"),c("Prejemnik","Časovno obdobje","Meritve"))||
            u[[3]]$valueTexts[[1]]!="Actual Amount (EUR)","SiRIData layout or unit has changed.")
  y<-tail(unlist(u[[2]]$values),6)
  req<-list(query=list(list(code="Prejemnik",selection=list(filter="all",values=list("*"))),
     list(code="Časovno obdobje",selection=list(filter="item",values=as.list(y)))),response=list(format="json-stat"))
  p<-fetch(paste0("states/",asof,"/SI_38_v1"),si_api,post=req)
  list(data=p,meta=m)
}
# National releases presenting different research measures. Keep scopes and release years separate.
si_link<-"https://pxweb.aris-rs.si/pxweb/en/SiRIData/SiRIData__01_Znanost__01_Financiranje/SiRID-0038.px/"
ee_link<-"https://etag.ee/en/research-info/statistics/competition-based-research-grants/"
dk_off<-"https://api.statbank.dk/v1/data/FOUOFF09/JSONSTAT?lang=en&SEKTOR=1000,1100,1200&VIDOMR=30&FINANSKILDE=*&Tid=*"
dk_cap<-"https://api.statbank.dk/v1/data/FOUOFF07/JSONSTAT?lang=en&FAGET=600,640&DRIFT1=210,220&Tid=*"
dk_budget<-"https://api.statbank.dk/v1/data/FOUBUD1/JSONSTAT?lang=en&FORSKFORMAAL=070,143&SEKTOR=*&BEVILLING1=1&Tid=*"
pt_link<-"https://www.fct.pt/sobre/a-fct-em-numeros/projetos-de-id/"
cy_api<-"https://api.openaire.eu/graph/v4/projects?filter=funding.funder.shortname:RIF,startYear:"
cy_source<-"https://graph.openaire.eu/"
px_load<-function(b,day,expected){
  x<-decode(b,FALSE)$dataset
  sz<-as.integer(unlist(x$dimension$size));keys<-unlist(x$dimension$id)
  stopif(!identical(keys,expected)||length(x$value)!=prod(sz)||substr(x$updated,1,10)>day,"Invalid JSON-stat dimensions or date.")
  dict<-map(keys,function(d) {
     a<-unlist(x$dimension[[d]]$category$index)
     stopif(!setequal(as.integer(a),seq_along(a)-1L),"Invalid JSON-stat code order")
     names(a)[order(a)]
  })
  vals<-map_dbl(x$value,~as.numeric(scalar(.x,NA_real_)))
  expand_grid(!!!setNames(dict,keys)) |>mutate(value=vals,updated=substr(x$updated,1,10))
}
si_parse<-function(b,end,day){
  a<-px_load(b$data,day,c("Prejemnik","Časovno obdobje","Meritve"))
  labels<-decode(b$data,FALSE)$dataset$dimension
  stopif(!identical(unname(unlist(labels$Meritve$category$label)),"Actual Amount (EUR)"),"ARIS changed its units")
  d<-a |>transmute(id=Prejemnik,year=.data[["Časovno obdobje"]],amount=value,
       name=unname(unlist(labels$Prejemnik$category$label)[Prejemnik]),updated)
  check_unique(d,c("id","year"))
  verify<-d |>group_by(year) |>summarise(rollup=sum(amount[id!="0"],na.rm=TRUE),total=amount[id=="0"],
       gap=rollup-total,contributors=sum(id!="0"&is.finite(amount)),.groups="drop")
  stopif(nrow(verify)!=6||anyNA(verify)||any(abs(verify$gap)>.02)||
         !any(d$id=="302"&grepl("ONKOLO",d$name))||anyNA(d$name),"ARIS annual funding totals or recipient ID changed")
  a<-d |>filter(id!="0",year<substr(end,1,4),is.finite(amount))
  g<-ag_base("SI","SI_ARIS",a$id,a$year,a$amount,a$name,a$id) |>mutate(status=a$updated,subset=a$id=="302")
  list(data=g,files=bind_rows(ag_file("SI","SiRID-0038 fields",si_api,b$meta,3L),
       ag_file("SI","SiRID-0038",si_api,b$data,nrow(d))),si_totals=verify,
      audit=tibble(country="SI",group="ARIS",published=nrow(d),screen=nrow(g),excluded=sum(is.na(d$amount)),
       note="Actual EUR. Exclusions count missing cells. Exclude total code 0 and reconcile all recipient values to it."))
}
dk_parse<-function(b,end,day){
  z<-px_load(b$external,day,c("SEKTOR","VIDOMR","FINANSKILDE","ContentsCode","Tid"))
  y<-px_load(b$capital,day,c("FAGET","DRIFT1","ContentsCode","Tid"))
  x<-px_load(b$budget,day,c("FORSKFORMAAL","SEKTOR","BEVILLING1","ContentsCode","Tid"))
  base<-function(k,code)decode(k,FALSE)$dataset$dimension$ContentsCode$category$unit[[code]]$base
  ty<-decode(b$capital,FALSE)$dataset$dimension$DRIFT1$category$label
  stopif(!identical(base(b$external,"FOUOFF09"),"m DKK")||!identical(base(b$budget,"FOUBUD1"),"m DKK")||
     !all(grepl("m DKK",unlist(ty)))||!all(z$VIDOMR=="30")||!all(x$BEVILLING1=="1")||
     !all(y$FAGET%in%c("600","640")),"Review Danish series units")
  annual<-z |>filter(SEKTOR=="1000",FINANSKILDE%in%c("8100","8200","8300"),as.integer(Tid)>=2016,
       Tid<substr(end,1,4))
  stopif(any(table(annual$Tid)!=3)||anyNA(annual$value),"Missing source in Danish public research financing")
  first<-ag_base("DK","DK_MED",annual$FINANSKILDE,annual$Tid,annual$value*1e6) |>
     mutate(scope="Medical and health sciences",programme=unname(unlist(decode(b$external,FALSE)$dataset$dimension$FINANSKILDE$category$label)[annual$FINANSKILDE]),
         status=annual$updated)
  invest<-y |>filter(FAGET=="600",DRIFT1=="210",as.integer(Tid)>=2016,Tid<substr(end,1,4))
  second<-ag_base("DK","DK_CAP",invest$FAGET,invest$Tid,invest$value*1e6) |>mutate(scope="Health R&D capital",status=invest$updated)
  budget<-x |>filter(FORSKFORMAAL=="070",as.integer(Tid)>=2016,Tid<=substr(end,1,4))
  third<-ag_base("DK","DK_BUD",budget$SEKTOR,budget$Tid,budget$value*1e6) |>
     mutate(scope="Preventing and combating disease",programme=unname(unlist(decode(b$budget,FALSE)$dataset$dimension$SEKTOR$category$label)[budget$SEKTOR]),
        status=budget$updated)
  tab<-function(d)d |>filter(as.integer(Tid)>=2016) |>mutate(dkk=value*1e6) |>select(-value)
  list(data=bind_rows(first,second,third),dk_tables=bind_rows(tab(z),tab(y),tab(x)),
       files=bind_rows(ag_file("DK","FOUOFF09",dk_off,b$external,nrow(z)),ag_file("DK","FOUOFF07",dk_cap,b$capital,nrow(y)),
           ag_file("DK","FOUBUD1",dk_budget,b$budget,nrow(x))),
       audit=tibble(country="DK",group=c("FOUOFF09","FOUOFF07","FOUBUD1"),published=c(nrow(z),nrow(y),nrow(x)),
          screen=c(nrow(first),nrow(second),nrow(third)),excluded=NA_integer_,
          note=c("Health, all sectors in the public research survey. External research boards, other government and other public.",
           "Medical and health capital. All funding sources.","Central government appropriation sectors, disease objective 070.")))
}
ee_raw<-function(asof) {
  b<-agn_fetch(asof,"EE_index",ee_link)
  links<-xml_attr(xml_find_all(read_html(b),"//a[@href]"),"href")
  dx<-unique(links[startsWith(links,"https://etag.ee/") & str_detect(links,regex("decisions.*20[0-9]{2}.*[.]xlsx$",ignore_case=TRUE))])
  year<-str_match(dx,"decisions.*(20[0-9]{2}).*[.]xlsx$")[,2]
  stopif(length(dx)<2||anyNA(year)||anyDuplicated(year)>0,"Review Estonian council decision workbooks")
  files<-setNames(dx,year)
  list(index=b,urls=files,pages=imap(files,~agn_fetch(asof,paste0("EE_",.y),.x)))
}
ee_parse<-function(b,end,day){
  zz<-imap(b$pages,function(bytes,k){
    f<-tempfile(fileext=".xlsx");on.exit(unlink(f))
    writeBin(bytes,f)
    tabs<-readxl::excel_sheets(f);tab<-tabs[startsWith(tabs,"Table 8")]
    stopif(length(tab)!=1L,"Review Estonian R&D institution table number")
    v<-as.matrix(suppressMessages(readxl::read_excel(f,sheet=tab,col_types="text",col_names=FALSE,
                  .name_repair="minimal",range="A1:J100")))
    i<-which(v[,1]=="R&D institution");j<-which(v[,1]=="Total")
    yr<-as.character(as.integer(k)+1L)
    stopif(length(i)!=1L||length(j)!=1L||!grepl(paste0("granted for ",yr),v[i-1,1],fixed=TRUE)||
       !startsWith(v[i+1,9],"Granted"),"Check Estonian annual amount column.")
    q<-(i+2L):(j-1L)
    amt<-num_strict(str_remove_all(v[q,9],"[[:space:]]"),"ETAG award")
    total<-as.numeric(v[j,9])
    stopif(anyNA(v[q,1])||!is.finite(total)||abs(sum(amt,na.rm=TRUE)-total)>.01,"ETAG country total mismatch")
    g<-ag_base("EE","EE_ETAG",v[q,1],yr,amt,v[q,1],link=b$urls[[k]]) |>mutate(programme=paste("Call",k))
    list(data=g,file=ag_file("EE",paste0("ETAG_",k),b$urls[[k]],bytes,length(q)),check=total)
  })
  g<-map_dfr(zz,"data")
  list(data=g,files=bind_rows(ag_file("EE","ETAG_index",ee_link,b$index,length(zz)),map_dfr(zz,"file")),
    audit=tibble(country="EE",group="ETAG decisions",published=nrow(g),screen=sum(is.finite(g$amount)),excluded=sum(is.na(g$amount)),
       note="Funding for the specified year from new calls only. Unreported institution values remain blank. Award totals verified."))
}
pt_raw<-function(asof){
  b<-agn_fetch(asof,"PT_index",pt_link)
  l<-xml_attr(xml_find_all(read_html(b),"//a[@href]"),"href")
  a<-unique(l[startsWith(l,"https://www.fct.pt/")&endsWith(tolower(l),".csv")])
  stopif(length(a)!=1,"Check the FCT project list")
  list(index=b,data=agn_fetch(asof,"PT_projects",a),url=a)
}
pt_parse<-function(b,end,day){
  z<-strict_csv(b$data,c("Data aprovação","Referência FCT","DOI","Concurso","Domínio Científico",
                         "Instituição Proponente","Financiamento Concedido"))
  a<-z |>transmute(ref=.data[["Referência FCT"]],doi=DOI,approved=as.Date(.data[["Data aprovação"]],"%d/%m/%Y"),
        programme=Concurso,field=.data[["Domínio Científico"]],entity=.data[["Instituição Proponente"]],
        eur=.data[["Financiamento Concedido"]])
  stopif(!any(a$field=="Ciências Médicas e da Saúde",na.rm=TRUE)||any(a$approved>as.Date(day),na.rm=TRUE),
     "FCT field or grant date changed")
  r<-a |>filter(field=="Ciências Médicas e da Saúde",approved>="2020-01-01")
  check_unique(r,"ref")
  stopif(!all(endsWith(r$eur,"€")),"FCT currency changed")
  amt<-ag_num(sub(",",".",str_remove_all(r$eur,"[€[:space:]]"),fixed=TRUE),"FCT approvals")
  g<-ag_base("PT","PT_FCT",r$ref,substr(r$approved,1,4),amt,r$entity,
      link=if_else(str_detect(r$doi,"^10[.]"),paste0("https://doi.org/",r$doi),NA_character_)) |>
      mutate(event=as.character(r$approved),scope=r$field,programme=r$programme)
  list(data=g,files=bind_rows(ag_file("PT","FCT_index",pt_link,b$index,1L),ag_file("PT","FCT",b$url,b$data,nrow(z))),
     audit=tibble(country="PT",group="FCT health",published=nrow(z),screen=nrow(g),excluded=NA_integer_,
       note=paste("Annual approvals by proposer. Whole project. Last approval in full list",max(a$approved,na.rm=TRUE))))
}
cy_raw<-function(asof){
  # Only the CY Research and Innovation Foundation. A small number of sequential requests.
  # Do not use these indexed records as a census or treat the most recent thin year as a decline.
  yr<-ag_year(asof)
  yrs<-as.character((yr-4):(yr-1))
  map(setNames(yrs,yrs),function(y){
    page<-function(i) {
      url<-paste0(cy_api,y,"&page_size=100&page=",i)
      fetch(paste0("states/",asof,"/CY_v4_",y,"_",i),url,spacing=2.2)
    }
    b<-page(1L)
    n<-decode(b,FALSE)$header$numFound
    stopif(is.null(n)||n>650,"Review OpenAIRE volume and access allowance before raising the request limit.")
    if(n<=100)return(list(b))
    c(list(b),map(2:ceiling(n/100),page))
  })
}
cy_parse<-function(b,end,day){
  out<-imap(b,function(pages,y){
    d<-map(pages,~decode(.x,FALSE))
    a<-map_dfr(d,function(v)map_dfr(v$results,function(j) {
       f<-j$funding$funder
       tibble(ref=scalar(j$code),id=scalar(j$id),date=scalar(j$startDate),fund=scalar(f$shortname),
           jurisdiction=scalar(f$jurisdiction$code),currency=scalar(j$granted$currency),
           amount=scalar(j$granted$fundedAmount,NA_real_))
    }))
    stopif(!all(map_dbl(d,~.x$header$numFound)==nrow(a))||!identical(map_int(d,~.x$header$page),seq_along(d)),
        "OpenAIRE counts changed between pages")
    files<-imap_dfr(pages,~ag_file("CY",paste0("RIF_",y,"_",.y),paste0(cy_api,y,"&page_size=100&page=",.y),
             .x,length(d[[.y]]$results)))
    if(!nrow(a))return(list(file=files))
    stopif(any(a$jurisdiction!="CY"|a$fund!="RIF"|substr(a$date,1,4)!=y),"Check Cyprus RIF or dates")
    check_unique(a,"id")
    g<-ag_base("CY","CY_RIF",a$ref,y,if_else(a$amount>0&a$currency=="EUR",a$amount,NA_real_),
        link=paste0("https://explore.openaire.eu/search/project?projectId=",a$id)) |>
        mutate(event=a$date,scope=a$id)
    list(file=files,data=g)
  })
  g<-map_dfr(out,"data");check_unique(g,"reference")
  list(data=g,files=map_dfr(out,"file"),audit=g |>group_by(period) |>summarise(country="CY",
       group=paste("RIF",first(period)),published=n(),screen=sum(is.finite(amount)),excluded=sum(!is.finite(amount)),
       note="OpenAIRE indexed Cyprus RIF. Partial starts, positive EUR only. Not a census.",.groups="drop") |>select(-period))
}
