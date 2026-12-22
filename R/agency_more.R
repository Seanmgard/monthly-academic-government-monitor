it_hub<-"https://www.mur.gov.it/it/aree-tematiche/universita/programmazione-e-finanziamenti/finanziamenti"
hu_info<-"https://nkfih.gov.hu/palyazoknak/tamogatott-projektek"
lv_api<-"https://data.stat.gov.lv/api/v1/en/OSP_PUB/IZG/ZP/ZPR/ZPR070"
lv_info<-"https://data.stat.gov.lv/pxweb/en/OSP_PUB/START__IZG__ZP__ZPR/ZPR070/"
hu_raw<-function(asof) {
  b<-agn_fetch(asof,"HU",hu_info)
  opts<-xml_attr(xml_find_all(read_html(b,encoding="UTF-8"),"//select[@name='azonosito']/option"),"value")
  ids<-sort(unique(grep("^(ADVANCED|STARTING|EXCELLENCE)_[0-9]{2}$",opts,value=TRUE)))
  stopif(!all(c("ADVANCED_24","EXCELLENCE_25","STARTING_25")%in%ids),"Check Hungarian NKKP call codes")
  urls<-setNames(paste0(hu_info,"?save=1&azonosito=",ids),ids)
  list(meta=b,urls=urls,pages=imap(urls,~agn_fetch(asof,paste0("HU_",.y),.x)))
}
hu_parse<-function(b,end,day){
  r<-imap(b$pages,function(bytes,k) {
    h<-read_html(bytes,encoding="UTF-8")
    total<-str_squish(xml_text(xml_find_first(h,"//div[@class='count-text']/..")))
    n<-as.integer(str_extract(total,"^[0-9]+"))
    cells<-xml_find_all(h,"//*[@id='palyazatok-table-desktop']//div[@class='comp-list-text']")
    stopif(is.na(n)||length(cells)!=n*8L,"Check the Hungarian result count for ",k)
    file<-ag_file("HU",k,b$urls[[k]],bytes,n)
    if(!n)return(list(file=file))
    m<-matrix(str_squish(xml_text(cells)),ncol=8,byrow=TRUE)
    stopif(!all(m[,1]==k)||!all(grepl("Ft",xml_text(h),fixed=TRUE)),"Check Hungarian grants and units")
    date<-as.Date(m[,8],"%Y.%m.%d.")
    stopif(anyNA(date)||any(date>day),"Check dates in NKKP")
    g<-ag_base("HU","HU_NKKP",paste(k,m[,2],sep="/"),paste0("20",str_sub(k,-2)),ag_num(str_remove_all(m[,6],"[[:space:]]"),k),
          link=b$urls[[k]]) |>mutate(currency="HUF",event=as.character(date),programme=k)
    list(data=g,file=file)
  })
  g<-map_dfr(r,"data");check_unique(g,"reference")
  ff<-map_dfr(r,"file")
  list(data=g,files=bind_rows(ag_file("HU","NKFIH",hu_info,b$meta,length(b$pages)),ff),
       audit=tibble(country="HU",group=ff$file,published=ff$rows,screen=ff$rows,excluded=0L,
         note="All fields. NKKP STARTING, ADVANCED and EXCELLENCE by call year. Use awarded HUF, not total project cost."))
}
it_raw<-function(asof) {
  b<-agn_fetch(asof,"IT_index",it_hub)
  links<-xml_find_all(read_html(b,encoding="UTF-8"),"//a[contains(@href,'decreto-ministeriale')]")
  labels<-map_chr(links,~str_squish(xml_text(xml_parent(.x))))
  dates<-str_match(xml_attr(links,"href"),"-del-[0-9]{2}-[0-9]{2}-(20[0-9]{2})$")[,2]
  urls<-tibble(url=url_absolute(xml_attr(links,"href"),it_hub),label=labels,year=dates) |>
     filter(grepl("FFO",label,fixed=TRUE),grepl("Criteri di ripartizione del Fondo",label,ignore.case=TRUE),year>="2025") |>distinct(year,url) |>arrange(desc(year)) |>slice_head(n=2)
  stopif(nrow(urls)!=2L||diff(as.integer(urls$year))!=-1,"Review Italian FFO annual decree links.")
  papers<-setNames(urls$url,urls$year)
  v<-imap(papers,function(link,yr){
    page<-agn_fetch(asof,paste0("IT_",yr),link)
    a<-xml_find_all(read_html(page,encoding="UTF-8"),"//a[@href]")
    text<-str_squish(xml_text(a));q<-url_absolute(xml_attr(a,"href"),link)
    pdf<-unique(q[grepl("TABELLA 1 |TABELLE 1-",toupper(text)) & startsWith(q,"https://www.mur.gov.it/") & endsWith(tolower(q),".pdf")])
    stopif(length(pdf)!=1L,"Check MUR Table 1 link for ",yr)
    list(doc=page,file=agn_fetch(asof,paste0("ITpdf_",yr),pdf),pdf=pdf,link=link)
  })
  list(meta=b,docs=v)
}

it_parse<-function(b,end,day) {
  parse<-function(x,yr) {
    pages<-suppressMessages(pdftools::pdf_text(x$file))
    lines<-str_squish(unlist(strsplit(pages,"\n")))
    stopif(!any(grepl("VQR",lines))||!any(grepl(paste0("PREMIALE ",yr),lines,fixed=TRUE)),
      "Check VQR column label in the Italian allocation table.")
    # Columns 7,8 then 9 (VQR), 10,11,12 (total premiale), bracketed by shares.
    # Some special universities have a blank first column. Totals must reconcile exactly.
    m<-str_match(lines,"^(.+?) (?:[0-9.]+ ){5,6}[0-9,]+% ((?:[0-9.]+ ){6})[0-9,]+%")
    m<-m[!is.na(m[,1])&str_detect(m[,2],"^[[:alpha:]]"),,drop=FALSE]
    stopif(nrow(m)<60L,"Review MUR PDF layout.")
    cols<-matrix(ag_num(str_remove_all(unlist(strsplit(trimws(m[,3])," ")),"[.]"),"FFO"),ncol=6,byrow=TRUE)
    detail<-tibble(name=str_squish(m[,2]),vqr=cols[,3],incentive2=cols[,4],incentive3=cols[,5],premium=cols[,6])
    t<-filter(detail,name=="TOTALE A+B+C")
    v<-filter(detail,!startsWith(name,"TOTALE"))
    check_unique(v,"name")
    stopif(nrow(t)!=1L||abs(sum(v$vqr)-t$vqr[1])>1||abs(sum(v$premium)-t$premium[1])>1||
       any(abs(v$vqr+v$incentive2+v$incentive3-v$premium)>2),"Italian FFO VQR allocations do not tie to Table 1.")
    id<-str_remove(v$name,"[12]$")
    g<-ag_base("IT","IT_VQR",id,yr,v$vqr,id,link=x$pdf) |>mutate(scope="FFO Table 1 VQR",programme="MUR")
    list(data=g,control=mutate(v,year=yr),file=bind_rows(ag_file("IT",paste0("FFO_",yr),x$link,x$doc,1L),
       ag_file("IT",paste0("VQR_",yr),x$pdf,x$file,nrow(v))),
       audit=tibble(country="IT",group=paste("FFO",yr),published=nrow(v),screen=nrow(g),excluded=0L,
        note="Table 1 col 9. Research quality component. Institution amounts reconcile to A+B+C. Includes all disciplines."))
  }
  tmp<-imap(b$docs,parse)
  list(data=map_dfr(tmp,"data"),files=bind_rows(ag_file("IT","MUR",it_hub,b$meta,length(tmp)),map_dfr(tmp,"file")),
      audit=map_dfr(tmp,"audit"),it_check=map_dfr(tmp,"control"))
}
lv_raw<-function(asof) {
  b<-agn_fetch(asof,"LV_fields",lv_api)
  sel<-list(list(code="SECTOR",selection=list(filter="all",values=list("*"))),
        list(code="NABS",selection=list(filter="item",values=list("NABS07"))),
        list(code="TIME",selection=list(filter="all",values=list("*"))))
  r<-fetch(paste0("states/",asof,"/LV_V1"),lv_api,post=list(query=sel,response=list(format="json-stat")))
  list(meta=b,data=r)
}
lv_parse<-function(b,end,day){
  z<-px_load(b$data,day,c("SECTOR","NABS","TIME"))
  m<-decode(b$meta,FALSE)$variables
  stopif(!all(z$NABS=="NABS07")||!all(c("TOTAL","BES","GOV","HES")%in%z$SECTOR)||
      !grepl("million euro",m[[3]]$valueTexts[[1]],fixed=TRUE),"Check Latvian health objective and units")
  r<-z |>select(TIME,SECTOR,value) |>pivot_wider(names_from=SECTOR,values_from=value) |>
      mutate(gap=TOTAL-(BES+GOV+HES))
  stopif(any(abs(r$gap)>.0201,na.rm=TRUE),"Latvia performer figures do not reconcile within rounding.")
  v<-z |>filter(SECTOR%in%c("GOV","HES"),TIME<substr(end,1,4),TIME%in%r$TIME[is.finite(r$gap)])
  g<-ag_base("LV","LV_HLTH",v$SECTOR,v$TIME,v$value*1e6,if_else(v$SECTOR=="HES","Higher education","Government")) |>
     mutate(scope="Health budget by sector of performance",programme=v$NABS,status=v$updated)
  list(data=g,files=bind_rows(ag_file("LV","ZPR070_fields",lv_api,b$meta,length(m)),ag_file("LV","ZPR070",lv_api,b$data,nrow(z))),
       audit=tibble(country="LV",group="ZPR070",published=nrow(z),screen=nrow(g),excluded=sum(is.na(z$value)),
        note="NABS07. Sum HES and GOV only in years with all three performer sectors. Same budget scope as the EU source."),
       lv_check=r)
}
