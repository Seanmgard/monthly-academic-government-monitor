# Additional country-specific releases. Fixed URLs or release indexes. Every rule validates the label and unit.
be_info<-"https://meri.belspo.be/site/gbard_en.stm"
be_prefix<-"https://meri.belspo.be/site/docs/GBARD/"
be_detail<-"https://meri.belspo.be/site/docs/CBPRD-dashboard.xlsx"
bg_info<-"https://www.bas.bg/?page_id=280"
lt_info<-"https://lmt.lrv.lt/lt/administracine-informacija/biudzeto-vykdymo-ataskaitu-rinkiniai/"
lu_api<-"https://www.fnr.lu/wp-json/wp/v2/search?search=CORE%20results&per_page=50"
mt_info<-"https://nso.gov.mt/research_and_development/"
gr_info<-"https://metrics.ekt.gr/en/gbard"
ro_info<-"https://uefiscdi.gov.ro/proiecte-de-cercetare-exploratorie-pce"
read_annex<-function(bytes,ext=".xlsx",sheet=1){
  file<-tempfile(fileext=ext);on.exit(unlink(file))
  writeBin(bytes,file)
  suppressMessages(as.matrix(readxl::read_excel(file,sheet=sheet,col_names=FALSE,col_types="text",.name_repair="minimal")))
}
ag_index<-function(b,url) {
  nodes<-xml_find_all(read_html(b,encoding="UTF-8"),"//a[@href]")
  tibble(label=clean(xml_text(nodes)),url=xml_attr(nodes,"href")) |>
    filter(nzchar(url),!grepl("^(#|javascript:|mailto:)",url)) |>distinct()
}
be_raw<-function(day){
  files<-setNames(paste0(be_prefix,"tableau",2:7,".2.xls"),2:7)
  list(files=files,pages=imap(files,~agn_fetch(day,paste0("BE_",.y),.x)),detail=agn_fetch(day,"BE_SCI",be_detail))
}
be_parse<-function(b,end,day){
  authorities<-c("All authorities","Federal","Flemish","French Community","Walloon Region","Brussels-Capital")
  r<-imap_dfr(b$pages,function(bytes,k){
    x<-read_annex(bytes,".xls")
    i<-which(x[,1]=="OBJECTIFS NABS");j<-which(x[,1]=="7. Santé")
    stopif(length(i)!=1||length(j)!=1||!grepl(paste0("TABLEAU ",k,".2"),x[1,1],fixed=TRUE),
          "Check BELSPO budget objective table ",k)
    a<-tibble(table=k,authority=authorities[as.integer(k)-1L],period=x[i,-1],v=x[j,-1]) |>
       filter(str_detect(period,"^20[0-9]{2}i?$"),substr(period,1,4)>="2016") |>
       mutate(year=substr(period,1,4),basis=if_else(endsWith(period,"i"),"Initial","Final"),eur=ag_num(v,"MERI health")*1e3)
    a
  })
  ctrl<-r |>group_by(period) |>summarise(n=n(),gap=sum(eur[table!="2"])-eur[table=="2"],.groups="drop")
  stopif(nrow(ctrl)<2||any(ctrl$n!=6L|abs(ctrl$gap)>1),"Belgian health budgets do not tie to the national rollup.")
  a<-r |>filter(table!="2")
  d<-ag_base("BE",ifelse(a$basis=="Final","BE_HEALTH","BE_PLAN"),a$table,a$year,a$eur,a$authority) |>
      mutate(status=a$basis,scope="NABS07")
  # The line-item dashboard can be older than the national summaries. Never overwrite a newer final.
  tab<-read_annex(b$detail,sheet="Tous les articles budgétaires")
  stopif(!all(c("Allocation de base","Année","O&O","Code NABS")%in%tab[1,]),"BELSPO dashboard labels changed.")
  colnames(tab)<-tab[1,]
  raw<-as_tibble(tab[-1,])
  keep<-raw |>filter(.data[["Code NABS"]]=="07. Santé",substr(.data[["Année"]],1,4)>="2016") |>
     transmute(period=.data[["Année"]],amount=as.numeric(.data[["O&O"]])*1000,label=.data[["Allocation de base"]])
  common<-keep |>group_by(period) |>summarise(rollup=sum(amount),.groups="drop") |>
      inner_join(filter(r,table=="2",basis=="Final",year>="2019"),by="period")
  stopif(!nrow(common)||anyNA(common$rollup)||any(abs(common$rollup-common$eur)>1),
        "Belgian article values disagree with the current-price tables.")
  item<-raw |>filter(.data[["Allocation de base"]]=="Dotation Sciensano",substr(.data[["Année"]],1,4)>="2019") |>
       transmute(period=.data[["Année"]],year=substr(period,1,4),amount=as.numeric(.data[["O&O"]])*1000)
  stopif(!nrow(item),"Check Sciensano budget label.")
  sci<-ag_base("BE",ifelse(endsWith(item$period,"i"),"BE_SCI_I","BE_SCI"),"Dotation Sciensano",item$year,item$amount,"Sciensano") |>
      mutate(status=if_else(endsWith(item$period,"i"),"Initial","Final"),scope="R&D component")
  list(data=bind_rows(d,sci),files=bind_rows(imap_dfr(b$pages,~ag_file("BE",paste0("Meri_",.y),b$files[[.y]],.x,nrow(ctrl))),
           ag_file("BE","Articles",be_detail,b$detail,nrow(raw))),
       audit=tibble(country="BE",group=c("MERI health","Sciensano"),published=c(nrow(r),nrow(raw)),
             screen=c(nrow(d),nrow(sci)),excluded=NA_integer_,note=c("Five authorities. In thousands of euros. Reconcile totals and article units.",
                 "O&O component of the dotation. From 2019, when all common final releases agree. Article vintage can lag.")),be_check=ctrl)
}
bg_raw<-function(day) {
  b<-agn_fetch(day,"BG_index",bg_info)
  y<-ag_index(b,bg_info) |>filter(str_detect(label,"^Отчет-на-БАН-за-20[0-9]{2}"),endsWith(tolower(url),".pdf")) |>
      mutate(year=str_extract(label,"20[0-9]{2}")) |>arrange(desc(year)) |>slice_head(n=2)
  check_unique(y,"year")
  stopif(nrow(y)!=2||!all(startsWith(y$url,"https://www.bas.bg/")),"Check Bulgarian Academy annual report links")
  urls<-setNames(y$url,y$year)
  list(meta=b,urls=urls,pages=imap(urls,~agn_fetch(day,paste0("BG_",.y),.x)))
}
bg_parse<-function(b,end,day){
  r<-imap(b$pages,function(x,yr){
    pages<-suppressMessages(pdftools::pdf_text(x))
    z<-str_squish(pages)
    rx<-paste0("държавния бюджет на Република България за ",yr," г[.] на БАН е утвърден трансфер в размер на ([0-9 ]+) (лв[.]|евро)")
    m<-str_match(z,rx)
    i<-which(!is.na(m[,2]))
    stopif(length(i)!=1L,"Check state budget transfer in the BAS annual report for ",yr)
    amount<-ag_num(gsub(" ","",m[i,2],fixed=TRUE),"BAS state transfer")
    d<-ag_base("BG","BG_BAS","BAS",yr,amount,"Bulgarian Academy of Sciences",link=paste0(b$urls[[yr]],"#page=",i)) |>
        mutate(currency=if(m[i,3]=="евро")"EUR" else "BGN",status="Original budget",programme=paste("Annual report page",i))
    list(data=d,file=ag_file("BG",paste0("BAS_",yr),b$urls[[yr]],x,length(pages)))
  })
  list(data=map_dfr(r,"data"),files=bind_rows(ag_file("BG","Annual reports",bg_info,b$meta,length(r)),map_dfr(r,"file")),
      audit=tibble(country="BG",group="BAS",published=length(r),screen=length(r),excluded=NA_integer_,
         note="State Budget Act transfer at adoption. Later adjustments excluded. Check reporting currency before calculating growth."))
}
lt_raw<-function(day) {
  b<-agn_fetch(day,"LT_index",lt_info)
  a<-ag_index(b,lt_info) |>filter(str_detect(label,"Lietuvos mokslo tarybos 20[0-9]{2} m[.] (I|II|III|IV) ketvirčio"),
       endsWith(tolower(url),".pdf")) |>
     mutate(year=str_extract(label,"20[0-9]{2}"),quarter=match(str_match(label,"m[.] ([IV]+) ketvirčio")[,2],c("I","II","III","IV")),
        key=paste0(year,"Q",quarter),url=url_absolute(url,lt_info)) |>arrange(desc(key))
  stopif(nrow(a)<5||!all(startsWith(a$url,"https://lmt.lrv.lt/")),"Review Lithuanian reporting dates.")
  select<-a |>filter(quarter==a$quarter[1]) |>slice_head(n=2)
  check_unique(select,"key")
  stopif(nrow(select)<2||diff(as.integer(select$year))!=-1L,"Need like-for-like quarters of Lithuanian reports.")
  urls<-setNames(select$url,select$key)
  list(index=b,urls=urls,pages=imap(urls,~agn_fetch(day,paste0("LT_",.y),.x)))
}
lt_parse<-function(b,end,day){
  a<-imap(b$pages,function(bytes,k){
    v<-suppressMessages(pdftools::pdf_text(bytes))
    h<-str_squish(toupper(paste(head(v,2),collapse=" ")))
    stopif(!str_detect(h,"LIETUVOS MOKSLO TARYB")||!str_detect(h,substr(k,1,4))||!str_detect(h,"EUR"),
          "Check Research Council account and units.")
    t<-str_squish(unlist(strsplit(v,"\n")))
    q<-str_match(t,"^2[+]3 IŠLAIDOS IŠ VISO [0-9]+ (.+)$")[,2]
    row<-head(na.omit(q),1)
    stopif(!length(row),"Consolidated Lithuanian expenditure line is missing")
    fields<-str_extract_all(row,"[0-9][0-9 ]*,[0-9]{2}")[[1]]
    x<-ag_num(gsub(",",".",gsub(" ","",fields,fixed=TRUE),fixed=TRUE),"LMT")
    stopif(length(x)!=4||!all(x>0)||x[4]>x[3]+1||x[3]>x[2]+1||x[2]>x[1]+1,
       "Review the plan, receipts and utilised amount for ",k)
    g<-ag_base("LT","LT_LMT","LMT",k,x[4],"Research Council of Lithuania",link=b$urls[[k]]) |>
       mutate(status="Year to date",programme="Budget execution")
    list(data=g,file=ag_file("LT",k,b$urls[[k]],bytes,length(v)),
       check=tibble(period=k,year_plan=x[1],period_plan=x[2],received=x[3],used=x[4]))
  })
  list(data=map_dfr(a,"data"),files=bind_rows(ag_file("LT","LMT reports",lt_info,b$index,length(a)),map_dfr(a,"file")),
     audit=tibble(country="LT",group="LMT accounts",published=length(a),screen=length(a),excluded=NA_integer_,
        note="First consolidated 2+3 expenditure total, final used column. Includes administration. Same year-to-date months."),
     lt_accounts=map_dfr(a,"check"))
}
lu_raw<-function(day){
  b<-agn_fetch(day,"LU_index",lu_api)
  a<-decode(b) |>as_tibble() |>
     filter(str_detect(title,regex("Results.*20[0-9]{2} CORE Call|CORE 20[0-9]{2}.*Results",ignore_case=TRUE)),
        startsWith(url,"https://www.fnr.lu/")) |>
     mutate(year=str_extract(title,"20[0-9]{2}"),provisional=str_detect(title,regex("prelimin",ignore_case=TRUE))) |>
     arrange(desc(year),provisional) |>distinct(year,.keep_all=TRUE) |>slice_head(n=3L)
  stopif(nrow(a)<2,"Review FNR CORE announcement links.")
  urls<-setNames(a$url,a$year)
  list(index=b,pages=imap(urls,~agn_fetch(day,paste0("LU_",.y),.x)),urls=urls)
}
lu_parse<-function(b,end,day){
  a<-imap(b$pages,function(bytes,k){
    z<-read_html(bytes,encoding="UTF-8")
    t<-str_squish(xml_text(xml_find_first(z,"//h1")))
    p<-str_squish(xml_text(xml_find_all(z,"//*[contains(@class,'wp-block-heading')]")))
    short<-p[str_detect(p,"commitment of [0-9.]+ MEUR")]
    stopif(length(short)!=1L||!str_detect(t,k)||!str_detect(t,"CORE"),"Check FNR CORE award units or titles.")
    st<-if(str_detect(t,regex("preliminary",ignore_case=TRUE)))"Preliminary" else
      if(str_detect(short,regex("final results",ignore_case=TRUE)))"Final" else "Reported"
    eur<-ag_num(str_match(short,"commitment of ([0-9.]+) MEUR")[,2],"FNR")*1e6
    g<-ag_base("LU",if(st=="Preliminary")"LU_PRE" else "LU_CORE","CORE",k,eur,link=b$urls[[k]]) |>
       mutate(status=st,programme="CORE")
    list(data=g,file=ag_file("LU",paste0("CORE_",k),b$urls[[k]],bytes,1))
  })
  list(data=map_dfr(a,"data"),files=bind_rows(ag_file("LU","FNR index",lu_api,b$index,length(a)),map_dfr(a,"file")),
     audit=tibble(country="LU",group="FNR",published=length(a),screen=length(a),excluded=NA_integer_,
        note="CORE lead commitment in MEUR. Preliminary call stored separately. Require two final call releases for growth."))
}
mt_raw<-function(day) {
  meta<-agn_fetch(day,"MT_index",mt_info)
  a<-ag_index(meta,mt_info) |>
     filter(str_detect(url,"^https://nso.gov.mt/research-development-in-malta-20[0-9]{2}/$")) |>
     mutate(year=str_extract(url,"20[0-9]{2}")) |>arrange(desc(year))
  stopif(!nrow(a),"Review NSO Malta R&D release URLs")
  release<-a$url[1]
  b<-agn_fetch(day,"MT_release",release)
  links<-ag_index(b,release) |>filter(startsWith(url,"https://nso.gov.mt/"),endsWith(tolower(url),".xlsx"),
      str_detect(label,"^Table [34][.]")) |>mutate(tbl=substr(label,7,7))
  stopif(nrow(links)!=2||!setequal(links$tbl,c("3","4")),"NSO Malta tables changed")
  urls<-setNames(links$url,links$tbl)
  list(meta=meta,release=release,body=b,urls=urls,pages=imap(urls,~agn_fetch(day,paste0("MT_",.y),.x)))
}
mt_parse<-function(b,end,day){
  v<-read_annex(b$pages[["3"]]);w<-read_annex(b$pages[["4"]])
  stopif(!any(grepl("€000",v,fixed=TRUE))||!any(grepl("€000",w,fixed=TRUE))||
      !identical(unname(v[which(v[,2]=="GOV"),2:5]),c("GOV","BES","HES","Total"))||
      !any(grepl("Medical",w[,5],ignore.case=TRUE)),"Check Maltese table labels or units")
  i<-which(str_to_lower(v[,1])=="instruments and equipment")
  yy<-which(str_detect(v[,1],"^20[0-9]{2}$"))
  stopif(!length(i)||length(i)!=length(yy)||any(i<=yy),"NSO equipment table layout changed")
  q<-tibble(period=v[yy,1],gov=ag_num(v[i,2],"GOV"),bes=ag_num(v[i,3],"BES"),hes=ag_num(v[i,4],"HES"),
      total=ag_num(v[i,5],"ALL"))
  stopif(any(abs(q$total-q$bes-q$hes-q$gov)>.015),"Malta instrument sectors do not tie")
  codes<-w[,1];codes[!codes%in%c("GOV","HES","BES","Total")]<-NA_character_
  fields<-tibble(sector=codes,period=w[,2],medical=w[,5]) |>
      fill(sector) |>filter(sector%in%c("GOV","HES"),period%in%q$period) |>
      mutate(amount=ag_num(medical,"Medical")*1000)
  check_unique(fields,c("sector","period"))
  stopif(nrow(fields)!=2*nrow(q),"Missing Maltese medical field")
  assets<-q |>select(period,GOV=gov,HES=hes) |>pivot_longer(-period,names_to="sector",values_to="amt")
  da<-ag_base("MT","MT_EQUIP",assets$sector,assets$period,assets$amt*1000,assets$sector,link=b$urls[["3"]])
  dm<-ag_base("MT","MT_MED",fields$sector,fields$period,fields$amount,fields$sector,link=b$urls[["4"]])
  list(data=bind_rows(da,dm),files=bind_rows(ag_file("MT","NSO index",mt_info,b$meta,1),
       ag_file("MT","NSO release",b$release,b$body,1),ag_file("MT","Table 3",b$urls[["3"]],b$pages[["3"]],nrow(v)),
       ag_file("MT","Table 4",b$urls[["4"]],b$pages[["4"]],nrow(w))),
    audit=tibble(country="MT",group="NSO",published=nrow(v)+nrow(w),screen=nrow(da)+nrow(dm),excluded=NA_integer_,
       note="Higher education and government, all sources. Tables 3 and 4 in thousands of euros. May overlap Eurostat."))
}
el_parse<-function(b,end,day){
  z<-read_html(b,encoding="UTF-8")
  v<-xml_find_all(z,"//div[contains(@class,'axes-inpage-box')]")
  captions<-str_squish(xml_text(v))
  ord<-which(str_detect(captions,"institutional funding of R&D from the ordinary budget"))
  inv<-which(str_detect(captions,"from the Public Investment Program for R&D"))
  stopif(length(ord)!=1L||length(inv)!=1L,"Check the two EKT budget components.")
  index<-c(ord,inv)
  amt<-str_match(captions[index],"^([0-9.,]+) M€")[,2]
  year<-str_extract(captions[index],"20[0-9]{2}")
  stopif(anyNA(year)||n_distinct(year)!=1L||any(year>substr(day,1,4)),"Review the EKT release vintage.")
  g<-ag_base("EL",c("EL_ORD","EL_PIP"),c("Ordinary","Investment"),year,ag_num(sub(",",".",amt,fixed=TRUE),"EKT")*1e6,
      link=gr_info) |>mutate(status="Preliminary",scope=captions[index])
  list(data=g,files=ag_file("EL","EKT",gr_info,b,length(v)),
    audit=tibble(country="EL",group="EKT",published=length(v),screen=nrow(g),excluded=NA_integer_,
       note="Two separately labelled boxes only. Page headline and prose totals differ. Do not sum. Funding series break in 2023."))
}
ro_parse<-function(b,end,day){
  h<-read_html(b,encoding="UTF-8")
  tag<-clean(xml_text(xml_find_first(h,"//*[contains(@class,'instrumentTabSelected')]//a")))
  z<-xml_find_all(h,"//*[contains(@class,'instrumentIconFonduri')]")
  label<-str_squish(xml_text(z))
  stopif(length(z)!=1L||!str_detect(tag,"^PCE20[0-9]{2}$")||!grepl("Fonduri totale",label,fixed=TRUE),
        "Review the current Romanian exploratory research call")
  v<-str_match(label,"([0-9.]+) RON")[,2]
  amount<-ag_num(gsub(".","",v,fixed=TRUE),"PCE budget")
  stopif(!is.finite(amount)||amount<1e6,"Check PCE call budget units")
  g<-ag_base("RO","RO_PCE",tag,substr(tag,4L,7L),amount,link=ro_info) |>
      mutate(currency="RON",status="Call envelope",programme=tag)
  list(data=g,files=ag_file("RO","PCE",ro_info,b,1),
    audit=tibble(country="RO",group="PCE",published=1L,screen=1L,excluded=NA_integer_,
       note="Current exploratory research call. RON ceiling only, not awards or spending. No conversion using displayed EUR."))
}
