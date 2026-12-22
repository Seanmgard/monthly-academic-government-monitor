suppressPackageStartupMessages(library(openxlsx))
# All calculations come from the versioned R model. No volatile external workbook links.
review_book<-function(ctx,z,path,eu_only=TRUE) {
  stopif(!isTRUE(eu_only),"This renderer is reserved for the standalone EU workbook.")
  w<-createWorkbook(creator="Life Science Tools and Pharma Services",title="Academic & Government Monitor")
  modifyBaseFont(w,fontName="Calibri",fontSize=11,fontColour=ink)
  title<-createStyle(fontSize=18,fontColour=white,textDecoration="bold",fgFill=ink,valign="center",indent=1)
  intro<-createStyle(fontSize=10,fontColour=ink,fgFill=pale,valign="center",wrapText=TRUE,indent=1)
  bar<-createStyle(fontColour=white,textDecoration="bold",fgFill=aqua,fontSize=10,wrapText=TRUE,valign="center",indent=1)
  block<-createStyle(fontColour=ink,fgFill="#DCE9EE",textDecoration="bold",fontSize=11,valign="center",indent=1)
  nums<-createStyle(numFmt='#,##0;[Red](#,##0);0',valign="center")
  amt<-createStyle(numFmt='"$"#,##0.00;[Red]("$"#,##0.00);"$"0.00',valign="center")
  rate<-createStyle(numFmt='0.0%;[Red](0.0%);0.0%',valign="center")
  wrap<-createStyle(wrapText=TRUE,valign="center")
  textstyle<-createStyle(valign="center",fontColour=ink,fontSize=10)
  linkstyle<-createStyle(fontColour=slate,fontSize=10,textDecoration="underline",valign="center")
  emph<-createStyle(fontColour=aqua,textDecoration="bold",valign="center")
  good<-createStyle(fontColour=aqua,fgFill=pale,textDecoration="bold",valign="center")
  amberstyle<-createStyle(fontColour=rust,fgFill="#FAEEE4",textDecoration="bold",valign="center")
  setup<-function(tab,name,desc,widths,col=aqua,freeze=1,filterrow=4) {
    layout<-if(tab%in%c("Takeaways","Charts"))"portrait" else "landscape"
    addWorksheet(w,tab,gridLines=FALSE,tabColour=col,zoom=85,
       footer=c("Research",tab,"&P"),orientation=layout)
    last<-if(tab%in%c("Takeaways","Charts","Chart data","Europe","Health institutes","Index","EU27 view","EU charts"))length(widths) else max(2,min(length(widths),which(cumsum(widths)>=115)[1],na.rm=TRUE))
    setColWidths(w,tab,cols=seq_along(widths),widths=widths)
    for(r in 1:2){
      mergeCells(w,tab,cols=1:last,rows=r)
      writeData(w,tab,if(r==1)name else desc,startRow=r)
      addStyle(w,tab,if(r==1)title else intro,r,1:last,gridExpand=TRUE)
    }
    setRowHeights(w,tab,1:4,c(37,43,7,31))
    freezePane(w,tab,firstActiveRow=filterrow+1,firstActiveCol=freeze+1)
    pageSetup(w,tab,orientation=layout,fitToWidth=1,fitToHeight=if(tab%in%c("Takeaways","Europe","Health institutes","Index","EU27 view","EU charts"))1 else 0,
       printTitleRows=1:filterrow,top=.42,left=.27,right=.27,bottom=.45)
    # openxlsx 4.2.9 writes two worksheet roots when both tab color and fit-to-page
    # are set. Keep both controls in the same sheetPr element if this version splits it.
    item<-w$worksheets[[length(w$worksheets)]]
    props<-item$sheetPr
    if(length(props)==2 && startsWith(props[1],"<sheetPr>") && startsWith(props[2],"<pageSetUpPr"))
      item$sheetPr<-sub("</sheetPr>",paste0(props[2],"</sheetPr>"),props[1],fixed=TRUE)
  }
  suggest<-function(key) {
    if(grepl("url",tolower(key)))return(17)
    if(key%in%c("pmid","fy","ID","month","edat","action","date","appl_id","index","rank","line","Order","Scope","mri","tier","window","agency","score"))return(14)
    if(key%in%c("title","items","description","item","query","translated","Use","service","check","Question","Caveat","Evidence","comments","topics","first_affiliation","mesh"))return(58)
    if(key%in%c("recip","org","recipient","Source","institution","journal","named","first_author","watch_tickers","program","award_id","grant_id","technology","supplier","agency_ic","Workflow","workflow","Topic","Label","platform","project","core","vendor","agency_name","format","reason","status","read_first"))return(29)
    if(key%in%c("po","url","issue_date","epub","type","in_panel","preprint","featured","shortlist"))return(16)
    max(17,nchar(key)+3)
  }
  style_cols<-function(tab,x,r0) {
    if(!nrow(x))return(invisible(NULL))
    rr<-seq_len(nrow(x))+r0
    numeric_idx<-which(vapply(x,is.numeric,logical(1)))
    if(length(numeric_idx))for(j in numeric_idx) {
      key<-names(x)[j]
      st<-if(key%in%c("year","call_year","lfi_year","plf_year","prior_year","herd_year","mix_year","fy","base_fy","prior_fy","now_fy","s10_fy","line_code_nbr"))createStyle(numFmt="0") else
        if(key=="per_100k")createStyle(numFmt="0.0") else
        if(grepl("yoy|share|pct_up|^change$|change_ratio|growth|decimal|gap_vs",key))rate else
        if(grepl("eur",key))createStyle(numFmt='"€"#,##0.00;[Red]("€"#,##0.00);"€"0.00') else
        if(grepl("gbp",key))createStyle(numFmt='"£"#,##0.00;[Red]("£"#,##0.00);"£"0.00') else
        if(tab%in%c("Breadth","Top 50")&&key%in%c("current","prior"))amt else
        if(grepl("usd|outlays|dollar|amount|obligat|positive|negative|api_net|rebuild|unallocated|price|gross|fytd|^direct$|^indirect$|^mean_grant$|^net$|^non_myf|^awards$|^awards_3m$|^HHS$|^VA$|academic|total_us|^equipment$|^consumables$|^service$|^average$|^unclassified$",key))amt else nums
      addStyle(w,tab,st,rr,j,gridExpand=TRUE,stack=TRUE)
    }
  }
  table_n<-0L
  tabwrite<-function(tab,x,name,desc,col=aqua,widths=NULL,freeze=1,height=22,wrapkeys=NULL) {
    z<-as.data.frame(x)
    if(!nrow(z)){z<-data.frame(status="No matching records in this window.");widths<-c(109,22)}
    if(is.null(widths))widths<-unname(vapply(names(z),suggest,numeric(1)))
    if(length(widths)==1)widths<-c(100,22)
    setup(tab,name,desc,widths,col,freeze)
    table_n<<-table_n+1L
    ilink<-which(tolower(names(z))=="url")
    if(length(ilink)==1L&&all(grepl("^https://",z[[ilink]]))){
      # Keep cells short even when the underlying public report URL is long.
      links<-as.character(z[[ilink]]);names(links)<-rep("Open source",nrow(z))
      class(links)<-"hyperlink";z[[ilink]]<-links
    }
    writeDataTable(w,tab,z,startRow=4,tableName=paste0("PanelTable",table_n),tableStyle="TableStyleLight1",withFilter=TRUE,
          headerStyle=bar,bandedRows=TRUE,keepNA=FALSE)
    rr<-4+seq_len(nrow(z))
    setRowHeights(w,tab,rr,height)
    addStyle(w,tab,textstyle,rr,seq_along(z),gridExpand=TRUE,stack=TRUE)
    if(length(ilink))addStyle(w,tab,linkstyle,rr,ilink,gridExpand=TRUE,stack=TRUE)
    addStyle(w,tab,emph,rr,1,gridExpand=TRUE,stack=TRUE)
    style_cols(tab,z,4)
    wr<-which(names(z)%in%wrapkeys)
    if(length(wr))addStyle(w,tab,wrap,rr,wr,gridExpand=TRUE,stack=TRUE)
  }

  # The standalone EU workbook keeps its existing navigation and charts.
  label<-createStyle(fontColour=ink,textDecoration="bold",valign="center",wrapText=TRUE,fontSize=10,indent=1)
  blue<-createStyle(fgFill="#EAF4FC",fontColour="#0A5187",fontSize=11,wrapText=TRUE,valign="center",indent=1)
  helper<-createStyle(fgFill="#F3F5F7",fontColour=muted,valign="center",fontSize=10,wrapText=TRUE,indent=1)
  centre<-createStyle(fontColour=ink,halign="center",valign="center",fontSize=10)
  line<-createStyle(border="Bottom",borderStyle="thin",borderColour="#DAE1E5")
  topline<-createStyle(fgFill="#232C33",fontColour=white,textDecoration="bold",fontSize=12,valign="center",indent=1)
  sheetline<-function(tab,row,cols,text,style){
    if(length(cols)>1)mergeCells(w,tab,cols=cols,rows=row)
    writeData(w,tab,as.character(text),startRow=row,startCol=min(cols),colNames=FALSE)
    addStyle(w,tab,style,row,cols,gridExpand=TRUE)
  }
  textcell<-function(tab,row,col,x,style){
    writeData(w,tab,unname(x),startRow=row,startCol=col,colNames=FALSE)
    addStyle(w,tab,style,row,col,gridExpand=TRUE)
  }
  headrow<-function(tab,row,col,v){
    writeData(w,tab,t(as.character(v)),startRow=row,startCol=col,colNames=FALSE)
    addStyle(w,tab,bar,row,col:(col+length(v)-1),gridExpand=TRUE)
  }
    eu_sheets(ctx,z,tabwrite,w,setup,headrow,textcell,sheetline,helper,block,TRUE)
    eu_chart_tab(ctx,w,setup,headrow,textcell,sheetline,helper,block)
    jumps<-eu_book_index(ctx,w,setup,headrow,textcell,sheetline,helper,block)
    saveWorkbook(w,path,overwrite=TRUE)
    finish_xlsx(path,ctx,jumps,names(w),TRUE)
    verify_office(path,"^xl/(workbook|charts/chart[0-9]+|worksheets/sheet1)[.]xml$")
    return(invisible(path))
}

verify_office<-function(f,pattern) {
  members<-unzip(f,list=TRUE)
  ix<-which(grepl(pattern,members$Name))
  stopif(!length(ix),"Missing Office document parts")
  for(i in ix){
    con<-unz(f,members$Name[i],"rb")
    raw<-readBin(con,"raw",n=members$Length[i]);close(con)
    invisible(xml2::read_xml(raw,options=c("NONET","HUGE")))
  }
  invisible(TRUE)
}
# Some openxlsx builds emit unreferenced drawing relationships even on sheets with
# no drawings. Remove only those without a target. Set the used range for streaming readers.
finish_xlsx<-function(f,ctx,jumps,tab_names,eu_only=FALSE) {
  tmp<-mkdir(tempfile());on.exit(unlink(tmp,recursive=TRUE))
  unzip(f,exdir=tmp)
  rels<-list.files(file.path(tmp,"xl","worksheets","_rels"),pattern="[.]rels$",full.names=TRUE)
  for(r in rels) {
    doc<-read_xml(r)
    links<-xml_find_all(doc,"//*[local-name()='Relationship']")
    draws<-links[grepl("/(drawing|vmlDrawing)$",xml_attr(links,"Type"))]
    if(length(draws)){
      bad<-draws[!file.exists(file.path(dirname(dirname(r)),xml_attr(draws,"Target")))]
      if(length(bad)){xml_remove(bad);if(!length(xml_children(xml_root(doc))))unlink(r) else write_xml(doc,r,options="as_xml")}
    }
  }
  shared<-file.path(tmp,"xl","sharedStrings.xml")
  if(file.exists(shared)) {
    words<-read_xml(shared,options=c("NONET","HUGE"))
    urls<-xml_find_all(words,"//*[local-name()='t' and starts-with(text(),'https://')]")
    if(length(urls))xml_text(urls)<-"Open source"
    write_xml(words,shared,options="as_xml")
  }
  sheets<-list.files(file.path(tmp,"xl","worksheets"),pattern="^sheet[0-9]+[.]xml$",full.names=TRUE)
  for(file in sheets){
    doc<-read_xml(file,options=c("NONET","HUGE"))
    dim<-xml_find_first(doc,"//*[local-name()='dimension']")
    refs<-xml_attr(xml_find_all(doc,"//*[local-name()='c']"),"r")
    if(length(refs)&&!inherits(dim,"xml_missing")) {
      c<-max(openxlsx::col2int(unique(sub("[0-9]+$","",refs))))
      n<-max(as.integer(sub("^[A-Z]+","",refs)))
      xml_set_attr(dim,"ref",paste0("A1:",openxlsx::int2col(c),n))
      tab<-tab_names[as.integer(gsub("[^0-9]","",basename(file)))]
      book_nav_xml(doc,jumps[[tab]])
      if(tab=="EU27 view")eu_view_xml(doc,ctx)
      write_xml(doc,file,options="as_xml")
    }
  }
  inject_eu_charts(tmp,ctx,match("EU charts",tab_names))
  new<-tempfile(fileext=".xlsx");on.exit(unlink(new),add=TRUE)
  zip::zipr(new,files=list.files(tmp,recursive=TRUE,all.files=TRUE,no..=TRUE),root=tmp,mode="mirror",include_directories=FALSE)
  stopif(!file.copy(new,f,overwrite=TRUE),"Could not finalize Excel file")
}


book_nav_xml<-function(doc,targets) {
  if(!length(targets))return(invisible(NULL))
  container<-xml_find_first(doc,"/*/*[local-name()='hyperlinks']")
  if(inherits(container,"xml_missing")){
    after<-xml_find_first(doc,"/*/*[local-name()='pageMargins']")
    container<-xml_add_sibling(after,"hyperlinks",.where="before")
  }
  for(addr in names(targets)){
     target<-targets[[addr]]
     xml_add_child(container,"hyperlink",ref=addr,location=paste0("'",target,"'!A1"),tooltip=paste("Open",target))
  }
  invisible(NULL)
}
