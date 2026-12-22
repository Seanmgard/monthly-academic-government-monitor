# A small openxlsx skeleton supplies the native tables, styles and panes.
# Only the rows are streamed. This avoids building millions of cell objects
# in R, and uses the same dependencies as the existing EU workbook.
data_kind <- function(x,key) {
  if(key=="month")return("month")
  if(inherits(x,"Date"))return("date")
  if(is.logical(x))return("flag")
  if(is.character(x))return(if(key%in%c("pmid","appl_id","award_id","source","department"))"id" else "text")
  if(is.numeric(x)){
    if(key=="fy")return("year")
    if(grepl("_usd$|_eur$|_gbp$|^amount$",key))return("money")
    return("integer")
  }
  stop("Unexpected field type in ",key)
}
data_width <- function(key,kind){
  size<-c(grant_mentions=35,platform_owners=24,month=14,pmid=15,appl_id=16,in_panel=14,topics=34,named=28,named_tickers=19,
      watch_tickers=22,workflows=25,title=61,journal=35,first_author=24,first_affiliation=55,
      grant_ids=40,matched_cores=35,grant_agencies=33,mesh=46,doi=37,types=32,url=45,
      project=23,core=18,org=43,org_id=20,institute=14,org_class=34,activity=13,
      mechanism=15,technology=28,platform=25,opportunity=23,pi_ids=25,org_type=13,
      country=16,award_id=22,program=34,transaction=25,recipient=38,supplier=22,
      description=53,award_key=48,award_type=24,uei=19,department=17,source=23,
      institution=45,project_id=24,reference=22,programme=27,status=21,funder=27,
      reference_institute=30,series=20,measure=38,basis=30,sector=17,detail=25,
      country_name=19,funding=33,agency=42,corrections=25,category=22,flag=25,frequency=20,search_ids=18,issue_date=17)
  n<-if(key%in%names(size))unname(size[key]) else switch(kind,date=16,flag=13,money=21,integer=13,year=10,17)
  max(n,nchar(key)+6L)
}
data_skeleton <- function(tables,folder){
  w<-createWorkbook(creator="Monthly Academic and Government Monitor",title="Monitor data")
  modifyBaseFont(w,fontName="Calibri",fontSize=11,fontColour="#203341")
  palette<-c("#114663","#114663","#114663","#114663","#114663","#14635D","#14635D")
  styles<-list(month=createStyle(numFmt="mmm yyyy",fontColour="#164866",halign="center",valign="center"),
     date=createStyle(numFmt="yyyy-mm-dd",halign="center",valign="center"),
     text=createStyle(valign="center",halign="left",indent=1),
     id=createStyle(fontColour="#164866",valign="center",textDecoration="bold",halign="left",indent=1),
     flag=createStyle(halign="center",valign="center"),
     integer=createStyle(numFmt="#,##0",halign="right",valign="center",indent=1),
     year=createStyle(numFmt="0",halign="center",valign="center"),
     money=createStyle(numFmt='#,##0.00;[Red](#,##0.00);0.00',fontColour="#103E60",valign="center",halign="right",indent=1))
  for(i in seq_along(tables)){
    tab<-names(tables)[i]; x<-tables[[i]];k<-names(x)
    kind<-map2_chr(x,k,data_kind)
    widths<-map2_dbl(k,kind,data_width)
    headstyle<-createStyle(textDecoration="bold",fontColour="#FFFFFF",fontSize=11,
        fgFill=palette[i],valign="center",halign="left",indent=1)
    addWorksheet(w,tab,gridLines=FALSE,zoom=85,tabColour=palette[i],orientation="landscape")
    # A single blank styled row is replaced by the actual typed data.
    example<-as.data.frame(as.list(setNames(rep(NA_character_,length(k)),k)))
    writeDataTable(w,tab,example,tableName=data_names[[tab]],tableStyle="TableStyleLight2",
       withFilter=TRUE,headerStyle=headstyle,bandedRows=TRUE,keepNA=FALSE)
    setColWidths(w,tab,seq_along(k),widths)
    setRowHeights(w,tab,1,29)
    freezePane(w,tab,firstActiveRow=2,firstActiveCol=if(tab=="US monthly")2 else 3)
    for(v in unique(kind))addStyle(w,tab,styles[[v]],rows=2,cols=which(kind==v),gridExpand=TRUE)
  }
  template<-tempfile(fileext=".xlsx");on.exit(unlink(template))
  saveWorkbook(w,template,overwrite=TRUE)
  unzip(template,exdir=folder)
}
# Inline strings keep identifiers (including leading zeros) as text. Imported
# labels never become Excel formulas, even if they start with =, +, - or @.
safe_excel_text <- function(v) {
  v<-enc2utf8(v)
  if(anyNA(v))stop("Missing text must be emitted as an empty cell.")
  v<-stringi::stri_replace_all_regex(v,"[\u0001-\u0008\u000B\u000C\u000E-\u001F\uFFFE\uFFFF]"," ")
  # Escape literal XML-escape tokens so Excel displays the original text.
  v<-stringi::stri_replace_all_regex(v,"_([xX][0-9a-fA-F]{4}_)","_x005F_$1")
  v<-stringi::stri_replace_all_fixed(v,c("&","<",">"),c("&amp;","&lt;","&gt;"),vectorize_all=FALSE)
  v
}
excel_cell_values <- function(x) {
  if(is.character(x)){
    take<-which(!is.na(x)&nzchar(x)); out<-rep("",length(x))
    if(length(take)){
      v<-x[take]
      long<-which(nchar(v,type="bytes")>32767L)
      if(length(long))stopif(any(nchar(v[long])+stringi::stri_count_regex(v[long],"[\\x{10000}-\\x{10FFFF}]")>32767L),
                          "A source value exceeds Excel's cell length. No value has been truncated.")
      keep<-stringi::stri_detect_regex(v,"^\\s|\\s$")
      out[take]<-paste0(' t="inlineStr"><is><t',ifelse(keep,' xml:space="preserve"',''),'>',
                   safe_excel_text(v),'</t></is></c>')
    }
    return(out)
  }
  if(inherits(x,"Date"))x<-as.integer(x)+25569L
  if(is.logical(x))return(ifelse(is.na(x),"",ifelse(x,' t="b"><v>1</v></c>',' t="b"><v>0</v></c>')))
  stopif(any(is.infinite(x)|is.nan(x)),"Nonfinite numeric data. Review the source.")
  out<-rep("",length(x));take<-which(!is.na(x))
  if(length(take)){
    v<-x[take]
    vals<-if(is.integer(v)||all(v==trunc(v)))as.character(v) else sprintf("%.15g",v)
    out[take]<-paste0("><v>",vals,"</v></c>")
  }
  out
}
stream_cells <- function(file,x,styles,top,base,batch=6000L) {
  cc<-file(file,open="wb");on.exit(close(cc))
  emit<-function(y)writeBin(charToRaw(enc2utf8(y)),cc)
  emit(top)
  if(!nrow(x)){
    emit('<row r="2"/>');emit(base)
    return(invisible(NULL))
  }
  cols<-int2col(seq_along(x))
  starts<-paste0('<c r="',cols)
  mid<-paste0('" s="',styles,'"')
  for(i in seq.int(1L,nrow(x),by=batch)){
    ix<-seq.int(i,min(i+batch-1L,nrow(x)));rn<-as.character(ix+1L)
    cells<-lapply(seq_along(x),function(j){
      content<-excel_cell_values(x[[j]][ix])
      v<-paste0(starts[j],rn,mid[j],content)
      v[!nzchar(content)]<-""
      v
    })
    rows<-do.call(paste0,c(list('<row r="',rn,'">'),cells,list('</row>')))
    emit(paste0(rows,collapse=""))
  }
  emit(base)
}
expand_table <- function(root,i,x,name) {
  file<-file.path(root,"xl","worksheets",paste0("sheet",i,".xml"))
  relpath<-file.path(dirname(file),"_rels",paste0(basename(file),".rels"))
  rp<-read_xml(relpath)
  rels<-xml_children(rp)
  xml_remove(rels[grepl("/(drawing|vmlDrawing)$",xml_attr(rels,"Type"))])
  tableRel<-xml_find_first(rp,"//*[local-name()='Relationship' and contains(@Type,'/table')]")
  fn<-file.path(root,"xl","tables",basename(xml_attr(tableRel,"Target")))
  write_xml(rp,relpath,options="as_xml")
  doc<-read_xml(file)
  size<-paste0("A1:",int2col(ncol(x)),max(2L,nrow(x)+1L))
  change<-function(q,xpath,key,val)xml_set_attr(xml_find_first(q,xpath),key,val)
  change(doc,"//*[local-name()='dimension']","ref",size)
  change(doc,"//*[local-name()='sheetFormatPr']","defaultRowHeight","20")
  row<-xml_find_first(doc,"//*[local-name()='row' and @r='2']")
  st<-xml_attr(xml_children(row),"s")
  stopif(length(st)!=ncol(x)||anyNA(st),"Broken template styles in ",name)
  xml_remove(row)
  parts<-strsplit(as.character(doc,options="as_xml"),"</sheetData>",fixed=TRUE)[[1]]
  stopif(length(parts)!=2,"Invalid sheet body in ",name)
  t<-read_xml(fn)
  stopif(!identical(xml_attr(xml_find_all(t,"//*[local-name()='tableColumn']"),"name"),names(x)),
         "Column names changed in ",name)
  xml_set_attr(xml_root(t),"ref",size)
  xml_set_attr(xml_root(t),"name",name)
  xml_set_attr(xml_root(t),"displayName",name)
  change(t,"//*[local-name()='autoFilter']","ref",size)
  write_xml(t,fn,options="as_xml")
  stream_cells(file,x,st,parts[1],paste0("</sheetData>",parts[2]))
}
write_data_book <- function(tables,path) {
  old_options<-options(OutDec=".",scipen=0);on.exit(options(old_options),add=TRUE)
  stopif(!identical(names(tables),names(data_names)),"The full workbook requires all seven source tables.")
  root<-mkdir(tempfile());on.exit(unlink(root,recursive=TRUE),add=TRUE)
  data_skeleton(tables,root)
  for(i in seq_along(tables)){
    message("    ",names(tables)[i],"  ",format(nrow(tables[[i]]),big.mark=",",trim=TRUE)," rows")
    expand_table(root,i,tables[[i]],unname(data_names[i]))
  }
  path<-file.path(normalizePath(mkdir(dirname(path)),mustWork=TRUE),basename(path))
  zip::zipr(path,files=list.files(root,recursive=TRUE,all.files=TRUE,no..=TRUE),root=root,
            mode="mirror",include_directories=FALSE,compression_level=6)
  files<-unzip(path,list=TRUE)$Name
  stopif(sum(grepl("^xl/tables/table[0-9]+[.]xml$",files))!=length(tables)||
       any(grepl("^xl/(drawings|charts|externalLinks)/",files)),"Unexpected workbook parts.")
  invisible(path)
}

