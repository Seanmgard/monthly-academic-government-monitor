# Write native DrawingML shapes, tables, and charts with embedded Excel sources.
# No local Office installation, Python runtime or external file links are required.
deck_powerpoint<-function(scene,ctx,path){
 stopif(length(scene)!=12,"Use the standard 12-page slide template.")
 work<-mkdir(tempfile());on.exit(unlink(work,recursive=TRUE),add=TRUE)
 utils::unzip("assets/widescreen.pptx",exdir=work)
 a<-paste0;esc<-escape_xml;s<-function(x)paste(x,collapse="")
 xml<-'<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
 dml<-"http://schemas.openxmlformats.org/drawingml/2006"
 rel<-"http://schemas.openxmlformats.org/officeDocument/2006/relationships"
 pml<-"http://schemas.openxmlformats.org/presentationml/2006/main"
 relns<-"http://schemas.openxmlformats.org/package/2006/relationships"
 header<-a('<Relationships xmlns="',relns,'">')
 relationship<-function(id,kind,where,external=FALSE)a('<Relationship Id="',id,'" Type="',rel,'/',kind,'" Target="',esc(where),'"',
   if(external)' TargetMode="External"' else '','/>')
 em<-function(x)sprintf("%.0f",x*12700)
 cent<-function(x)sprintf("%.0f",x*100)
 col<-function(hex)sub("#","",hex,fixed=TRUE)
 solid<-function(hex)a('<a:solidFill><a:srgbClr val="',col(hex),'"/></a:solidFill>')
 pos<-function(x,y,w,h,frame=FALSE){
  tag<-if(frame)"p:xfrm" else "a:xfrm"
  a('<',tag,'><a:off x="',em(x),'" y="',em(y),'"/><a:ext cx="',em(w),'" cy="',em(h),'"/></',tag,'>')
 }
 put<-function(name,body){
   fp<-file.path(work,name);mkdir(dirname(fp))
   writeBin(charToRaw(enc2utf8(a(xml,body))),fp)
 }
 fetch_local<-function(name){
   p<-file.path(work,name);rawToChar(readBin(p,"raw",n=file.size(p)))
 }
 ns<-function(id,name)a('<p:cNvPr id="',id,'" name="',esc(name),'"/>')
 none<-'<a:ln><a:noFill/></a:ln>'
 txt<-function(lines,sz,fg,bold,align,lead=NULL,link=""){
   # Manual line breaks preserve the PDF wrap while allowing line-level edits.
   just<-switch(align,left="l",center="ctr",right="r")
   pro<-a('<a:rPr lang="en-US" sz="',cent(sz),'" b="',if(bold)"1" else "0",'" dirty="0">',
     solid(fg),'<a:latin typeface="Arial"/>',if(nzchar(link))a('<a:hlinkClick r:id="',link,'"/>') else "",'</a:rPr>')
   spacing<-if(is.null(lead))"" else a('<a:lnSpc><a:spcPts val="',cent(lead),'"/></a:lnSpc>')
   run<-vapply(lines,function(w)a('<a:r>',pro,'<a:t>',esc(w),'</a:t></a:r>'),character(1))
   a('<a:p><a:pPr algn="',just,'">',spacing,'<a:spcBef><a:spcPts val="0"/></a:spcBef>',
     '<a:spcAft><a:spcPts val="0"/></a:spcAft><a:buNone/></a:pPr>',
     paste(run,collapse="<a:br/>"),'<a:endParaRPr lang="en-US" sz="',cent(sz),'"/></a:p>')
 }
 shape<-function(k,v,link=""){
  text<-v$kind=="text";h<-if(text)v$lead*length(v$text) else v$h
  y<-if(text)v$y-v$lead/2-.4 else v$y
  geom<-if(v$kind=="dot")"ellipse" else "rect"
  nvp<-if(nzchar(link))a('<p:cNvPr id="',k,'" name="',esc(v$name),'"><a:hlinkClick r:id="',link,'"/></p:cNvPr>') else ns(k,v$name)
  a('<p:sp><p:nvSpPr>',nvp,if(text)'<p:cNvSpPr txBox="1"/>' else '<p:cNvSpPr/>','<p:nvPr/></p:nvSpPr>',
     '<p:spPr>',pos(v$x,y,v$w,h),'<a:prstGeom prst="',geom,'"><a:avLst/></a:prstGeom>',
     if(text)'<a:noFill/>' else solid(v$fill),none,'</p:spPr>',
     if(text)a('<p:txBody><a:bodyPr wrap="none" lIns="0" tIns="0" rIns="0" bIns="0" anchor="ctr">',
       '<a:noAutofit/></a:bodyPr><a:lstStyle/>',txt(v$text,v$sz,v$fg,v$b,v$align,v$lead,""),'</p:txBody>') else "",
     '</p:sp>')
 }
 frame<-function(k,v,urn,body){
  a('<p:graphicFrame><p:nvGraphicFramePr>',ns(k,v$name),'<p:cNvGraphicFramePr><a:graphicFrameLocks noGrp="1"/></p:cNvGraphicFramePr><p:nvPr/>',
    '</p:nvGraphicFramePr>',pos(v$x,v$y,v$w,v$h,TRUE),'<a:graphic><a:graphicData uri="',dml,'/',urn,'">',body,
    '</a:graphicData></a:graphic></p:graphicFrame>')
 }
 table_shape<-function(k,v){
  t<-v$t
  edge<-function(id,fill=NULL,width=.5){
    if(is.null(fill))return(a('<a:ln',id,' w="0"><a:noFill/></a:ln',id,'>'))
    a('<a:ln',id,' w="',em(width),'">',solid(fill),'<a:prstDash val="solid"/></a:ln',id,'>')
  }
  cell<-function(i,j){
    u<-t$cells[[(i-1L)*t$nc+j]]
    tag<-if(u$skip)' hMerge="1"' else if(u$merge>1)a(' gridSpan="',u$merge,'"') else ""
    pad<-u$pad;marL<-if(u$align=="left")pad else 1
    marR<-if(u$align=="right")pad else 1
    divide<-if(t$kind=="nih"&&j==t$split+1)if(i<3)"#E0E4E7" else "#B0B6BC" else if(t$kind=="papers"&&i>1&&j==6)"#FFFFFF" else NULL
    a('<a:tc',tag,'><a:txBody><a:bodyPr wrap="none"/><a:lstStyle/>',
      txt(u$text,u$size,u$fg,u$b,u$align),'</a:txBody><a:tcPr marL="',em(marL),'" marR="',em(marR),'" marT="0" marB="0" anchor="ctr">',
      edge("L",divide,.65),edge("R"),edge("T"),edge("B",if(i==t$nr)dcol$rule else NULL,.65),
      solid(u$bg),'</a:tcPr></a:tc>')
  }
  grid<-s(a('<a:gridCol w="',em(t$widths),'"/>'))
  cells<-s(map_chr(seq_len(t$nr),function(i){
    a('<a:tr h="',em(t$heights[i]),'">',s(map_chr(seq_len(t$nc),~cell(i,.x))),'</a:tr>')
  }))
  frame(k,v,"table",a('<a:tbl><a:tblPr firstRow="0" bandRow="0"/><a:tblGrid>',grid,'</a:tblGrid>',cells,'</a:tbl>'))
 }
 chart_xml<-function(c,idx){
   n<-length(c$labels);line<-c$type=="line"
   pct<-grepl("%",c$fmt);div<-if(pct)100 else 1
   num<-function(q)sprintf("%.13g",q)
   fmt<-switch(c$fmt,"$0"='"$"#,##0',"$0.0"='"$"0.0',"€0"='"€"#,##0',"0%"="0%","#,##0")
   values<-c$values/div
   # A single embedded sheet per chart supports PowerPoint's Edit Data action.
   df<-data.frame(Category=c$labels,values,check.names=FALSE)
   names(df)<-c("Category",c$legend)
   dest<-file.path(mkdir(file.path(work,"ppt/embeddings")),a("Series",idx,".xlsx"))
   wb<-openxlsx::createWorkbook(creator="Academic and Government Monitor")
   openxlsx::addWorksheet(wb,"Series",gridLines=FALSE)
   openxlsx::writeData(wb,1,df,headerStyle=openxlsx::createStyle(fontColour="#FFFFFF",fgFill="#181A1D",textDecoration="bold"))
   openxlsx::setColWidths(wb,1,1:3,widths=c(24,28,28))
   sty<-openxlsx::createStyle(numFmt=if(pct)"0.0%" else if(grepl("[$€]",fmt))"#,##0.00" else "#,##0")
   openxlsx::addStyle(wb,1,sty,rows=2:(n+1),cols=2:3,gridExpand=TRUE)
   openxlsx::saveWorkbook(wb,dest,overwrite=TRUE)
   refs<-function(vals,ref,number=FALSE){
     kind<-if(number)"num" else "str"
     seq<-s(a('<c:pt idx="',seq_along(vals)-1L,'"><c:v>',esc(vals),'</c:v></c:pt>'))
     a('<c:',kind,'Ref><c:f>',ref,'</c:f><c:',kind,'Cache>',if(number)a('<c:formatCode>',esc(fmt),'</c:formatCode>') else "",
       '<c:ptCount val="',length(vals),'"/>',seq,'</c:',kind,'Cache></c:',kind,'Ref>')
   }
   cols<-c(if(line)dcol$line else dcol$earlier,dcol$bar)
   series<-function(i){
     x<-LETTERS[i+1];f<-cols[i]
     mark<-if(line)a('<c:spPr><a:ln w="',em(if(i==1)1.83 else 2.17),'">',solid(f),'<a:prstDash val="solid"/><a:round/></a:ln></c:spPr>',
       '<c:marker><c:symbol val="circle"/><c:size val="4"/><c:spPr>',solid(f),none,'</c:spPr></c:marker>') else
       a('<c:spPr>',solid(f),none,'</c:spPr><c:invertIfNegative val="0"/>')
     a('<c:ser><c:idx val="',i-1,'"/><c:order val="',i-1,'"/><c:tx>',refs(c$legend[i],a('Series!$',x,'$1')),'</c:tx>',mark,
        '<c:cat>',refs(c$labels,a("Series!$A$2:$A$",n+1)),'</c:cat><c:val>',
        refs(num(values[,i]),a('Series!$',x,'$2:$',x,'$',n+1),TRUE),'</c:val>',if(line)'<c:smooth val="0"/>' else "",'</c:ser>')
   }
   axes<-'<c:axId val="1301"/><c:axId val="1302"/>'
   seriesxml<-a(series(1),series(2))
   g<-if(line)a('<c:lineChart><c:grouping val="standard"/><c:varyColors val="0"/>',seriesxml,
     '<c:marker val="1"/><c:smooth val="0"/>',axes,'</c:lineChart>') else
     a('<c:barChart><c:barDir val="col"/><c:grouping val="clustered"/><c:varyColors val="0"/>',seriesxml,
       '<c:gapWidth val="',if(n>7)113 else if(n>4)144 else 212,'"/><c:overlap val="-2"/>',axes,'</c:barChart>')
   axisfont<-function(size)a('<c:txPr><a:bodyPr rot="0" wrap="none"/><a:lstStyle/><a:p><a:pPr><a:defRPr sz="',
      cent(size),'">',solid(dcol$axis),'<a:latin typeface="Arial"/></a:defRPr></a:pPr><a:endParaRPr lang="en-US"/></a:p></c:txPr>')
   catfont<-if(max(nchar(c$labels))>=10)9.2 else 10.1
   ticks<-'<c:majorTickMark val="none"/><c:minorTickMark val="none"/><c:tickLblPos val="low"/>'
   lo<-num(min(c$ticks)/div);hi<-num(max(c$ticks)/div);step<-num(diff(c$ticks)[1]/div)
   a('<c:chartSpace xmlns:c="',dml,'/chart" xmlns:a="',dml,'/main" xmlns:r="',rel,'"><c:date1904 val="0"/><c:lang val="en-US"/>',
     '<c:chart><c:autoTitleDeleted val="1"/><c:plotArea><c:layout/>',g,
     '<c:catAx><c:axId val="1301"/><c:scaling><c:orientation val="minMax"/></c:scaling><c:delete val="0"/>',
     '<c:axPos val="b"/>',ticks,'<c:spPr><a:ln w="7500">',solid("#959DA4"),'</a:ln></c:spPr>',axisfont(catfont),
     '<c:crossAx val="1302"/><c:crosses val="autoZero"/><c:auto val="1"/><c:lblAlgn val="ctr"/><c:lblOffset val="80"/>',
     '<c:tickLblSkip val="1"/><c:tickMarkSkip val="1"/><c:noMultiLvlLbl val="1"/></c:catAx>',
     '<c:valAx><c:axId val="1302"/><c:scaling><c:orientation val="minMax"/><c:max val="',hi,'"/><c:min val="',lo,
     '"/></c:scaling><c:delete val="0"/><c:axPos val="l"/><c:majorGridlines><c:spPr><a:ln w="6200">',
       solid(dcol$grid),'</a:ln></c:spPr></c:majorGridlines><c:numFmt formatCode="',esc(fmt),'" sourceLinked="0"/>',
     ticks,'<c:spPr>',none,'</c:spPr>',axisfont(9.6),'<c:crossAx val="1301"/><c:crosses val="autoZero"/>',
     '<c:crossBetween val="between"/><c:majorUnit val="',step,'"/></c:valAx>',
     '<c:spPr><a:noFill/>',none,'</c:spPr></c:plotArea><c:plotVisOnly val="1"/><c:dispBlanksAs val="gap"/></c:chart>',
     '<c:spPr><a:noFill/>',none,'</c:spPr><c:externalData r:id="rId1"><c:autoUpdate val="0"/></c:externalData></c:chartSpace>')
 }
 numcharts<-0L;types<-fetch_local("[Content_Types].xml")
 types<-sub('<Default Extension="xml"',a('<Default Extension="xlsx" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"/>',
        '<Default Extension="xml"'),types,fixed=TRUE)
 for(i in seq_along(scene)){
  page<-scene[[i]];v<-page$parts;res<-character()
  rr<-relationship("rId1","slideLayout","../slideLayouts/slideLayout7.xml")
  for(j in seq_along(v)){
   item<-v[[j]];id<-j+1L
   link<-""
   if(!is.null(item$url)&&nzchar(item$url)){
     link<-a("rId",id);rr<-a(rr,relationship(link,"hyperlink",item$url,TRUE))
   }
   if(item$kind=="chart"){
    numcharts<-numcharts+1L
    name<-a("chart",numcharts,".xml")
    put(a("ppt/charts/",name),chart_xml(item$t,numcharts))
    put(a("ppt/charts/_rels/",name,".rels"),a(header,relationship("rId1","package",a("../embeddings/Series",numcharts,".xlsx")),"</Relationships>"))
    types<-sub('</Types>',a('<Override PartName="/ppt/charts/',name,
      '" ContentType="application/vnd.openxmlformats-officedocument.drawingml.chart+xml"/></Types>'),types,fixed=TRUE)
    link<-a("rId",id);rr<-a(rr,relationship(link,"chart",a("../charts/",name)))
    txtobj<-frame(id,item,"chart",a('<c:chart xmlns:c="',dml,'/chart" r:id="',link,'"/>'))
   }else if(item$kind=="table")txtobj<-table_shape(id,item) else txtobj<-shape(id,item,link)
   res<-c(res,txtobj)
  }
  body<-a('<p:sld xmlns:a="',dml,'/main" xmlns:p="',pml,'" xmlns:r="',rel,'"><p:cSld name="',esc(page$title),'">',
    '<p:bg><p:bgPr><a:solidFill><a:srgbClr val="FFFFFF"/></a:solidFill><a:effectLst/></p:bgPr></p:bg>',
    '<p:spTree><p:nvGrpSpPr><p:cNvPr id="1" name=""/><p:cNvGrpSpPr/><p:nvPr/></p:nvGrpSpPr><p:grpSpPr/>',
    s(res),'</p:spTree></p:cSld><p:clrMapOvr><a:masterClrMapping/></p:clrMapOvr></p:sld>')
  put(a("ppt/slides/slide",i,".xml"),body)
  put(a("ppt/slides/_rels/slide",i,".xml.rels"),a(header,rr,"</Relationships>"))
 }
 writeBin(charToRaw(types),file.path(work,"[Content_Types].xml"))
 when<-a(max(ctx$asof,ctx$mention_asof),"T00:00:00Z")
 put("docProps/core.xml",a('<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" ',
   'xmlns:dc="http://purl.org/dc/elements/1.1/" xmlns:dcterms="http://purl.org/dc/terms/" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">',
   '<dc:title>',esc(paste(publication_title,dmonth(ctx$end,TRUE),sep=" - ")),'</dc:title><dc:creator>Life Science Tools and Pharma Services</dc:creator>',
   '<dcterms:created xsi:type="dcterms:W3CDTF">',when,'</dcterms:created><dcterms:modified xsi:type="dcterms:W3CDTF">',when,'</dcterms:modified></cp:coreProperties>'))
 path<-file.path(normalizePath(dirname(path)),basename(path))
 zip::zipr(path,files=list.files(work,recursive=TRUE,all.files=TRUE,no..=TRUE),root=work,mode="mirror",include_directories=FALSE)
 verify_office(path,"^ppt/(charts/chart|slides/slide)[0-9]+[.]xml$")
 invisible(path)
}
