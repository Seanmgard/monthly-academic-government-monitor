# Editable Excel charts. All referenced cells and cached points come from eu_chart_inputs.
eu_chart_xml<-function(g,k){
  num<-function(x)sprintf("%.15g",x)
  tags<-function(v)paste0('<c:pt idx="',seq_along(v)-1L,'"><c:v>',v,'</c:v></c:pt>',collapse="")
  h<-c(5L,45L)[k];n<-nrow(g);isline<-k==1L
  f<-function(letter,head=FALSE){
    start<-paste0("'EU charts'!$",letter,"$")
    if(head)paste0(start,h) else paste0(start,h+1,":$",letter,"$",h+n)
  }
  ss<-map_chr(1:2,function(j){
    x<-c("B","C")[j]
    colour<-if(j==1)"114B70" else if(isline)"B53027" else "39877F"
    fill<-paste0('<a:solidFill><a:srgbClr val="',colour,'"/></a:solidFill>')
    paste0('<c:ser><c:idx val="',j-1,'"/><c:order val="',j-1,'"/>',
       '<c:tx><c:strRef><c:f>',f(x,TRUE),'</c:f><c:strCache><c:ptCount val="1"/>',tags(names(g)[j+1]),'</c:strCache></c:strRef></c:tx>',
       if(isline)paste0('<c:spPr><a:ln w="25400">',fill,'</a:ln></c:spPr><c:marker><c:symbol val="none"/></c:marker>') else
          paste0('<c:spPr>',fill,'<a:ln><a:noFill/></a:ln></c:spPr>'),
       '<c:cat><c:strRef><c:f>',f("A"),'</c:f><c:strCache><c:ptCount val="',n,'"/>',tags(g[[1]]),'</c:strCache></c:strRef></c:cat>',
       '<c:val><c:numRef><c:f>',f(x),'</c:f><c:numCache><c:formatCode>0.00</c:formatCode><c:ptCount val="',n,'"/>',
          tags(num(g[[j+1]])),'</c:numCache></c:numRef></c:val>',if(isline)'<c:smooth val="0"/>' else '', '</c:ser>')
  })
  typo<-function(size)paste0('<c:txPr><a:bodyPr/><a:lstStyle/><a:p><a:pPr><a:defRPr sz="',size,
          '"><a:solidFill><a:srgbClr val="334452"/></a:solidFill><a:latin typeface="Calibri"/></a:defRPr></a:pPr><a:endParaRPr lang="en-US"/></a:p></c:txPr>')
  title<-if(isline)"Horizon Health   /   Rolling 12 months, €M" else "Research projects   /   Cumulative cost, €B"
  paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main">',
    '<c:lang val="en-US"/><c:chart><c:title><c:tx><c:rich><a:bodyPr/><a:lstStyle/><a:p><a:r><a:rPr sz="1330" b="1"><a:solidFill><a:srgbClr val="1C2127"/></a:solidFill><a:latin typeface="Calibri"/></a:rPr><a:t>',
    title,'</a:t></a:r></a:p></c:rich></c:tx><c:overlay val="0"/></c:title><c:plotArea><c:layout/>',
    if(isline)'<c:lineChart><c:grouping val="standard"/>' else '<c:barChart><c:barDir val="col"/><c:grouping val="clustered"/>',
    '<c:varyColors val="0"/>',paste0(ss,collapse=""),
    if(!isline)'<c:gapWidth val="65"/><c:overlap val="0"/>' else '',
    '<c:axId val="100"/><c:axId val="101"/>',if(isline)'</c:lineChart>' else '</c:barChart>',
    '<c:catAx><c:axId val="100"/><c:scaling><c:orientation val="minMax"/></c:scaling><c:delete val="0"/><c:axPos val="b"/>',
    '<c:majorTickMark val="none"/><c:minorTickMark val="none"/><c:tickLblPos val="low"/>',typo(900),
    '<c:crossAx val="101"/><c:crosses val="autoZero"/><c:auto val="1"/><c:lblAlgn val="ctr"/><c:lblOffset val="100"/><c:tickLblSkip val="',if(isline)"6" else "1",'"/></c:catAx>',
    '<c:valAx><c:axId val="101"/><c:scaling><c:orientation val="minMax"/><c:min val="0"/></c:scaling><c:delete val="0"/><c:axPos val="l"/>',
    '<c:majorGridlines><c:spPr><a:ln w="8500"><a:solidFill><a:srgbClr val="DFE6EA"/></a:solidFill></a:ln></c:spPr></c:majorGridlines>',
    '<c:numFmt formatCode="#,##0" sourceLinked="0"/><c:majorTickMark val="none"/><c:minorTickMark val="none"/><c:tickLblPos val="nextTo"/>',typo(900),
    '<c:crossAx val="100"/><c:crosses val="autoZero"/><c:crossBetween val="',if(isline)"midCat" else "between",'"/></c:valAx>',
    '</c:plotArea><c:legend><c:legendPos val="b"/><c:layout/><c:overlay val="0"/>',typo(1000),
    '</c:legend><c:plotVisOnly val="1"/><c:dispBlanksAs val="gap"/></c:chart><c:spPr><a:noFill/><a:ln><a:noFill/></a:ln></c:spPr></c:chartSpace>')
}
inject_eu_charts<-function(folder,ctx,j){
   p<-function(...)file.path(folder,...)
   types<-"http://schemas.openxmlformats.org/officeDocument/2006/relationships"
   rels<-"http://schemas.openxmlformats.org/package/2006/relationships"
   drawing<-"http://schemas.openxmlformats.org/drawingml/2006/"
   main<-"application/vnd.openxmlformats-officedocument.drawing"
   add<-function(f,txt)writeBin(charToRaw(enc2utf8(txt)),f)
   patch<-function(f,last,txt){
     s<-rawToChar(readBin(f,"raw",file.size(f)))
     stopif(!grepl(last,s,fixed=TRUE),"Missing workbook component at ",f)
     add(f,sub(last,paste0(txt,last),s,fixed=TRUE))
   }
   mkdir(p("xl","charts"));mkdir(p("xl","drawings","_rels"))
   g<-eu_chart_inputs(ctx)
   for(i in 1:2)add(p("xl","charts",paste0("chart",i,".xml")),eu_chart_xml(g[[i]],i))
   rect<-function(tag,col,row)paste0('<xdr:',tag,'><xdr:col>',col,'</xdr:col><xdr:colOff>58000</xdr:colOff>',
           '<xdr:row>',row,'</xdr:row><xdr:rowOff>35000</xdr:rowOff></xdr:',tag,'>')
   anchors<-map_chr(1:2,function(i)paste0('<xdr:twoCellAnchor>',rect("from",3,c(4,23)[i]),rect("to",10,c(21,41)[i]),
       '<xdr:graphicFrame macro=""><xdr:nvGraphicFramePr><xdr:cNvPr id="',i+1,'" name="Research funding ',i,'"/><xdr:cNvGraphicFramePr/></xdr:nvGraphicFramePr>',
       '<xdr:xfrm><a:off x="0" y="0"/><a:ext cx="0" cy="0"/></xdr:xfrm><a:graphic><a:graphicData uri="',drawing,'chart">',
       '<c:chart xmlns:c="',drawing,'chart" xmlns:r="',types,'" r:id="rId',i,'"/></a:graphicData></a:graphic></xdr:graphicFrame><xdr:clientData/></xdr:twoCellAnchor>'))
   add(p("xl","drawings","drawing1.xml"),paste0('<xdr:wsDr xmlns:xdr="',drawing,'spreadsheetDrawing" xmlns:a="',drawing,'main">',paste(anchors,collapse=""),'</xdr:wsDr>'))
   relationship<-function(id,kind,target)paste0('<Relationship Id="rId',id,'" Type="',types,'/',kind,'" Target="',target,'"/>',collapse="")
   rel<-function(text)paste0('<Relationships xmlns="',rels,'">',text,'</Relationships>')
   add(p("xl","drawings","_rels","drawing1.xml.rels"),rel(relationship(1:2,"chart",paste0("../charts/chart",1:2,".xml"))))
   link<-relationship("Research","drawing","../drawings/drawing1.xml")
   f<-p("xl","worksheets","_rels",paste0("sheet",j,".xml.rels"))
   if(file.exists(f))patch(f,"</Relationships>",link) else add(f,rel(link))
   patch(p("xl","worksheets",paste0("sheet",j,".xml")),"</worksheet>",paste0('<drawing xmlns:r="',types,'" r:id="rIdResearch"/>'))
   patch(p("[Content_Types].xml"),"</Types>",paste0('<Override PartName="/xl/drawings/drawing1.xml" ContentType="',main,'+xml"/>',
      paste0('<Override PartName="/xl/charts/chart',1:2,'.xml" ContentType="',main,'.chart+xml"/>',collapse="")))
   invisible(NULL)
}
