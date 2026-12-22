# Small, self-contained Word package with editable paragraphs and embedded high-DPI figures.
escape_xml<-function(z) {
  y<-gsub("&","&amp;",z,fixed=TRUE)
  y<-gsub("<","&lt;",y,fixed=TRUE);y<-gsub(">","&gt;",y,fixed=TRUE)
  gsub('"',"&quot;",y,fixed=TRUE)
}
note_word<-function(ctx,path,art) {
  tmp<-mkdir(tempfile());on.exit(unlink(tmp,recursive=TRUE))
  save_part<-function(name,z) {
    f<-file.path(tmp,name);mkdir(dirname(f))
    bytes<-paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',z)
    writeBin(charToRaw(enc2utf8(bytes)),f)
  }
  wns<-"http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  ref<-"http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  dns<-"http://schemas.openxmlformats.org/drawingml/2006"
  rels<-function(xml)paste0('<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',xml,'</Relationships>')
  relation<-function(id,kind,target,external=FALSE)paste0('<Relationship Id="',id,'" Type="',ref,'/',kind,'" Target="',escape_xml(target),'"',if(external)' TargetMode="External"' else "",'/>')
  save_part("_rels/.rels",rels(relation("rIdDoc","officeDocument","word/document.xml")))
  save_part("[Content_Types].xml",paste0('<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/>',
    '<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>',
    '<Override PartName="/word/footer1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/></Types>'))
  links<-relation("rIdFoot","footer","footer1.xml")
  run<-function(z,sz=10.5,b=FALSE,col=ink,italic=FALSE,under=FALSE)paste0(
    '<w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial" w:eastAsia="Arial" w:cs="Arial"/>',
    if(b)'<w:b/>' else '',if(italic)'<w:i/>' else '',
    '<w:color w:val="',sub("#","",col),'"/><w:sz w:val="',round(2*sz),'"/>',
    if(under)'<w:u w:val="single"/>' else '',
    '</w:rPr><w:t xml:space="preserve">',escape_xml(z),'</w:t></w:r>')
  tab<-'<w:r><w:tab/></w:r>'
  para_word<-function(body,before=0,after=0,height=13.1,indent=0,tabs=0,
                      endtab=FALSE,border=FALSE,pg=FALSE,centre=FALSE){
    pos<-if(length(tabs)&&any(tabs!=0))paste0('<w:tabs>',paste0('<w:tab w:val="',if(endtab)"right" else "left",'" w:pos="',round(20*tabs),'"/>',collapse=""),'</w:tabs>') else ""
    paste0('<w:p><w:pPr><w:widowControl w:val="0"/>',
      if(pg)'<w:pageBreakBefore/>' else "",
      if(border)'<w:pBdr><w:bottom w:val="single" w:sz="4" w:space="4" w:color="9EA9B0"/></w:pBdr>' else "",
      pos,'<w:spacing w:before="',round(before*20),'" w:after="',round(after*20),'" w:line="',round(height*20),'" w:lineRule="exact"/>',
      if(indent>0)paste0('<w:ind w:left="',round(20*indent),'" w:hanging="',round(20*indent),'"/>') else '',
      if(centre)'<w:jc w:val="center"/>' else '',
      '</w:pPr>',body,'</w:p>')
  }
  pair<-function(a,b,...)para_word(paste0(a,tab,b),tabs=535,endtab=TRUE,...)
  bullet<-function(txt)para_word(paste0(run("•",10.5,TRUE),tab,run(txt,10.5)),after=4.5,indent=13,tabs=13)
  heads<-function(j)para_word(run(section_names[j],10.5,TRUE),before=7,after=3,height=13.5)
  doc<-paste0(pair(run(coverage_title,13),run(status_text(ctx),10,TRUE,if(ctx$reviewed)ink else red),height=17,after=2),
              para_word(run(publication_title,24.5,FALSE,red),height=31,after=5),
              pair(paste0('<w:hyperlink w:anchor="Figures">',run("US AND EUROPE   /   FIGURES 1–10",9,TRUE,ink,TRUE),'</w:hyperlink>'),
                   run(period_text(ctx),9,FALSE,muted),height=13,border=TRUE,after=4))
  t<-ctx$text
  doc<-paste0(doc,heads(1),para_word(run(t[1],11),height=14.2,after=4),heads(2),
      paste0(vapply(t[2:4],bullet,character(1)),collapse=""),heads(3),bullet(t[5]),heads(4))
  # True table for the right margin workbook callout. Cells remain editable.
  cell<-function(w,body,box=FALSE) {
    bdr<-if(box)paste0("<w:tcBorders>",paste0("<w:",c("top","left","bottom","right"),' w:val="single" w:sz="7" w:color="47515A"/>',collapse=""),"</w:tcBorders>") else ""
    margin<-if(box)165 else 0
    paste0('<w:tc><w:tcPr><w:tcW w:w="',w,'" w:type="dxa"/>',bdr,
      '<w:tcMar><w:left w:w="',margin,'" w:type="dxa"/><w:right w:w="',margin,'" w:type="dxa"/></w:tcMar><w:vAlign w:val="center"/></w:tcPr>',body,'</w:tc>')
  }
  doc<-paste0(doc,'<w:tbl><w:tblPr><w:tblW w:w="10720" w:type="dxa"/><w:tblLayout w:type="fixed"/></w:tblPr>',
     '<w:tblGrid><w:gridCol w:w="6960"/><w:gridCol w:w="320"/><w:gridCol w:w="3440"/></w:tblGrid><w:tr><w:trPr><w:cantSplit/></w:trPr>',
     cell(6960,paste0(bullet(t[6]),bullet(t[7]))),cell(320,'<w:p/>'),
     cell(3440,paste0(para_word(run("EXCEL BACKUP",9,TRUE,ink,TRUE),height=11.5,before=4,after=2),
             para_word(run(backup_text(ctx),9,FALSE,muted),height=11,after=4)),TRUE),
     '</w:tr></w:tbl>',heads(5),bullet(t[8]),bullet(t[9]),heads(6))
  for(i in 1:3) {
    f<-ctx$feature[i,]
    id<-paste0("rIdStudy",i)
    label<-run(f$lane,10,TRUE,navy,under=!is.na(f$url))
    if(!is.na(f$url)){
      links<-paste0(links,relation(id,"hyperlink",f$url,TRUE))
      label<-paste0('<w:hyperlink r:id="',id,'">',label,'</w:hyperlink>')
    }
    doc<-paste0(doc,para_word(paste0(run("•",10.5,TRUE),tab,label,tab,run(t[i+9])),
                                after=4.5,indent=98,tabs=c(13,98)))
  }
  doc<-paste0(doc,heads(7),bullet(t[13]),bullet(t[14]))
  for(k in 2:4){
    doc<-paste0(doc,pair(run(publication_title,10,TRUE),run(status_text(ctx),9.5,TRUE,muted),
                             height=13,border=TRUE,after=8,pg=TRUE))
    ids<-figure_ids(k);compact<-length(ids)==4L
    for(i in ids) {
      name<-paste0(chart_key(i),".png");file<-file.path("media",name)
      mkdir(file.path(tmp,"word","media"))
      stopif(!file.copy(file.path(art,if(compact)"print" else "png",name),file.path(tmp,"word",file)),"Missing figure for Word document")
      id<-paste0("rIdFigure",i);urlid<-paste0("rIdURL",i)
      links<-paste0(links,relation(id,"image",file),relation(urlid,"hyperlink",access_urls[ctx$meta$source_id[i]],TRUE))
      cx<-round(535*12700);cy<-round(cx*(fh+8-shorten(compact))/(fw+8));label<-escape_xml(ctx$meta$figure_name[i])
      shape<-paste0('<w:r><w:rPr><w:sz w:val="2"/></w:rPr><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0">',
         '<wp:extent cx="',cx,'" cy="',cy,'"/><wp:docPr id="',i,'" name="Figure ',i,'" descr="',label,'">',
         '<a:hlinkClick r:id="',urlid,'"/></wp:docPr><wp:cNvGraphicFramePr><a:graphicFrameLocks noChangeAspect="1"/></wp:cNvGraphicFramePr>',
         '<a:graphic><a:graphicData uri="',dns,'/picture"><pic:pic><pic:nvPicPr><pic:cNvPr id="',i,'" name="',name,'"/>',
         '<pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="',id,'"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>',
         '<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="',cx,'" cy="',cy,'"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr>',
         '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>')
      if(i==1)shape<-paste0('<w:bookmarkStart w:id="1" w:name="Figures"/>',shape,'<w:bookmarkEnd w:id="1"/>')
      doc<-paste0(doc,'<w:p><w:pPr><w:spacing w:before="0" w:after="',if(i==tail(ids,1))"0" else if(compact)"90" else "190",
                     '" w:line="240" w:lineRule="auto"/><w:jc w:val="center"/><w:rPr><w:sz w:val="2"/></w:rPr></w:pPr>',
                     shape,'</w:p>')
    }
  }
  save_part("word/_rels/document.xml.rels",rels(links))
  foot<-paste0('<w:ftr xmlns:w="',wns,'">',pair(run(paste("Data through",daylabel(last_day(ctx$end)),"    /    Prepared",daylabel(ctx$asof)),8,FALSE,muted),
        paste0('<w:fldSimple w:instr="PAGE">',run("1",8,TRUE),'</w:fldSimple>',run("   /   4",8,TRUE)),height=11),'</w:ftr>')
  save_part("word/footer1.xml",foot)
  sect<-paste0('<w:sectPr><w:footerReference w:type="default" r:id="rIdFoot"/>',
        '<w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="675" w:right="760" w:bottom="800" w:left="760" w:header="350" w:footer="425" w:gutter="0"/></w:sectPr>')
  save_part("word/document.xml",paste0('<w:document xmlns:w="',wns,'" xmlns:r="',ref,'" xmlns:wp="',dns,'/wordprocessingDrawing" xmlns:a="',dns,'/main" xmlns:pic="',dns,'/picture">',
      '<w:body>',doc,sect,'</w:body></w:document>'))
  path<-file.path(normalizePath(dirname(path)),basename(path))
  zip::zipr(path,files=list.files(tmp,recursive=TRUE,all.files=TRUE,no..=TRUE),root=tmp,mode="mirror",include_directories=FALSE)
  verify_office(path,"^word/(document|footer1)[.]xml$")
  invisible(path)
}
