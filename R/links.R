# Add standard PDF URI links, navigation, metadata and page bookmarks without Python.
# Operates only on the monitor's own unencrypted, fixed-size cairo PDF after qpdf normalization.
pdf_links<-function(f,links,title,chapters=c("Takeaways","1-3  NIH and PubMed","4-6  Grants and instruments","7-10  Lab contracts, publications and Europe"),page_height=792) {
  tmp<-tempfile(fileext=".pdf");on.exit(unlink(tmp),add=TRUE)
  qpdf::pdf_subset(f,pages=seq_along(chapters),output=tmp)
  raw<-readBin(tmp,"raw",n=file.size(tmp))
  tailtext<-rawToChar(tail(raw,min(150,length(raw))))
  start<-as.integer(str_match(tailtext,"startxref\\s+([0-9]+)")[,2])
  footer<-rawToChar(raw[(start+1):length(raw)])
  root<-as.integer(str_match(footer,"/Root\\s+(\\d+) 0 R")[,2])
  ix<-str_match(footer,"^xref\\s+0\\s+(\\d+)")[,2]
  stopif(is.na(ix)||is.na(root),"Update qpdf to generate a standard cross-reference table.")
  ix<-as.integer(ix)
  ofs<-as.integer(str_match_all(footer,"(\\d{10}) 00000 n")[[1]][,2])
  stopif(length(ofs)!=ix-1L||is.unsorted(ofs),"qpdf object numbering changed")
  header<-raw[seq_len(ofs[1])]
  objects<-map(seq_along(ofs),function(i)raw[seq.int(ofs[i]+1L,c(ofs,start)[i+1L])])
  find_refs<-function(raw,key)as.integer(str_match(rawToChar(raw),paste0("/",key,"\\s+(\\d+) 0 R"))[,2])
  catalog<-objects[[root]]
  par<-objects[[find_refs(catalog,"Pages")]]
  kids<-str_match(rawToChar(par),"/Kids\\s*\\[([^]]+)\\]")[,2]
  page_ids<-as.integer(str_match_all(kids,"(\\d+) 0 R")[[1]][,2])
  stopif(length(page_ids)!=length(chapters),"Unexpected generated document page tree.")
  addobj<-function(s) {
    id<-length(objects)+1L
    objects[[id]]<<-charToRaw(paste0(id," 0 obj\n",s,"\nendobj\n"))
    id
  }
  addfield<-function(k,what){
    z<-rawToChar(objects[[k]])
    stopif(!grepl("<<",z),"PDF dictionary missing")
    objects[[k]]<<-charToRaw(sub("<<",paste0("<< ",what," "),z,fixed=TRUE))
  }
  ref<-function(n)paste(n,"0 R")
  quote_pdf<-function(s)paste0("(",gsub("[()\\\\]"," ",iconv(s,"UTF-8","ASCII//TRANSLIT",sub=" ")) ,")")
  dest<-function(k)paste0("[",ref(page_ids[k])," /Fit]")
  for(pg in seq_along(page_ids)){
    lnks<-keep(links,~.x$page==pg)
    if(!length(lnks))next
    ids<-map_int(lnks,function(x) {
      rc<-x$rect
      act<-if(is.numeric(x$to))paste0("/Dest ",dest(x$to)) else {
        stopif(!startsWith(x$to,"https://")||grepl("[()\\\\]",x$to),"Invalid PDF source link")
        paste0("/A << /S /URI /URI (",x$to,") >>")
      }
      box<-paste(sprintf("%.2f",c(rc[1],page_height-rc[4],rc[3],page_height-rc[2])),collapse=" ")
      addobj(paste0("<< /Type /Annot /Subtype /Link /Rect [",box,"] /Border [0 0 0] ",act," >>"))
    })
    addfield(page_ids[pg],paste0("/Annots [",paste(ref(ids),collapse=" "),"]"))
  }
  n<-length(chapters);out<-length(objects)+1L
  addobj(paste0("<< /Type /Outlines /First ",ref(out+1L)," /Last ",ref(out+n)," /Count ",n," >>"))
  for(i in seq_len(n)){
    addobj(paste0("<< /Title ",quote_pdf(chapters[i])," /Parent ",ref(out)," /Dest ",dest(i),
      if(i>1)paste0(" /Prev ",ref(out+i-1L)) else "",
      if(i<n)paste0(" /Next ",ref(out+i+1L)) else ""," >>"))
  }
  addfield(root,paste0("/Outlines ",ref(out)," /Lang (en-US)"))
  info<-addobj(paste0("<< /Title ",quote_pdf(title)," /Author (Life Science Tools and Pharma Services) /Producer (R and cairo) >>"))
  offsets<-cumsum(c(length(header),lengths(objects)))
  count<-length(objects)+1L
  xref<-paste0("xref\n0 ",count,"\n0000000000 65535 f \n",
      paste0(sprintf("%010d 00000 n \n",head(offsets,-1)),collapse=""),
      "trailer\n<< /Size ",count," /Root ",ref(root)," /Info ",ref(info)," >>\nstartxref\n",tail(offsets,1),"\n%%EOF\n")
  writeBin(c(header,do.call(base::c,objects),charToRaw(xref)),tmp)
  stopif(qpdf::pdf_length(tmp)!=length(chapters)||!file.copy(tmp,f,overwrite=TRUE),"Could not write PDF links")
  invisible(f)
}
