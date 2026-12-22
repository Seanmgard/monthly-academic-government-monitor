# Compact issue, letter size. All page-two through page-four material comes from figure_set.
access_urls<-c("https://fiscaldata.treasury.gov/datasets/monthly-treasury-statement/",
  "https://reporter.nih.gov/","https://pubmed.ncbi.nlm.nih.gov/",
  "https://www.nsf.gov/awardsearch/","https://www.usaspending.gov/search",
  "https://cordis.europa.eu/","https://gtr.ukri.org/find-research-and-innovation/understanding-the-data-on-gtr",
  "https://ec.europa.eu/eurostat/databrowser/view/rd_e_gerdfund/default/table?lang=en")
period_text<-function(ctx)paste0(period(ctx$end)," vs. ",period(shift(ctx$end,-12))," unless indicated")
status_text<-function(ctx)paste0(if(!ctx$reviewed)"DRAFT    /    " else "",mlab(ctx$end,TRUE))
backup_text<-function(ctx)paste("Source data for the US, UK and all 27 EU member states.")
issue_foot<-function(ctx,i) {
  ln(38,750,574,750,"#939DA5",.75)
  left<-if(i==1)paste("Data through",daylabel(last_day(ctx$end)),"    /    Prepared",daylabel(ctx$asof)) else
    "Prior = same period one year earlier.    3M = three months.    pp = percentage points.    n.m. = no meaningful comparison."
  tx(38,763,left,7.7,muted,fit=486)
  tx(574,763,paste0(i,"   /   4"),8.2,ink,TRUE,"right")
}
front_breaks<-function(ctx,fs) {
  spec<-copy_spec()
  rows<-map(seq_len(nrow(spec)),function(i) {
    s<-spec$section[i];width<-switch(s,fw,fw-14,fw-14,fw-193,fw-14,fw-100,fw-14)
    wrap_lines(ctx$text[[i]],width,fs+if(s==1).35 else 0)
  })
  rows
}
front_page<-function(ctx) {
  grid.newpage();surface(612,792);on.exit(popViewport())
  tx(38,39,coverage_title,13.2,ink)
  tx(574,39,status_text(ctx),10,if(ctx$reviewed)ink else red,TRUE,"right")
  tx(38,65,publication_title,24.6,red,fit=fw)
  tx(38,90,"US AND EUROPE   /   FIGURES 1–10",9.05,ink,TRUE,italic=TRUE)
  tx(574,90,period_text(ctx),9,muted,FALSE,"right",fit=337)
  ln(38,101,574,101,"#96A0A7",.7)
  spec<-copy_spec();y<-118
  sizes<-seq(10.85,9.4,by=-.15)
  for(fs in sizes) {
    rows<-front_breaks(ctx,fs);lead<-fs*1.235
    h<-sum(lengths(rows))*lead+7*17+7*4.5+max(0,54-sum(lengths(rows)[6:7])*lead-4.5)
    gap<-(738-y-h)/6
    if(gap>=9)break
  }
  stopif(gap<3.5,"Shorten the opening text in Front_page.md to fit the note.")
  gap<-min(gap,19)
  links<-list(list(page=1,rect=c(36,81,203,98),to=2))
  for(j in seq_along(section_names)) {
    tx(38,y,section_names[j],10.25,ink,TRUE);y<-y+17;ystart<-y
    idx<-which(spec$section==j)
    for(k in idx){
      lines<-rows[[k]]
      if(j!=1)dot(41.4,y,1.65,ink)
      if(j==6) {
        n<-k-9;url<-ctx$feature$url[n]
        valid<-!is.na(url)
        tx(51,y,ctx$feature$lane[n],fs-.45,if(valid)navy else ink,TRUE,fit=77)
        if(valid) {
          ln(51,y+5.9,51+tw(ctx$feature$lane[n],fs-.45,TRUE),y+5.9,navy,.45)
          links[[length(links)+1]]<-list(page=1,rect=c(50,y-7.5,130,y+7),to=url)
        }
      }
      xx<-if(j==1)38 else if(j==6)138 else 51
      w<-switch(j,fw,fw-14,fw-14,fw-193,fw-14,fw-100,fw-14)
      for(l in lines) {
        tx(xx,y,l,fs+if(j==1).35 else 0,ink,fit=w);y<-y+lead
      }
      if(k!=tail(idx,1))y<-y+4.5
    }
    if(j==4) {
      y<-max(y,ystart+54)
      mid<-(ystart+y)/2-6
      box_at(401,mid-27,173,54,white,"#47515A",.9)
      tx(411,mid-14,"EXCEL BACKUP",8.55,ink,TRUE,italic=TRUE)
      para(411,mid-1,backup_text(ctx),152,8.75,10.4,n=3,color=muted)
    }
    y<-y+gap
  }
  stopif(y-gap>742,"Front-page copy exceeds available space.")
  issue_foot(ctx,1);links
}
figure_page<-function(ctx,i) {
  grid.newpage();surface(612,792);on.exit(popViewport())
  tx(38,31,publication_title,9.75,ink,TRUE)
  tx(574,31,status_text(ctx),9.25,if(ctx$reviewed)muted else red,TRUE,"right")
  ln(38,41,574,41,"#8F9BA4",.7)
  links<-list(list(page=i,rect=c(37,20,260,40),to=1))
  ids<-figure_ids(i);compact<-length(ids)==4
  for(k in seq_along(ids)){
    j<-ids[k];y<-if(compact)51+(k-1)*174 else 54+(k-1)*231.5
    draw_chart(j,ctx,38,y,compact)
    top<-y+188-shorten(compact)
    links[[length(links)+1]]<-list(page=i,rect=c(38,top,574,top+11),to=access_urls[ctx$meta$source_id[j]])
    if(j==10)links[[length(links)+1]]<-list(page=i,rect=c(38,top+11,574,top+23),to=access_urls[7])
  }
  issue_foot(ctx,i);links
}
note_pdf<-function(ctx,path) {
  grDevices::cairo_pdf(path,width=8.5,height=11,onefile=TRUE,family=sans,bg=white)
  tryCatch({
    links<-front_page(ctx)
    for(i in 2:4)links<-c(links,figure_page(ctx,i))
  },finally=dev.off())
  if(exists("pdf_links",mode="function"))pdf_links(path,links,paste0("Academic and Government Monitor - ",ctx$end))
  stopif(pdftools::pdf_info(path)$pages!=4,"Expected a four-page note")
  invisible(links)
}
