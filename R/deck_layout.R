deck_draw<-function(p,ctx,file){
  H<-540;W<-960;L<-34;R<-W-L
  links<-list();book<-list()
  grDevices::cairo_pdf(file,width=W/72,height=H/72,family=sans,onefile=TRUE,bg="white",pointsize=12)
  opened<-TRUE;on.exit(if(opened)dev.off(),add=TRUE)
  for(page in seq_along(p)){
    a<-p[[page]]
    grid.newpage();surface(W,H)
    parts<-list()
    keep<-function(...)parts[[length(parts)+1L]]<<-list(...)
    lab<-function(x,y,w,z,sz,col=dcol$text,b=FALSE,just="left",name="Label",url="",lead=sz*1.15,limit=7.7){
      if(!length(z)||all(z==""))return(invisible())
      need<-max(dwidth(z,sz,b))
      if(need>w-1.2)sz<-dfit(z[which.max(dwidth(z,sz,b))],w,sz,b,limit)
      for(i in seq_along(z)) {
        xp<-switch(just,left=x,right=x+w,center=x+w/2)
        tx(xp,y+(i-1L)*lead,z[i],sz,col,b,just)
      }
      keep(kind="text",x=x,y=y,w=w,text=z,sz=sz,fg=col,b=b,align=just,lead=lead,name=name,url=url)
      if(nzchar(url)){
        right<-min(x+w,x+max(dwidth(z,sz,b))+3)
        links[[length(links)+1L]]<<-list(page=page,rect=c(x,y-.62*sz,right,y+(length(z)-1)*lead+.62*sz),to=url)
      }
    }
    rule<-function(x,y,w,col=dcol$rule,weight=.95,name="Section rule"){
      ln(x,y,x+w,y,col,weight/.75)
      keep(kind="rect",x=x,y=y-weight/2,w=w,h=weight,fill=col,name=name)
    }
    block<-function(x,y,w,h,col,name="Legend"){
      box_at(x,y,w,h,col)
      keep(kind="rect",x=x,y=y,w=w,h=h,fill=col,name=name)
    }
    tab<-function(x,y,w,h){
      d<-dtable_data(a$table,w,h)
      dtable_pdf(x,y,d);keep(kind="table",x=x,y=y,w=w,h=h,t=d,name=a$left)
    }
    sw<-a$width;rw<-R-(L+sw+25);rx<-R-rw
    stopif(rw<340,"Panel too narrow")
    # The first page carries the issue name. Later pages carry the same strap.
    strap<-if(page==1)"LIFE SCIENCE TOOLS & PHARMA SERVICES" else "ACADEMIC & GOVERNMENT MONITOR"
    lab(L,17.3,233,strap,9.1,dcol$mid,TRUE,name="Series")
    cw<-max(dwidth(strap,9.1,TRUE))
    lab(L+cw+16,17.3,225,paste0("/    ",toupper(a$group)),9.1,dcol$mid,FALSE,name="Section")
    edition<-paste0(if(ctx$reviewed)"" else "DRAFT   /   ",toupper(dmonth(ctx$end,TRUE)))
    lab(R-240,17.3,240,edition,9.3,if(ctx$reviewed)dcol$mid else dcol$accent,TRUE,"right","Edition")
    lab(L,45.5,R-L,a$title,27.4,dcol$text,FALSE,name="Title",limit=22)
    sub<-a$sub
    for(fs in c(14.6,14.3,14,13.8,13.5,13.2,13,12.8)){
      lines<-dwrap(sub,R-L,fs)
      if(length(lines)<=2)break
    }
    stopif(length(lines)>2,"Shorten slide ",page," takeaway.")
    lab(L,if(length(lines)==1)81.5 else 72.8,R-L,lines,fs,dcol$body,name="Takeaway",lead=17.35,limit=12.5)
    for(j in 1:2){
      x<-if(j==1)L else rx;w<-if(j==1)sw else rw
      rule(x,105,w);rule(x,130,w,weight=.8)
      lab(x+4,117.4,w-7,if(j==1)a$left else a$right,13.2,dcol$accent,TRUE,name=if(j==1)"Exhibit heading" else "Insights heading",limit=11.1)
    }
    if(!is.null(a$chart)){
      c<-a$chart
      left<-L+5
      for(i in 1:2){
        colour<-if(i==1)if(c$type=="line")dcol$line else dcol$earlier else dcol$bar
        if(c$type=="line"){
          block(left,144.6,16,2.3,colour)
          space<-21
        }else{
          block(left,142,7.5,7.5,colour)
          space<-12
        }
        tag<-c$legend[i];ll<-max(dwidth(tag,10.3,TRUE))+5
        lab(left+space,145.5,ll,tag,10.3,dcol$body,TRUE,name="Series label")
        left<-left+ll+space+12
      }
      yt<-if(nrow(a$table$cells)==4)372 else 360
      ch<-yt-167
      dchart_pdf(L,157,sw,ch,c)
      keep(kind="chart",x=L,y=157,w=sw,h=ch,t=c,name=a$left)
      tab(L,yt,sw,478-yt)
      lab(L+1,491,sw-2,a$foot,9.45,dcol$mid,name="Exhibit note",limit=7.9)
    }else if(a$table$kind=="small"){
      lines<-dwrap("No national release has a matched comparison for this month. Unavailable values remain blank.",sw-32,14.3,TRUE)
      lab(L+10,222,sw-24,lines,14.3,dcol$mid,TRUE,lead=18)
      tab(L,362,sw,116)
      lab(L+1,491,sw-2,a$foot,9.45,dcol$mid,name="Exhibit note",limit=7.9)
    }else{
      tab(L,141,sw,313)
      lab(L,466,sw,a$foot,9.75,dcol$text,TRUE,name="Exhibit period",limit=8.4)
      desc<-dwrap(a$method,sw,9.6)
      stopif(length(desc)>2,"Shorten table note on slide ",page)
      lab(L,481.6,sw,desc,9.6,dcol$mid,name="Reading notes",lead=11.7)
    }
    # Each item uses a bold lead and prose in its own editable box.
    maxh<-349;points<-a$insights
    for(fs in seq(14.35,11.35,by=-.15)){
      textw<-rw-17.5
      hh<-fs+.15;ll<-fs*1.22
      bod<-map(points,~dwrap(.x$body,textw,fs))
      hd<-map(points,~dwrap(.x$lead,textw,hh,TRUE))
      nhead<-lengths(hd);nbody<-lengths(bod)
      ht<-nhead*ll+2.3+nbody*ll
      if((sum(ht)+8*(length(ht)-1))<maxh)break
    }
    stopif(sum(ht)+6*(length(ht)-1)>maxh,"Shorten analyst text for slide ",page," (",a$id,").")
    gap<-min(23,(maxh-sum(ht))/(length(ht)-1))
    yt<-142.8
    for(j in seq_along(points)){
      b<-points[[j]]
      yp<-yt+ll/2
      dot(rx+5,yp+.25,1.85,dcol$text)
      keep(kind="dot",x=rx+3.15,y=yp-1.6,w=3.7,h=3.7,fill=dcol$text,name=paste("Bullet",j))
      if(nzchar(b$url)){
       for(r in seq_along(hd[[j]]))rule(rx+16.8,yp+hh*.59+(r-1)*ll,dwidth(hd[[j]][r],hh,TRUE),"#8D969E",.55,name="Study link")
      }
      lab(rx+16.8,yp,textw,hd[[j]],hh,dcol$text,TRUE,name=paste("Point",j),url=b$url,lead=ll,limit=11)
      lab(rx+16.8,yp+ll*nhead[j]+2.3,textw,bod[[j]],fs,dcol$body,name=paste("Discussion",j),lead=ll,limit=11)
      yt<-yt+ht[j]+gap
    }
    rule(L,506,R-L,"#ABB1B7",.65,"Footer rule")
    source<-paste0(if(page==1)"Sources    " else "Source    ",a$source)
    lab(L,520,R-L-78,source,9.45,dcol$mid,name="Source",url=a$url,limit=8.15)
    lab(R-65,520,65,paste0(sprintf("%02d",page),"    /    ",sprintf("%02d",length(p))),9.7,dcol$mid,TRUE,"right",name="Page")
    popViewport()
    book[[page]]<-list(title=a$title,parts=parts,id=a$id,copy_size=fs,remaining=round(492-(yt-gap),2))
  }
  dev.off();opened<-FALSE
  pdf_links(file,links,paste(publication_title,dmonth(ctx$end,TRUE),sep=" - "),chapters=map_chr(p,"title"),page_height=H)
  invisible(book)
}
