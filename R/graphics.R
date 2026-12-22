# Vector charts drawn once. The same functions render PDF pages, SVG and high-DPI artwork.
suppressPackageStartupMessages(library(grid))
ink<-"#1C2127";navy<-"#114B70";muted<-"#495663";soft<-"#63717B";aqua<-"#154D70";pale<-"#E9F1F6"
red<-"#B53027";rust<-"#AE3429";slate<-"#135882";grey<-"#A9B0B6";light<-"#D6DCE0";lt<-"#F3F5F6";white<-"#FFFFFF"
pick_font<-function(names) {
  fam<-unique(systemfonts::system_fonts()$family)
  avail<-names[names%in%fam]
  if(length(avail))avail[1] else tail(names,1)
}
sans<-pick_font(c("Liberation Sans","Arial","Helvetica","sans"))
serif<-pick_font(c("Liberation Serif","Times New Roman","Times","serif"))
# All coordinates are in printer points with a top-left origin.
surface<-function(w,h)pushViewport(viewport(xscale=c(0,w),yscale=c(h,0),clip="off"))
inset<-function(x,y,w,h)pushViewport(viewport(x=unit(x,"native"),y=unit(y,"native"),
          width=unit(w/72,"in"),height=unit(h/72,"in"),just=c("left","top"),xscale=c(0,w),yscale=c(h,0)))
box_at<-function(x,y,w,h,col,border=NA,stroke=.7) {
  if(!is.finite(w+h)||w<=0||h<=0)return(invisible(NULL))
  grid.rect(x,y,width=unit(w/72,"in"),height=unit(h/72,"in"),just=c("left","top"),
    default.units="native",gp=gpar(fill=col,col=border,lwd=stroke))
}
ln<-function(x,y,x2,y2,col=light,width=.75,style=1) {
 grid.segments(x,y,x2,y2,default.units="native",gp=gpar(col=col,lwd=width,lty=style,lineend="butt"))
}
trace_line<-function(x,y,col,width=2.3) {
 grid.lines(x,y,default.units="native",gp=gpar(col=col,lwd=width,linejoin="round",lineend="round"))
}
dot<-function(x,y,r,col,outline=NA,stroke=.85) {
 grid.circle(x,y,r=unit(r/72,"in"),default.units="native",gp=gpar(fill=col,col=outline,lwd=stroke))
}
style_text<-function(sz,color=ink,b=FALSE,font=sans,italic=FALSE)gpar(fontfamily=font,fontsize=sz,
    fontface=if(b&&italic)"bold.italic" else if(b)"bold" else if(italic)"italic" else "plain",col=color)
tw<-function(z,sz=10,b=FALSE,font=sans) {
  if(!length(z))return(0)
  max(vapply(z,function(a)convertWidth(grobWidth(textGrob(a,gp=style_text(sz,ink,b,font))),"in",valueOnly=TRUE)*72,numeric(1)))
}
tx<-function(x,y,z,sz=10,color=ink,b=FALSE,align="left",font=sans,fit=Inf,italic=FALSE) {
  if(!length(z))return(invisible(NULL))
  if(is.finite(fit)) {
    need<-tw(z,sz,b,font)
    if(need>fit)sz<-sz*fit/need
  }
  grid.text(z,x,y,default.units="native",just=c(align,"center"),gp=style_text(sz,color,b,font,italic))
}
wrap_lines<-function(z,width,sz=10,b=FALSE,font=sans) {
  unlist(lapply(strsplit(z,"\n",fixed=TRUE)[[1]],function(p) {
    words<-strsplit(trimws(p)," +")[[1]]
    out<-c(); left<-""
    for(word in words) {
      next_line<-if(nzchar(left))paste(left,word) else word
      if(nzchar(left)&&tw(next_line,sz,b,font)>width-1.5) {out<-c(out,left);left<-word} else left<-next_line
    }
    c(out,left)
  }),use.names=FALSE)
}
para<-function(x,y,z,w,sz=10.5,lead=14,n=3,color=ink,b=FALSE,font=sans) {
  if(!nzchar(z))return(invisible(0))
  ss<-sz
  lines<-wrap_lines(z,w,ss,b,font)
  while(length(lines)>n&&ss>sz*.9) {
    ss<-ss-.2;lines<-wrap_lines(z,w,ss,b,font)
  }
  stopif(length(lines)>n,"Shorten copy to fit ",n," lines: ",substr(z,1,50))
  for(i in seq_along(lines))tx(x,y+(i-1)*lead,lines[i],ss,color,b,font=font,fit=w)
  invisible(length(lines))
}

fw<-536;fh<-215
shorten<-function(compact)if(compact)54 else 0
figure_ids<-function(page)list(NULL,1:3,4:6,7:10)[[page]]
series_colours<-function(i)list(c(grey,navy),c("#25282B","#BB3B2C"),"#25282B",
    c("#25282B","#BB3B2C"),c(grey,navy),c(grey,navy),c(navy,"#A5ADB3"),
    c(grey,navy),c(navy,"#C14030","#626970"),c(navy,"#AD382B","#63717B"))[[i]]
series_legend<-function(ctx,i){
  keys<-ctx$keys[[i]];colors<-series_colours(i)
  if(i%in%c(1,5,6,8))keys[2]<-paste0("Through ",mlab(ctx$end))
  x<-0
  for(j in seq_along(keys)){
    if(i%in%c(9,10)){ln(x,31,x+12,31,colors[j],2.3);dot(x+6,31,1.85,colors[j]);x<-x+16}
    else {box_at(x,27,7,7,colors[j]);x<-x+10}
    tx(x,30.8,keys[j],8,muted,TRUE)
    x<-x+tw(keys[j],8,TRUE)+15
  }
}
decent_ticks<-function(v,n=4) {
  r<-range(c(0,v),na.rm=TRUE)
  if(diff(r)==0)return(0:4)
  vals<-pretty(r,n=n)
  while(length(vals)>7&&n>2L){n<-n-1L;vals<-pretty(r,n=n)}
  vals
}
table_plot<-function(ctx,i,compact=FALSE,x=324,w=212) {
  a<-published_table(ctx,i);nr<-nrow(a)
  top<-if(compact)39 else 44;header<-if(compact)13.5 else 16.5;rh<-min(if(compact)18 else 22,(if(compact)74.5 else 115)/nr)
  xval<-x+w-c(91,47,5);wlab<-w-137
  if(i%in%c(7,8,9)){xval<-x+w-c(84,47,5);wlab<-w-126}
  tx(x,31,ctx$meta$table_head[i],8.45,ink,TRUE)
  box_at(x,top,w,header,"#29333A")
  tx(x+5,top+header/2,"Measure",7.9,white,TRUE)
  tx(xval,top+header/2,c("Prior","Latest","Y/Y"),7.8,white,TRUE,"right")
  for(j in seq_len(nr)){
    y<-top+header+(j-1)*rh
    hl<-if(i%in%c(1,2,3,6))j==2 else if(i%in%c(4,5,7))j==1 else if(i==10)j%in%c(1,3,4,6) else FALSE
    if(hl||j%%2==0)box_at(x,y,w,rh,if(hl)"#E6EFF4" else "#F3F5F6")
    cy<-y+rh/2
    tx(x+5,cy,a$Metric[j],8.2,ink,hl,fit=wlab-2)
    tx(xval[1],cy,a$Prior[j],8.15,muted,hl,"right",fit=if(i%in%c(7,8,9))34 else 39)
    tx(xval[2],cy,a$Latest[j],8.3,ink,TRUE,"right",fit=if(i%in%c(7,8,9))34 else 39)
    tx(xval[3],cy,a[[4]][j],8.15,if(hl)navy else ink,hl,"right",fit=38)
    ln(x,y+rh,x+w,y+rh,if(j==nr)"#9CA7AE" else light,if(j==nr).9 else .46)
  }
}
plot_horizontal<-function(x,i,compact=FALSE) {
  lo<-95;hi<-301;top<-if(compact)40 else 42;bt<-165-shorten(compact)
  tick<-decent_ticks(c(x$prior,x$latest))
  pos<-function(v)lo+(hi-lo)*v/max(tick)
  for(v in tick){
    ln(pos(v),top,pos(v),bt,if(v==0)grey else light,if(v==0).9 else .6)
    tx(pos(v),bt+10,fmt(v),7.8,muted,FALSE,"center")
  }
  colors<-series_colours(i);step<-(bt-top)/nrow(x)
  for(j in seq_len(nrow(x))){
    cy<-top+(j-.5)*step
    tx(lo-6,cy,x$period[j],8.1,ink,fit=lo-7,align="right")
    thick<-if(compact)4.25 else 5.9
    box_at(lo,cy-thick-.35,pos(x$prior[j])-lo,thick,colors[1])
    box_at(lo,cy+.25,pos(x$latest[j])-lo,thick,colors[2])
  }
}
plot_time<-function(x,i,type,compact=FALSE) {
  mat<-as.matrix(x[-1]);rows<-nrow(x)
  rng<-if(type=="stacked")c(rowSums(pmax(mat,0)),rowSums(pmin(mat,0))) else mat
  ticks<-decent_ticks(rng,if(compact)4 else 5)
  left<-if(i%in%c(3,4,6,10))29 else 22
  right<-306;top<-if(compact)42 else 46;bt<-164-shorten(compact)
  scaley<-function(z)bt-(bt-top)*(z-min(ticks))/diff(range(ticks))
  step<-(right-left)/rows;xx<-left+step*(seq_len(rows)-.5)
  for(v in ticks){
    ln(left,scaley(v),right,scaley(v),if(v==0)"#99A5AE" else light,if(v==0).95 else .6)
    tx(left-4.4,scaley(v),if(i==10)pct(v,if(abs(diff(ticks)[1])<.01)1 else 0,FALSE) else fmt(v,if(diff(ticks)[1]<1)1 else 0),7.8,muted,FALSE,"right",fit=left-6)
  }
  dates<-x$period
  if(rows==12) {
    for(j in 1:12)tx(xx[j],bt+10,mn(dates[j]),7.8,muted,FALSE,"center")
  }else{
    idx<-if(rows==36)seq(1,36,by=5) else c(1,5,9,13,17,21,24)
    for(j in idx)tx(xx[j],bt+10,short_month(dates[j]),7.4,muted,FALSE,"center")
  }
  colors<-series_colours(i)
  rect<-function(x,a,b,w,col)box_at(x,min(scaley(a),scaley(b)),w,abs(scaley(a)-scaley(b)),col)
  if(type=="line"){
    for(j in seq_len(ncol(mat))){
      color<-colors[j];yy<-scaley(mat[,j])
      trace_line(xx,yy,color,if(compact)2.0 else 2.4)
      dot(tail(xx,1),tail(yy,1),2.45,color,white,.7)
    }
  }else for(j in seq_len(rows)){
    if(type=="paired"){
      w<-step*.335
      rect(xx[j]-w-.18,0,mat[j,1],w,colors[1])
      rect(xx[j]+.18,0,mat[j,2],w,colors[2])
    }else if(type=="column"){
      w<-step*.46;rect(xx[j]-w/2,0,mat[j,1],w,colors[1])
    }else{
      w<-step*.65;a<-mat[j,1];b<-mat[j,2]
      second<-if(b*a>=0)a else 0
      rect(xx[j]-w/2,0,a,w,colors[1]);rect(xx[j]-w/2,second,second+b,w,colors[2])
    }
  }
}
draw_chart<-function(i,ctx,x=0,y=0,compact=FALSE) {
  off<-shorten(compact)
  g<-ctx$meta[i,];inset(x,y,fw,fh-off);on.exit(popViewport())
  val<-g$headline
  tx(0,8.5,g$figure_name,11.3,ink,TRUE,fit=349)
  tx(fw-6-tw(val,11.2,TRUE),8.9,g$label,8,muted,TRUE,"right",fit=112)
  tx(fw,8.4,val,11.2,navy,TRUE,"right")
  ln(0,18,fw,18,"#88969F",.8)
  series_legend(ctx,i)
  time_mode<-c("Monthly","Monthly","Monthly","Rolling 3M","Trailing 12M","Monthly","Rolling 3M","Trailing 3M","Rolling 3M","Rolling 12M Y/Y")[i]
  tx(306,31,time_mode,7.95,muted,align="right")
  if(g$style=="horizontal")plot_horizontal(ctx$ex[[i]],i,compact) else plot_time(ctx$ex[[i]],i,g$style,compact)
  table_plot(ctx,i,compact)
  ln(0,186-off,fw,186-off,light,.52)
  tx(0,194.5-off,paste0("Source   ",g$source),7.9,muted,italic=TRUE,fit=fw)
  tx(0,205.5-off,g$note,7.9,muted,fit=fw)
}
artwork<-function(ctx,folder) {
  for(i in seq_along(ctx$ex)) {
    for(compact in if(i>=7)c(FALSE,TRUE) else FALSE)for(ext in c("png","svg")){
      page_height<-fh+8-shorten(compact)
      f<-file.path(mkdir(file.path(folder,if(compact)"print" else ext)),paste0(chart_key(i),".",ext))
      if(ext=="png")ragg::agg_png(f,width=(fw+8)/72,height=page_height/72,units="in",res=360,background=white)
      else svglite::svglite(f,width=(fw+8)/72,height=page_height/72,bg=white,fix_text_size=TRUE)
      tryCatch({grid.newpage();surface(fw+8,page_height);draw_chart(i,ctx,4,4,compact);popViewport()},finally=dev.off())
    }
    stem<-file.path(mkdir(file.path(folder,"data")),chart_key(i))
    csv(ctx$ex[[i]],paste0(stem,".csv"))
    tab<-ctx$tables[[i]];tab$metric<-ctx$labels[[i]]
    csv(tab,paste0(stem,"_table.csv"))
  }
  csv(ctx$meta,file.path(folder,"figure_index.csv"))
  invisible(TRUE)
}
