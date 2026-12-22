# Common drawing components. Dimensions use printer points, origin top left.
dcol<-list(text="#16181B",body="#202329",mid="#515760",rule="#26282D",accent="#AC1A25",
  axis="#5A5E63",bar="#191B1F",earlier="#B9BEC3",grid="#E1E4E7",line="#848B92",
  alt="#F0F2F4",head="#17191D",white="#FFFFFF",green="#13513C",neg="#8F2630")
dwidth<-function(z,size=10,bold=FALSE)
 if("weight"%in%names(formals(systemfonts::string_width)))systemfonts::string_width(z,family=sans,weight=if(bold)"bold" else "normal",size=size,res=7200)/100 else systemfonts::string_width(z,family=sans,bold=bold,size=size,res=7200)/100
dfit<-function(z,w,size,bold=FALSE,limit=7.7){
  s<-min(size,size*(w-1.2)/max(dwidth(z,size,bold),1))
  stopif(s<limit,paste0("Text too wide for slide. Shorten '",substr(z,1,80),"' (",round(s,1),"pt)."))
  s
}
dwrap<-function(z,w,sz,bold=FALSE){
  words<-strsplit(str_squish(z)," ",fixed=TRUE)[[1]]
  ww<-dwidth(words,sz,bold);gap<-dwidth(" ",sz,bold);w<-w-2.5
  widths<-function(a,b)sum(ww[a:b])+gap*(b-a)
  lines<-character();i<-1;n<-length(words)
  while(i<=n){
    j<-i
    while(j<n&&widths(i,j+1)<=w)j<-j+1
    if(j<n&&widths(j+1,n)<.24*w){
      while(j>i&&widths(j,n)<.52*w&&widths(i,j-1)>.58*w)j<-j-1L
    }
    lines<-c(lines,paste(words[i:j],collapse=" "))
    i<-j+1L
  }
  lines
}
dheat<-function(x,light=FALSE){
  if(!is.finite(x)||x==0)return(c("#F1F2F3",dcol$mid))
  col<-if(x<0)c("#FBEFEF","#F8E0E0","#F3C9CA") else c("#ECF5F0","#DCEFE5","#C8E6D7")
  idx<-if(abs(x)<.15)1 else if(abs(x)<.6)2 else 3
  if(light)idx<-max(1,idx-1)
  c(col[idx],if(x>0)dcol$green else dcol$neg)
}
dchart_number<-function(x,fmt){
  if(grepl("%",fmt))return(paste0(dn(x),"%"))
  paste0(if(grepl("[$]",fmt))"$" else if(grepl("€",fmt))"€" else "",dn(x,as.integer(grepl("0.0",fmt,fixed=TRUE))))
}
dchart_pdf<-function(x,y,w,h,c){
  n<-length(c$labels)
  xr<-x+w-3;xl<-x+max(31,max(dwidth(dchart_number(c$ticks,c$fmt),9.6))+10)
  yb<-y+h-20;yt<-y+6;v<-c$values
  yfun<-function(a)yb-(a-min(c$ticks))/diff(range(c$ticks))*(yb-yt)
  for(tick in c$ticks){
    yg<-yfun(tick)
    ln(xl,yg,xr,yg,if(tick==0)"#959DA4" else dcol$grid,if(tick==0).85 else .62)
    tx(xl-7,yg,dchart_number(tick,c$fmt),9.8,dcol$axis,FALSE,"right")
  }
  step<-(xr-xl)/n;cx<-xl+(seq_len(n)-.5)*step
  for(i in seq_along(cx)){
   sz<-dfit(c$labels[i],step-1,10.3,FALSE,7.1)
   tx(cx[i],yb+12.3,c$labels[i],sz,dcol$axis,FALSE,"center")
  }
  if(c$type=="line"){
    for(i in 1:2){
      col<-if(i==1)dcol$line else dcol$bar
      yline<-yfun(v[,i])
      grid.lines(cx,yline,default.units="native",gp=gpar(col=col,lwd=if(i==1)2.45 else 2.9,linejoin="round",lineend="round"))
      for(j in seq_len(n))dot(cx[j],yline[j],if(j==n)3.0 else 1.85,col)
    }
  }else{
    width<-step*if(n>7).317 else if(n>4).29 else .24
    baseline<-yfun(0)
    for(i in 1:2){
      col<-if(i==1)dcol$earlier else dcol$bar
      for(j in seq_len(n)){
        yy<-yfun(v[j,i])
        box_at(cx[j]+if(i==1)-width-.35 else .35,min(baseline,yy),width,abs(yy-baseline),col)
      }
    }
  }
}
dtable_data<-function(t,w,h){
  paper<-t$kind=="papers";grant<-t$kind=="nih";extra<-if(grant)1L else 0L
  header<-if(grant)rbind(c("","Award value  ($M)",rep("",t$split-2),"Grant count",rep("",length(t$headers)-t$split-1)),t$headers) else t$headers
  rows<-unname(rbind(header,t$cells));nr<-nrow(rows);nc<-ncol(rows)
  widths<-w*t$widths
  ht<-if(grant)c(18,18) else if(paper)22 else 20.2
  heights<-c(ht,rep((h-sum(ht))/(nr-length(ht)),nr-length(ht)))
  stopif(abs(sum(widths)-w)>.001||min(heights)<13,"Table layout overflow.")
  out<-vector("list",nr*nc);k<-0L
  for(i in seq_len(nr))for(j in seq_len(nc)){
    k<-k+1L;row<-i-1L-extra;head<-row<1
    text<-rows[i,j];b<-head||row%in%t$bold
    fg<-if(head)dcol$white else dcol$text
    bg<-if(head)dcol$head else if(row%%2==0)dcol$alt else dcol$white
    place<-t$align[j];pad<-if(grant)3.7 else if(paper)5.1 else 6.4
    if(j==1)pad<-6.6
    merge<-1L;skip<-FALSE
    if(grant){
      if(i==1){
        if(j==2||j==t$split+1)merge<-t$split-1L else if(j!=1)skip<-TRUE
        place<-"center"
      }
      if(i==2)bg<-"#35393F"
      if(!head&&row%in%t$bold){bg<-"#E1E5E9";fg<-dcol$head}
      if(!head&&j==1&&row%in%t$indent){pad<-15.5;fg<-"#343941"}
      if(!head&&j!=1&&text=="–")fg<-"#79818B"
      if(!head&&j!=1&&grepl("[*]",t$headers[j])&&text!="–")fg<-dcol$mid
      if(!head&&j!=1&&j%in%c(t$split-1,nc-1)&&grepl("[*]",tail(t$headers,1))&&text!="–")b<-TRUE
    }
    if(paper&&!head){
      if(j==2)fg<-"#46505A"
      if(j==4)b<-TRUE
      if(j>=5){
        v<-if(j==5)t$heat[row] else t$heat3[row]
        col<-dheat(v,j==6);bg<-col[1];fg<-col[2]
        if(j==5)b<-TRUE
      }
    }
    if(!grant&&!paper&&!head&&j==4){
      v<-t$heat[row];b<-TRUE
      if(is.finite(v)&&abs(v)>.0005)fg<-if(v<0)dcol$neg else dcol$green
    }
    size<-if(grant)if(head)9.65 else 10.2 else if(paper)if(head)10.25 else if(j==2)9.65 else 10.8 else if(head)10.65 else 11.25
    if(!grant&&!paper&&length(ht)==1&&heights[i]<19)size<-min(size,10.5)
    cw<-sum(widths[j:(j+merge-1L)]);space<-cw-2*pad
    if(j==1)space<-cw-pad-3
    if(place=="center")space<-cw-4
    size<-dfit(text,space,size,b,if(j==2&&paper)7.1 else 7.5)
    out[[k]]<-list(text=text,b=b,size=size,fg=fg,bg=bg,align=place,pad=pad,merge=merge,skip=skip,w=cw)
  }
  list(cells=out,heights=heights,widths=widths,nr=nr,nc=nc,kind=t$kind,split=t$split)
}
dtable_pdf<-function(x,y,t){
  xx<-cumsum(c(x,t$widths));yy<-cumsum(c(y,t$heights))
  for(i in seq_len(t$nr))for(j in seq_len(t$nc)){
    c<-t$cells[[(i-1L)*t$nc+j]]
    if(c$skip)next
    w<-c$w;h<-t$heights[i]
    box_at(xx[j],yy[i],w+.05,h+.04,c$bg)
    left<-xx[j]
    xp<-switch(c$align,left=left+c$pad,right=left+w-c$pad,center=left+w/2)
    tx(xp,yy[i]+h/2-.1,c$text,c$size,c$fg,c$b,c$align)
  }
  if(t$kind=="nih"){
    z<-xx[t$split+1]
    ln(z,yy[1],z,yy[3],"#DCE2E5",.95)
    ln(z,yy[3],z,tail(yy,1),"#B2B8BE",.95)
  }
  if(t$kind=="papers")ln(xx[6],yy[2],xx[6],tail(yy,1),"#FFFFFF",.8)
  ln(x,tail(yy,1),tail(xx,1),tail(yy,1),dcol$rule,.85)
}
