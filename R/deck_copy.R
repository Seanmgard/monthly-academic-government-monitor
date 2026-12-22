# Copy travels separately from data. A mismatch never attaches an old story
# to a newly calculated chart. Editing numbers in a text field cannot alter data.
deck_key<-function(p,ctx){
  v<-unlist(lapply(p,function(q)c(q$id,q$table$headers,q$table$cells,
    q$chart$labels,q$chart$legend,sprintf("%.8f",as.numeric(q$chart$values)))),use.names=FALSE)
  digest::digest(enc2utf8(paste(c("slides-1",ctx$key,ctx$mention_asof,v),collapse="\n")),algo="sha256",serialize=FALSE)
}
deck_rows<-function(p,ctx){
  k<-deck_key(p,ctx)
  map_dfr(p,function(q){
    tibble(slide=q$id,field=c("headline",paste0("point_",seq_along(q$insights))),
      heading=c(q$title,map_chr(q$insights,"lead")),text=c(q$sub,map_chr(q$insights,"body")),
      issue=k)
  })
}
deck_apply<-function(p,ctx,file=NULL,required=FALSE){
  if(is.null(file)||!file.exists(file)){
    stopif(required,"Slide_text.csv is missing. Restore it from the original issue.")
    return(p)
  }
  x<-txt_csv(file)
  require_cols(x,c("slide","field","heading","text","issue"),"Slide text")
  check_unique(x,c("slide","field"))
  base<-deck_rows(p,ctx)
  if(!all(x$issue==base$issue[1])){
    stopif(required,"Slide text is from another data snapshot.")
    message("A new chart or data vintage is available. Using the current automatic slide text.")
    return(p)
  }
  stopif(!setequal(paste(x$slide,x$field),paste(base$slide,base$field))||any(!nzchar(trimws(x$heading)))||
      any(!nzchar(trimws(x$text))),"Keep all slide fields and fill in each heading and text.")
  for(id in names(p)){
    rows<-x[x$slide==id,];rows<-rows[match(base$field[base$slide==id],rows$field),]
    p[[id]]$title<-rows$heading[1]
    p[[id]]$sub<-rows$text[1]
    for(i in seq_along(p[[id]]$insights)){
      p[[id]]$insights[[i]]$lead<-rows$heading[i+1]
      p[[id]]$insights[[i]]$body<-rows$text[i+1]
    }
  }
  attr(p,"custom")<-TRUE
  p
}
deck_attach<-function(ctx,z,s,file=NULL){
  ctx$mention_asof<-if(!is.null(s$mention_asof))s$mention_asof else ctx$core_asof
  p<-deck_pages(ctx,z)
  ctx$slide_auto<-p
  ctx$slides<-deck_apply(p,ctx,file)
  if(ctx$reviewed&&!isTRUE(attr(ctx$slides,"custom")))ctx$reviewed<-FALSE
  ctx
}
