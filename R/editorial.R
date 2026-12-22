# Page one is the only narrative. The separate copy file has short, bounded fields.
publication_title<-"Monthly Academic & Government Monitor"
coverage_title<-"Life Science Tools & Pharma Services"
section_names<-c("OUR TAKE","FUNDING BACKDROP","EUROPEAN ACADEMIC FUNDING","RESEARCH ACTIVITY","INSTRUMENT AWARDS","PAPERS THAT MATTER","IMPLICATIONS FOR OUR COVERAGE")
copy_spec<-function()tibble(
  field=c("take","funding","grants","nsf","europe","research","theme","s10","contracts","paper_1","paper_2","paper_3","tools","platforms"),
  section=c(1L,2L,2L,2L,3L,4L,4L,5L,5L,6L,6L,6L,7L,7L),
  prompt=c("Our take","Funding · cash","Funding · projects","Funding · NSF","Europe · funding","Research · total","Research · themes",
        "Instruments · S10","Instruments · contracts","Paper · diagnostics","Paper · long reads","Paper · proteomics","Implications · labs","Implications · platforms"),
  maximum=c(235,184,190,172,248,134,135,185,187,156,156,156,184,184),
  figure=c("1, 2, 4","1, 2","4","6","10","3","8","5","7","Reading","Reading","Reading","1, 2, 4","8, 9"))
clip_copy<-function(z,n) {
  z<-str_squish(z)
  if(nchar(z)<=n)return(z)
  s<-substr(z,1,n-1)
  if(!grepl(" $",s)&&grepl(" ",s))s<-sub(" +[^ ]+$","",s)
  paste0(sub("[,:. -]+$","",s),"…")
}
issue_key<-function(ctx) {
  # Stable across operating systems and R objects. Include data, date, screens and auto-selected articles.
  vals<-c("release-5.0",ctx$core_asof,ctx$eu_end,ctx$end,ctx$asof,ctx$version,ctx$feature$pmid,ctx$feature$title,
    ctx$meta$title,unlist(ctx$keys,use.names=FALSE))
  canonical<-function(tab)unlist(lapply(tab,function(x)if(is.numeric(x))sprintf("%.11g",x) else as.character(x)),use.names=FALSE)
  for(q in c(ctx$ex,ctx$tables,list(ctx$summary),ctx$europe,ctx$health,ctx$states))vals<-c(vals,canonical(q))
  digest::digest(enc2utf8(paste(vals,collapse="\n")),algo="sha256",serialize=FALSE)
}
auto_copy<-function(ctx) {
  t<-ctx$tables;s<-ctx$summary
  change<-function(i)pct(s$yoy[i])
  trend<-function(r)if(!is.finite(r))"had no positive year-ago base" else if(abs(r)<.0005)"were flat" else
     paste0(if(r>0)"rose " else "fell ",pct(abs(r),1,FALSE))
  f<-function(i,j,now=TRUE)show_value(t[[i]][[if(now)"current" else "prior"]][j],t[[i]]$unit[j])
  a<-ctx$feature
  study<-map_chr(1:3,function(i){
    if(is.na(a$pmid[i]))return("No study met the screen this month.")
    clip_copy(a$title[i],136)
  })
  top<-ctx$topics |>arrange(desc(delta),ID) |> slice_head(n=1)
  first<-ctx$keys[[9]]
  out<-c(
    paste0("In ",period(ctx$end),", NIH grant dollars ",trend(s$yoy[2])," year over year and net cash outlays ",trend(s$yoy[1]),
      ". New research project awards ",trend(s$yoy[4]),"."),
    paste0("NIH booked ",f(2,2),"B of grants versus ",f(2,2,FALSE),"B a year ago. Net outlays totaled ",f(1,2),
          "B. Multiyear funding accounted for ",f(2,5)," of grant dollars (Figs. 1–2)."),
    paste0("NIH made ",f(4,1)," new research project awards versus ",f(4,1,FALSE)," a year ago. ",
         fmt(t[[4]]$current[6]*50)," of the 50 academic recipients received more funding (Fig. 4)."),
    paste0("NSF recorded ",f(6,2)," awards across all fields versus ",f(6,2,FALSE),
         " a year ago. ",mn(ctx$end)," alone accounted for ",f(6,1)," awards (Fig. 6)."),
    paste0("In the year to ",mlab(ctx$eu_end),", Horizon Health allocations to EU27 education and research organisations ",
       trend(t[[10]]$yoy[2])," to ",f(10,2),"M. Funding rose in ",sum(ctx$states$countries$delta>0),
       " countries. The number of recipients moved from ",f(10,7,FALSE)," to ",f(10,7)," (Fig. 10)."),
    paste0("The screen captured ",f(3,2)," distinct PubMed records (",change(3)," Y/Y). Total PubMed entries ",
          trend(t[[3]]$yoy[5])," (Fig. 3)."),
    paste0(top$Label," recorded ",fmt(top$trailing)," papers versus ",fmt(top$prior),
             " a year ago (",pct(top$yoy)," Y/Y, Fig. 8)."),
    paste0("Over 12 months, NIH made ",f(5,1)," S10 awards versus ",f(5,1,FALSE),". Funding totaled ",
          f(5,2),"M (",pct(t[[5]]$yoy[2])," Y/Y), averaging ",f(5,3),"K per award (Fig. 5)."),
    paste0("HHS and Veterans Affairs recorded ",f(7,1),"M in net lab contract obligations versus ",f(7,1,FALSE),
           "M a year earlier (",change(7)," Y/Y, Fig. 7)."),
    study,
    paste0("The average new NIH project award was ",f(4,2),"K versus ",f(4,2,FALSE),"K. Multiyear grants made up ",
           f(4,3)," of new awards. Track cash outlays alongside grant size when assessing lab budgets."),
    paste0(first[1]," appeared in ",f(9,1)," records and ",first[2]," in ",f(9,2),
           ". Check whether labs generated new data before inferring a change in consumables demand (Fig. 9)."))
  spec<-copy_spec()
  setNames(map2_chr(out,spec$maximum,clip_copy),spec$field)
}
check_copy<-function(ctx) {
  z<-unname(ctx$text);spec<-copy_spec()
  stopif(!identical(names(ctx$text),spec$field)||anyNA(z)||any(!nzchar(str_squish(z))),"Complete all front-page fields.")
  bad<-which(nchar(z)>spec$maximum)
  stopif(length(bad)>0,"Shorten the following rows: ",paste(spec$prompt[bad],collapse=", "))
  if(ctx$reviewed)stopif(any(str_detect(z,regex("\\bTBD\\b|\\bTODO\\b|\\[insert|text text",TRUE))),"Remove any placeholders before finalizing.")
  invisible(TRUE)
}
editorial<-function(ctx,file=NULL) {
  ctx$key<-issue_key(ctx);ctx$auto<-auto_copy(ctx);ctx$text<-ctx$auto;ctx$reviewed<-FALSE
  if(!is.null(file)&&file.exists(file)){
    x<-txt_csv(file);check_unique(x,"field");ed<-setNames(x$text,x$field)
    if(identical(unname(ed["data_key"]),ctx$key)) {
      ctx$text<-ed[copy_spec()$field]
      for(i in seq_along(ctx$ex))for(j in seq_along(ctx$labels[[i]])){
        k<-paste("row",i,j,sep="_")
        if(k%in%names(ed))ctx$labels[[i]][j]<-ed[[k]]
      }
      ctx$reviewed<-TRUE
    } else message("This issue has a different data key. Old copy will not be used.")
  }
  check_copy(ctx);ctx
}
editorial_csv<-function(ctx,path) {
  extra<-unlist(map(seq_along(ctx$ex),function(i)setNames(ctx$labels[[i]],paste("row",i,seq_along(ctx$labels[[i]]),sep="_"))))
  v<-c(data_key=ctx$key,ctx$text,extra)
  csv(tibble(field=names(v),text=unname(v)),path)
}
published_table<-function(ctx,i){
  r<-show_comparison(ctx$tables[[i]]);r$Metric<-ctx$labels[[i]];r
}

