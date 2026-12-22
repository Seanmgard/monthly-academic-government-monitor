# Small supporting tables stay outside the seven Excel tabs.
deck_evidence<-function(p,where){
  folder<-mkdir(file.path(where,"Exhibits"))
  chart<-imap_dfr(p,function(q,k){
    v<-q$chart
    if(is.null(v))return(tibble())
    tibble(slide=match(k,names(p)),exhibit=q$left,group=v$labels,
       series_1=v$legend[1],value_1=v$values[,1],series_2=v$legend[2],value_2=v$values[,2],
       source=q$source)
  })
  evidence<-imap_dfr(p,function(q,k){
    v<-q$table
    if(!identical(v$kind,"small"))return(tibble())
    tibble(slide=match(k,names(p)),basis=v$headers[1],row=v$cells[,1],prior=v$raw[,1],latest=v$raw[,2],
       yoy=v$heat,prior_label=v$cells[,2],latest_label=v$cells[,3],yoy_label=v$cells[,4])
  })
  csv(chart,file.path(folder,"Chart_series.csv"))
  csv(evidence,file.path(folder,"Comparisons.csv"))
  csv(attr(p,"pubmed"),file.path(folder,"PubMed_counts.csv"))
  csv(p$mentions$table$raw,file.path(folder,"NIH_grant_mentions.csv"))
  csv(attr(p,"national"),file.path(folder,"National_comparison.csv"))
  csv(imap_dfr(p,function(q,k)tibble(slide=match(k,names(p)),title=q$title,
       evidence=q$source,link=q$url,note=q$foot,definition=q$method)),
       file.path(folder,"Slide_sources.csv"))
  writeLines(c(
    "Amounts in Chart_series use the units shown on the slide. Percentage axes use 100 for 100%.",
    "Comparisons includes the original unrounded amounts in display units. The label fields show the units and rounding.",
    "In all other files growth is a fraction. Use 0.10 for 10%. Missing growth indicates an absent or nonpositive comparison base.",
    "PubMed counts distinct PMIDs by entry date. Names and technology themes can overlap. The screen excludes notices and preprints.",
    "NIH dollars cover the full value of a positive eligible parent notice. Company rows deduplicate application IDs across the monitored products.",
    "A single grant can appear in more than one row. A star denotes a partial fiscal year. See the explicit from and through months.",
    "For ID-level results and definitions, use Support/data/nih_matches, nih_mention_rules and nih_text_coverage in the original run.",
    "The two European funding systems differ in scope. Keep domestic programs separate from each other and from EU commitments."
  ),file.path(folder,"Read_me.txt"))
}
deck_render<-function(ctx,note,base){
  p<-ctx$slides
  stopif(length(p)!=12L,"Missing slide data. Rebuild the issue from the current workflow.")
  text<-deck_rows(p,ctx)
  if(ctx$reviewed)stopif(any(str_detect(text$text,regex("\\bTBD\\b|\\bTODO\\b|\\[insert|text text",TRUE))),"Check incomplete slide text.")
  readr::write_excel_csv(text,file.path(note,"Slide_text.csv"))
  deck_evidence(p,note)
  scene<-deck_draw(p,ctx,paste0(base,".pdf"))
  deck_powerpoint(scene,ctx,paste0(base,".pptx"))
  stopif(pdftools::pdf_info(paste0(base,".pdf"))$pages!=length(p),"Unexpected PDF length.")
  invisible(base)
}
