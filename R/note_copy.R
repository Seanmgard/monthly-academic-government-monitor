# Publication copy is separate from Excel. A refresh never reads user analysis.
# These text inputs edit the presentation only. All amounts come from issue.rds.
label_rows <- function(ctx){
  map_dfr(seq_along(ctx$labels),function(i)
    tibble(figure=i,row=seq_along(ctx$labels[[i]]),label=ctx$labels[[i]]))
}
write_note_inputs <- function(ctx,folder) {
  dir<-mkdir(folder)
  s<-copy_spec()
  lines<-c(paste("#",publication_title,"|",mlab(ctx$end,TRUE)),"",
      paste("Status =",if(ctx$reviewed)"Reviewed" else "Draft"),"",
      "For the PDF and PowerPoint, edit Slide_text.csv. These paragraphs control the companion Word and web brief.",
      "Keep the headings and the issue key. The status above applies to all formats.",
      "To produce an unstamped local copy, set Status = Reviewed above and source finish_note.R.",
      "Table_labels.csv is optional. The note uses the saved numbers and paper links.","")
  for(i in seq_len(nrow(s))) {
    lines<-c(lines,paste0("## ",s$prompt[i],"  /  ",s$maximum[i]," characters"),
       "",unname(ctx$text[i]),"")
  }
  studies<-ctx$feature
  refs<-vapply(seq_len(nrow(studies)),function(i){
    if(is.na(studies$pmid[i]))return(paste0("- ",studies$lane[i],"  /  No qualifying paper"))
    paste0("- ",studies$lane[i],"  /  ",studies$title[i],"  /  https://pubmed.ncbi.nlm.nih.gov/",studies$pmid[i],"/")
  },character(1))
  lines<-c(lines,"## Paper references","",refs,"",paste("Issue key =",ctx$key))
  writeLines(enc2utf8(lines),file.path(dir,"Front_page.md"),useBytes=TRUE)
  readr::write_excel_csv(label_rows(ctx),file.path(dir,"Table_labels.csv"))
  if(!is.null(ctx$slides))readr::write_excel_csv(deck_rows(ctx$slides,ctx),file.path(dir,"Slide_text.csv"))
}
read_note_inputs <- function(ctx,folder) {
  file<-file.path(folder,"Front_page.md")
  stopif(!file.exists(file),"This run has no note inputs. Build the note from the saved snapshot.")
  lines<-trimws(readLines(file,encoding="UTF-8",warn=FALSE))
  one<-function(label){
    ll<-lines[startsWith(lines,paste(label,"="))]
    stopif(length(ll)!=1L,"Keep a single ",label," line in Front_page.md.")
    trimws(sub("^[^=]*=","",ll))
  }
  stopif(!identical(one("Issue key"),ctx$key)||!identical(issue_key(ctx),ctx$key),
         "Front_page.md belongs to a different issue. Use its matching saved data.")
  status<-tolower(one("Status"))
  stopif(!status%in%c("draft","reviewed"),"Status in Front_page.md must be Draft or Reviewed.")
  spec<-copy_spec()
  cuts<-which(startsWith(lines,"## "))
  expected<-c(paste0("## ",spec$prompt,"  /  ",spec$maximum," characters"),"## Paper references")
  stopif(!identical(str_squish(lines[cuts]),str_squish(expected)),
         "Keep all headings in their original order in Front_page.md.")
  texts<-vapply(seq_len(nrow(spec)),function(i)
      str_squish(paste(lines[seq_along(lines)>cuts[i]&seq_along(lines)<cuts[i+1L]],collapse=" ")),character(1))
  ctx$text<-setNames(texts,spec$field)
  ctx$reviewed<-status=="reviewed"
  file<-file.path(folder,"Table_labels.csv")
  if(file.exists(file)){
    v<-txt_csv(file)
    ref<-label_rows(ctx)
    stopif(!identical(names(v),names(ref))||!identical(v$figure,as.character(ref$figure))||
            !identical(v$row,as.character(ref$row)),"Keep the figure and row numbers in Table_labels.csv.")
    v$label<-str_squish(v$label)
    stopif(anyNA(v$label)||any(nchar(v$label)<1|nchar(v$label)>22),
         "Use 1 to 22 characters per label in Table_labels.csv.")
    for(i in seq_along(ctx$labels))ctx$labels[[i]]<-v$label[v$figure==i]
  }
  if(!is.null(ctx$slides))ctx$slides<-deck_apply(ctx$slide_auto,ctx,file.path(folder,"Slide_text.csv"),required=TRUE)
  check_copy(ctx)
  ctx
}

