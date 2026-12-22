# Each fetch is a new vintage. Build in a staging folder and promote only complete work.
next_path<-function(folder,tag){
  path<-file.path(folder,tag)
  if(!file.exists(path))return(path)
  stamp<-paste0(path,"_",format(Sys.time(),"%Y%m%d_%H%M%S"))
  if(!file.exists(stamp))return(stamp)
  n<-2L
  while(file.exists(paste0(stamp,"_",n)))n<-n+1L
  paste0(stamp,"_",n)
}
save_snapshot<-function(s,root="snapshot"){
  mkdir(root);p<-next_path(root,paste0(s$end,"_",s$asof))
  stage<-mkdir(tempfile(".snapshot_",tmpdir=root))
  f<-file.path(stage,"source_tables.rds")
  saveRDS(s,f,compress="gzip");writeLines(sha(f),file.path(stage,"SHA256"))
  stopif(!file.rename(stage,p),"Could not promote snapshot")
  p
}
load_snapshot<-function(path){
  f<-file.path(path,"source_tables.rds")
  stopif(!file.exists(f),"Missing snapshot ",path)
  stopif(!identical(readLines(file.path(path,"SHA256"),warn=FALSE)[1],sha(f)),"Snapshot checksum mismatch.")
  readRDS(f)
}
latest_run <- function(output="output",required=TRUE){
  current<-file.path(output,"Current")
  # The separate EU-only entry point retains its own dated output and pointer.
  if(dir.exists(current))return(current)
  ptr<-file.path(output,"LATEST.txt")
  if(file.exists(ptr)){
    p<-file.path(output,readLines(ptr,n=1L,warn=FALSE))
    if(dir.exists(p))return(p)
  }
  if(required)stop("No completed run. Use refresh_month.R first.",call.=FALSE)
  NULL
}
book_name <- function(ctx=NULL)"Monitor_Data.xlsx"

# Every run is built out of view. Keep the last usable release (including user
# changes) and only promote the replacement once all requested files exist.
promote_data <- function(stage,output) {
  target<-file.path(output,"Current");previous<-NULL
  if(dir.exists(target)){
    idfile<-file.path(target,"Support","Run_ID.txt")
    stopif(!file.exists(idfile),"The Current folder is not a monitor release. Choose a different output folder.")
    id<-readLines(idfile,n=1L,warn=FALSE)
    stopif(length(id)!=1L||!grepl("^[0-9_-]+$",id),"Review the saved run ID before replacing Current.")
    previous<-next_path(mkdir(file.path(output,"Archive")),id)
    stopif(!file.rename(target,previous),"Close any open output files. The current issue remains in place.")
  }
  if(!file.rename(stage,target)){
    if(!is.null(previous)&&!file.rename(previous,target))
      stop("The previous issue is safe in ",previous,". Restore its directory before retrying.",call.=FALSE)
    stop("Could not update Current. Close the output files and retry.",call.=FALSE)
  }
  target
}
render_issue <- function(ctx,note,europe){
  check_copy(ctx)
  charts<-file.path(mkdir(note),"charts")
  mkdir(europe)
  artwork(ctx,charts)
  lead<-if(ctx$reviewed)"" else "DRAFT_"
  base<-file.path(note,paste0(lead,"Academic_Government_Monitor_",ctx$end))
  deck_render(ctx,note,base)
  base_brief<-file.path(note,paste0(lead,"Academic_Government_Brief_",ctx$end))
  note_word(ctx,paste0(base_brief,".docx"),charts)
  note_web(ctx,paste0(base_brief,".html"),charts)
  europe_page(ctx,file.path(europe,paste0(lead,"European_Academic_Funding_",ctx$end,".pdf")))
  institutes_page(ctx,file.path(europe,paste0(lead,"Health_Institute_Funding_",ctx$end,".pdf")))
  state_pages(ctx,file.path(europe,paste0(lead,eu27_name(ctx),".pdf")))
  invisible(base)
}
finish_note <- function(directory=NULL,output="output"){
  if(is.null(directory))directory<-latest_run(output)
  src<-file.path(directory,"Support","issue.rds")
  stopif(!file.exists(src),"Choose a completed run with a Support folder.")
  ctx<-read_note_inputs(readRDS(src),file.path(directory,"Note"))
  kind<-if(ctx$reviewed)"Final" else "Preview"
  dest<-next_path(directory,paste0(kind,"_",ctx$end))
  tmp<-mkdir(tempfile(".review_",tmpdir=directory))
  on.exit(if(dir.exists(tmp))unlink(tmp,recursive=TRUE),add=TRUE)
  message("Rendering from the saved issue. No data calls or workbook reads.")
  render_issue(ctx,tmp,file.path(tmp,"Europe"))
  editorial_csv(ctx,file.path(tmp,"editorial.csv"))
  writeLines(c(paste("Issue key",ctx$key),paste("Rendered",now_utc()),paste("Review state",kind),
    "The data workbook and the EU workbook remain in the parent run."),file.path(tmp,"release.txt"))
  stopif(!file.rename(tmp,dest),"Cannot promote the rendered files.")
  message("Saved ",normalizePath(dest))
  invisible(list(directory=dest,reviewed=ctx$reviewed))
}
# Additional documentation lives outside the seven sheets.
save_workbook_details <- function(tables,path,book){
  csv(table_grid(tables),file.path(path,"Workbook_tables.csv"))
  meta<-imap_dfr(tables,function(t,k){
     cols<-names(t)
     tibble(sheet=k,table=data_names[[k]],position=seq_along(t),field=cols,
       stored_as=map_chr(t,function(v)if(inherits(v,"Date"))"date" else if(is.numeric(v))"number" else typeof(v)),
       format=map2_chr(t,cols,data_kind))
  })
  csv(meta,file.path(path,"Workbook_fields.csv"))
  writeLines(paste(sha(book),basename(book)),file.path(path,"Workbook_SHA256.txt"))
}
run_monitor<-function(mode=c("replay","refresh"),end=NULL,inputs="inputs",output="output",
     snapshot=NULL,issues="issues",fresh_cache=FALSE,snapshot_root="snapshot",
     excel_months=NULL,data_only=FALSE){
  mode<-match.arg(mode)
  check_excel_months(excel_months)
  stopif(!is.logical(data_only)||length(data_only)!=1L||is.na(data_only),"Use TRUE or FALSE for data_only.")
  if(mode=="refresh"&&is.null(end))end<-shift(ym(Sys.Date()),-1)
  if(mode=="replay"&&is.null(end)&&is.null(snapshot))end<-"2026-11"
  if(mode=="refresh") {
    if(fresh_cache) {
      old<-cache_home
      assign("cache_home",file.path(old,format(Sys.time(),"%Y%m%d_%H%M%S")),envir=environment(get_bytes))
      on.exit(assign("cache_home",old,envir=environment(get_bytes)),add=TRUE)
    }
    message("Refreshing the full source panel for ",end)
    s<-collect(end,inputs=inputs,reuse=!fresh_cache,seed_file=if(fresh_cache)NULL else seed_path(snapshot_root,end))
  }else {
    if(is.null(snapshot))snapshot<-file.path(snapshot_root,end)
    message("Using the saved source snapshot in ",snapshot)
    s<-load_snapshot(snapshot)
    if(is.null(end))end<-s$end
    stopif(end!=s$end,"Snapshot and issue months differ.")
  }
  d<-analyse(s)
  saved_copy<-if(mode=="replay")file.path(issues,paste0(end,".csv")) else NULL
  ctx<-editorial(figure_set(s,d),saved_copy)
  old_dir<-latest_run(output,FALSE)
  prior<-if(!is.null(old_dir))file.path(old_dir,"Support") else NULL
  prior_id<-if(!is.null(prior)&&file.exists(file.path(prior,"Run_ID.txt")))
    readLines(file.path(prior,"Run_ID.txt"),n=1L,warn=FALSE) else "none"
  z<-source_tables(s,d,ctx,prior)
  if(!data_only){
    custom<-if(mode=="replay")file.path(issues,paste0(end,"_slides.csv")) else NULL
    ctx<-deck_attach(ctx,z,s,custom)
  }
  if(nrow(z$revisions))z$revisions$previous_run<-prior_id
  failed<-filter(z$validation,result!="PASS")
  stopif(nrow(failed)>0,"Review the following data checks: ",paste(failed$check,collapse=", "))
  message(nrow(z$validation)," data checks passed.")
  if(mode=="refresh"){
    snapshot<-save_snapshot(s,snapshot_root)
    message("Saved reusable snapshot in ",snapshot)
  }
  mkdir(output)
  tmp<-mkdir(tempfile(".building_",tmpdir=output))
  on.exit(if(dir.exists(tmp))unlink(tmp,recursive=TRUE),add=TRUE)
  aux<-mkdir(file.path(tmp,"Support"))
  run_id<-paste0(end,"_",s$asof,"_",format(Sys.time(),"%Y%m%d_%H%M%S"))
  writeLines(run_id,file.path(aux,"Run_ID.txt"))
  writeLines(c(paste("Mode",mode),paste("Issue",end),paste("Assembled",s$asof),
      paste("Snapshot",snapshot),paste("Snapshot SHA256",sha(file.path(snapshot,"source_tables.rds"))),
      paste("Inputs SHA256",s$cfg$fingerprint),paste("Issue key",ctx$key),
      paste("Earlier issue",prior_id),paste("Checks",nrow(z$validation)),
      paste("Excel history in months",if(is.null(excel_months))"all" else excel_months),
      paste("NIH text through",if(is.null(s$mention_asof))s$core_asof else s$mention_asof),
      paste("Data only",data_only),paste("Reviewed example",ctx$reviewed),
      grep("^(BLAS|LAPACK)",capture.output(sessionInfo()),value=TRUE,invert=TRUE)),file.path(aux,"build.txt"))
  saveRDS(ctx,file.path(aux,"issue.rds"))
  write_tables(z,aux)
  message("Preparing source tables for Excel.")
  tabs<-excel_window(flat_tables(z),end,ctx$eu_end,excel_months)
  f<-file.path(tmp,book_name())
  write_data_book(tabs,f)
  save_workbook_details(tabs,aux,f)
  tbl<-table_grid(tabs)
  rm(tabs)
  if(!data_only){
    eu<-mkdir(file.path(tmp,"Europe"));note<-mkdir(file.path(tmp,"Note"))
    message("Building the separate EU workbook and the note.")
    review_book(ctx,z,file.path(eu,paste0(eu27_name(ctx),".xlsx")),eu_only=TRUE)
    write_note_inputs(ctx,note)
    render_issue(ctx,note,eu)
  }
  dest<-promote_data(tmp,output)
  book<-file.path(dest,book_name())
  message("Workbook ready at ",normalizePath(book))
  if(!data_only)message("The note and its optional text edits are in ",normalizePath(file.path(dest,"Note")))
  missed<-filter(z$national_status,!loaded)
  if(nrow(missed))message("Missing national data for ",paste(missed$country,collapse=", "),
                          ". See Support/data/national_status.csv.")
  invisible(list(directory=dest,workbook=book,snapshot=snapshot,tables=tbl,checks=z$validation,
        reviewed=ctx$reviewed,monthly=z$monthly,topics=d$publications$topics,papers=s$papers,grants=s$grants,shortlist=d$shortlist))
}

