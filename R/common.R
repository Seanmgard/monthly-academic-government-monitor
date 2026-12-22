# Shared primitives. Dates are calendar dates. Month keys are ISO strings.
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(stringr); library(readr)
  library(httr2); library(xml2)
})
stopif <- function(bad, ...) if (isTRUE(bad)) stop(...,call.=FALSE)
require_cols <- function(x, cols, label="data") {
  absent <- setdiff(cols,names(x))
  stopif(length(absent)>0,label, " missing ",paste(absent,collapse=", "))
  invisible(x)
}
ym <- function(d) substr(as.character(d),1,7)
first_day <- function(m) as.Date(paste0(ym(m),"-01"))
shift <- function(m,n) format(seq(first_day(m),by=paste(n,"months"),length.out=2)[2],"%Y-%m")
last_day <- function(m) first_day(shift(m,1))-1
months_to <- function(m,n) rev(format(seq(first_day(m),by="-1 month",length.out=n),"%Y-%m"))
span <- function(a,b) format(seq(first_day(a),first_day(b),by="month"),"%Y-%m")
clean <- function(x) str_squish(coalesce(as.character(x),""))
join_txt <- function(x,sep=" | ") paste(unique(x[!is.na(x)&x!=""]),collapse=sep)
terms_of <- function(x) {x<-trimws(strsplit(clean(x),",",fixed=TRUE)[[1]]);unique(x[nzchar(x)])}
token <- function(x) {v<-unique(unlist(strsplit(x,"[, |]+")));paste(sort(v[!is.na(v)&nzchar(v)]),collapse=" ")}
sha <- function(f) digest::digest(file=f,algo="sha256")
now_utc <- function() format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC")
mkdir <- function(x) {dir.create(x,recursive=TRUE,showWarnings=FALSE);x}
check_unique <- function(x,key) {
  require_cols(x,key)
  stopif(anyNA(x[key])||anyDuplicated(x[key])>0,paste(key,collapse=" + ")," missing or duplicated")
}
csv <- function(x,f) {mkdir(dirname(f));write_csv(x,f,na="");invisible(f)}
txt_csv <- function(f) read_csv(f,col_types=cols(.default="c"),na=character(),show_col_types=FALSE,progress=FALSE)
cache_home <- Sys.getenv("MONITOR_CACHE",unset="cache")
# Network calls have bounded retries, a per-host request interval and immutable cache keys.
# API credentials are confined to the request body and never form part of audit records.
clock_env <- new.env(parent=emptyenv())
pause_host <- function(host,seconds) {
  now <- as.numeric(Sys.time())
  previous <- clock_env[[host]]
  if (!is.null(previous) && now-previous<seconds) Sys.sleep(seconds-(now-previous))
  clock_env[[host]] <- as.numeric(Sys.time())
}
get_bytes <- function(url, query=list(), post=NULL, form=NULL, spacing=.3) {
  r <- request(url) |> req_user_agent("AcademicGovernmentMonitor/3.0 (public research reporting)") |>
    req_timeout(150) |> req_error(is_error=function(resp) FALSE)
  if(length(query)) r <- do.call(req_url_query,c(list(r),query))
  if(!is.null(post)) r <- req_body_json(r,post,auto_unbox=TRUE,null="null")
  if(!is.null(form)) r <- do.call(req_body_form,c(list(r),form))
  host <- sub("^https?://([^/]+).*","\\1",url)
  for (i in 1:6) {
    pause_host(host,spacing)
    resp <- tryCatch(req_perform(r),error=function(e) NULL)
    code <- if(is.null(resp)) 0L else resp_status(resp)
    if(code==200L && length(resp_body_raw(resp))>0) return(resp_body_raw(resp))
    if(!code %in% c(0,200,408,425,429,500,502,503,504,520,524) || i==6) {
      why <- if(!is.null(resp)&&is.null(form)) substr(resp_body_string(resp),1,275) else "Check connection or request parameters"
      stop(host, " HTTP ",code,": ",why,call.=FALSE)
    }
    delay <- if(code>0) suppressWarnings(as.numeric(resp_header(resp,"retry-after"))) else NA
    Sys.sleep(if(length(delay)&&is.finite(delay)) max(delay,1) else min(2^i,55))
  }
}
# Reuse completed chunks on restarts. Each vintage has a separate cache for mutable periods.
cache_eval <- function(key,fun) {
  f<-file.path(cache_home,paste0(key,".rds"))
  if(file.exists(f))return(readRDS(f))
  mkdir(dirname(f))
  val<-fun()
  tmp<-tempfile(tmpdir=dirname(f))
  saveRDS(val,tmp)
  stopif(!file.rename(tmp,f),"Could not write cache ",f)
  val
}
fetch <- function(key, url,query=list(),post=NULL,form=NULL,spacing=.3) {
  cache_eval(key,function()get_bytes(url,query,post,form,spacing))
}
decode <- function(bytes,simple=TRUE) jsonlite::fromJSON(rawToChar(bytes),simplifyVector=simple,flatten=TRUE)
revkey <- function(m,asof,freeze_before) if(m<freeze_before) "history" else asof
same_month <- function(x,m) stopif(anyNA(x)||any(ym(x)!=m),"Out-of-window rows for ",m)
scalar <- function(x,default=NA_character_) if(is.null(x)||!length(x)) default else x[[1]]
