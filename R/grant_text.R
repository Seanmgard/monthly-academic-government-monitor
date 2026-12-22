# NIH application-level title and abstract screen. Retain flags, not abstracts.
# The literal keyword rows and product-name rows are independent.
grant_dictionary <- function() {
  tibble::tribble(
    ~code, ~name, ~owner, ~ticker, ~prefilter, ~expr, ~context,
    "MS","Mass spectrometry","","","spectrom","mass[ -]+spectrometry","",
    "CT","ctDNA","","","ctdna","ctdna","",
    "N6","NovaSeq 6000","Illumina","ILMN","novaseq","novaseq[ -]*6000","",
    "NX","NovaSeq X family","Illumina","ILMN","novaseq","novaseq[ -]*x(?:[ -]*plus)?","",
    "MI","MiSeq","Illumina","ILMN","miseq","miseq(?:dx|[ -]*i100(?:[ -]*plus)?)?","",
    "SQ","Sequel II","PacBio","PACB","sequel","sequel[ -]*(?:ii|2)e?","",
    "RV","Revio","PacBio","PACB","revio","revio","pac[ -]?bio|pacific biosciences|hifi|smrt|sequenc|long[ -]read",
    "VE","Vega","PacBio","PACB","vega","vega","pac[ -]?bio|pacific biosciences|smrt[ -]?(?:cell|sequenc)",
    "VI","Visium","10x Genomics","TXG","visium","visium","",
    "XE","Xenium","10x Genomics","TXG","xenium","xenium","",
    "AT","Atera","10x Genomics","TXG","atera","atera","10[x×] genomics|10xgenomics|chromium|visium|xenium",
    "CX","CosMx","Bruker","BRKR","cosmx","cosmx","",
    "GX","GeoMx","Bruker","BRKR","geomx","geomx","",
    "UG","UG 100","Ultima Genomics","","ug","ug[ -]*100","ultima|genom|sequenc",
    "AV","AVITI","Element Biosciences","","aviti","aviti(?:24)?",""
  )
}
# Match whole tokens, with line breaks normalised. A separator prevents a phrase
# from being joined across the boundary between title and abstract.
grant_screen <- function(title,abstract,rules=grant_dictionary()){
  stopif(length(title)!=length(abstract),"Check NIH abstract join.")
  a<-as.character(abstract)
  ok<-!is.na(a) & nzchar(trimws(a)) & !(trimws(a)%in%c("N/A","NA","NULL","Not Available","No Abstract Available"))
  a[!ok]<-""
  txt<-stringi::stri_trans_tolower(paste(coalesce(as.character(title),""),"|",a),locale="en")
  txt<-stringi::stri_replace_all_regex(txt,"[‐‑‒–—−]","-")
  txt<-stringi::stri_replace_all_regex(txt,"\\s+"," ")
  out<-rep("",length(txt))
  for(i in seq_len(nrow(rules))){
    picks<-which(stringi::stri_detect_fixed(txt,rules$prefilter[i]))
    if(!length(picks))next
    picks<-picks[grepl(paste0("(?<![a-z0-9])(?:",rules$expr[i],")(?![a-z0-9])"),txt[picks],perl=TRUE,useBytes=TRUE)]
    if(nzchar(rules$context[i]))picks<-picks[grepl(rules$context[i],txt[picks],perl=TRUE,useBytes=TRUE)]
    if(length(picks))out[picks]<-paste0(out[picks],ifelse(nzchar(out[picks]),"|",""),rules$code[i])
  }
  tibble(mention_ids=out,abstract_available=ok)
}
grant_labels<-function(codes,rules=grant_dictionary(),vendors=FALSE){
  u<-unique(codes)
  labels<-vapply(strsplit(u,"|",fixed=TRUE),function(c){
    i<-match(c,rules$code)
    if(vendors)return(join_txt(rules$owner[i]))
    join_txt(rules$name[i])
  },character(1))
  unname(na_if(labels[match(codes,u)],""))
}
grant_matches <- function(n,rules) {
  x<-n |>filter(reason=="In scope",nzchar(mention_ids)) |>
    select(appl_id,fy,month,amount,mention_ids,abstract_available) |>
    tidyr::separate_longer_delim(mention_ids,delim="|") |>
    rename(code=mention_ids) |> left_join(select(rules,code,name,owner,ticker),by="code",relationship="many-to-one") |>
    mutate(url=paste0("https://reporter.nih.gov/project-details/",appl_id))
  stopif(anyNA(x$name),"NIH mention code missing from dictionary.")
  check_unique(x,c("appl_id","code"))
  arrange(x,desc(month),appl_id,code)
}
grant_text_coverage<-function(n){
  g<-n |>filter(reason=="In scope")
  stopif(anyNA(g$abstract_available)||anyNA(g$mention_ids),"Unscreened NIH record.")
  k<-g |>group_by(fy) |>summarise(notices=n(),with_abstract=sum(abstract_available),
    title_only=sum(!abstract_available),coverage=mean(abstract_available),
    notices_matched=sum(nzchar(mention_ids)),.groups="drop")
  stopif(any(k$coverage<.95),"NIH abstract coverage below 95%. Check for a field change.")
  k
}
