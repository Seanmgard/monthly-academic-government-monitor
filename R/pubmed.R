eutils <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"
fields <- c("Title/Abstract"="tiab","Affiliation"="ad","Title"="ti","MeSH"="mh")
compile_query <- function(keywords,also="",also2="",exclude="",field="Title/Abstract") {
  stopif(!field %in% names(fields),"Invalid PubMed field ",field)
  clause<-function(x) {
    terms<-terms_of(x)
    if(!length(terms))return("")
    stopif(any(grepl('["\\[\\]\\r\\n]',terms,perl=TRUE)),"Use comma-separated terms without quotes or field syntax")
    paste0("(",paste0('"',terms,'"[' ,fields[[field]],']',collapse=" OR "),")")
  }
  must<-vapply(c(keywords,also,also2),clause,character(1),USE.NAMES=FALSE)
  stopif(!nzchar(must[1]),"An enabled search has no keywords")
  q<-paste(must[must!=""],collapse=" AND ");omit<-clause(exclude)
  if(nzchar(omit)) paste0("(",q,") NOT ",omit) else q
}
prepare_panel<-function(p) {
  require_cols(p,c("ID","Topic","Scope","Tickers","Keywords","Also include","Also include 2","Exclude","Search in","Workflow","Enabled"))
  p<-p |> mutate(across(everything(),clean))
  stopif(any(!tolower(p$Enabled)%in%c("yes","no")),"Enabled must be Yes or No")
  p<-p |> filter(tolower(Enabled)=="yes")
  stopif(!nrow(p)||any(p$Topic==""|p$ID==""|p$Tickers==""|p$Workflow==""),"Empty panel or missing search labels")
  stopif(any(!p$Scope%in%c("Named","Theme","Institution")),"Check Scope")
  check_unique(p,"ID");check_unique(p,"Topic")
  p |> mutate(Tickers=map_chr(Tickers,token),query=pmap_chr(list(Keywords,`Also include`,`Also include 2`,Exclude,`Search in`),compile_query))
}
pm_api<-function(endpoint,form,key) {
  api<-Sys.getenv("NCBI_API_KEY");email<-Sys.getenv("NCBI_EMAIL")
  form$tool<-"AcademicGovernmentMonitor";form$db<-"pubmed"
  if(nzchar(api))form$api_key<-api
  if(nzchar(email))form$email<-email
  fetch(key,paste0(eutils,endpoint,".fcgi"),form=form,spacing=if(nzchar(api)) .14 else .41)
}
# Split ranges before the 10,000-PMID PubMed ESearch ceiling. A true zero is retained.
search_ids<-function(q,a,b,rev) {
  f<-list(term=q,datetype="edat",mindate=format(a,"%Y/%m/%d"),maxdate=format(b,"%Y/%m/%d"),
          retmode="json",retmax="9999")
  key<-paste("esearch",rev,digest::digest(f,algo="sha256"),sep="/")
  bytes<-pm_api("esearch",f,key)
  res<-decode(bytes,FALSE)$esearchresult
  stopif(is.null(res$count),"PubMed search failed for ",q)
  n<-as.integer(res$count)
  if(n>9999L) {
    stopif(a==b,"Over 9,999 hits in a day; tighten the search.")
    mid<-a+floor(as.numeric(b-a)/2)
    first<-search_ids(q,a,mid,rev);second<-search_ids(q,mid+1,b,rev)
    ids<-c(first$ids,second$ids)
    stopif(length(ids)!=n || anyDuplicated(ids)>0,"PubMed changed during a split search")
    return(list(ids=ids,audit=bind_rows(first$audit,second$audit)))
  }
  ids<-as.character(unlist(res$idlist))
  stopif(length(ids)!=n||anyDuplicated(ids)>0,"ESearch truncated the result")
  warnings<-join_txt(c(unlist(res$errorlist),unlist(res$warninglist)))
  list(ids=ids,audit=tibble(start=as.character(a),end=as.character(b),records=n,
    translated=scalar(res$querytranslation,""),warnings=warnings,query=q,hash=digest::digest(bytes,algo="sha256",serialize=FALSE)))
}
search_panel<-function(panel,months,asof,freeze_before) {
  # Fixed historical blocks permit cheap incremental refreshes without moving EDAT boundaries.
  blocks<-split(months,ifelse(months>=freeze_before,"recent",substr(months,1,4)))
  pieces<-map(seq_len(nrow(panel)),function(i) {
    p<-panel[i,]
    r<-map(blocks,function(mm)search_ids(p$query,first_day(min(mm)),last_day(max(mm)),revkey(max(mm),asof,freeze_before)))
    ids<-as.character(unlist(map(r,"ids"),use.names=FALSE));stopif(anyDuplicated(ids)>0,"Overlapping PubMed windows")
    a<-bind_rows(map(r,"audit")) |> mutate(ID=p$ID,.before=1)
    message(sprintf("%s  %6d  %s",p$ID,length(ids),p$Topic), if(any(!a$warnings%in%c("","No items found.")))"   [check translation]" else "")
    list(hits=tibble(ID=p$ID,pmid=ids),audit=a,recent_ids=r[["recent"]]$ids)
  })
  list(hits=bind_rows(map(pieces,"hits")),audit=bind_rows(map(pieces,"audit")),
       recent_ids=unique(unlist(map(pieces,"recent_ids"),use.names=FALSE)))
}
parse_pm <- function(bytes) {
  doc<-read_xml(bytes,options=c("NOBLANKS","NONET","HUGE"))
  a<-xml_find_all(doc,"/PubmedArticleSet/PubmedArticle")
  if(!length(a))return(list(papers=tibble(pmid=character()),grants=tibble(pmid=character(),grant_id=character(),agency=character(),country=character())))
  mc<-xml_find_first(a,"./MedlineCitation"); art<-xml_find_first(mc,"./Article")
  text1<-function(node,path) clean(xml_text(xml_find_first(node,path)))
  texts<-function(node,path,sep=" | ") {
    z<-xml_find_all(node,path,flatten=FALSE)
    vapply(z,function(v)join_txt(xml_text(v),sep),character(1))
  }
  ymd_xml<-function(node) {
    y<-text1(node,"./Year");m<-text1(node,"./Month");d<-text1(node,"./Day")
    m<-ifelse(m%in%month.abb,match(m,month.abb),m)
    paste0(y,ifelse(nzchar(m),paste0("-",str_pad(m,2,pad="0")),""),ifelse(nzchar(d),paste0("-",str_pad(d,2,pad="0")),""))
  }
  pmid<-text1(mc,"./PMID")
  ed<-ymd_xml(xml_find_first(a,"./PubmedData/History/PubMedPubDate[@PubStatus='pubmed']"))
  ep<-ymd_xml(xml_find_first(art,"./ArticleDate[@DateType='Electronic']"))
  journal_date<-xml_find_first(art,"./Journal/JournalIssue/PubDate")
  jp<-ymd_xml(journal_date);jp<-ifelse(jp=="",text1(journal_date,"./MedlineDate"),jp)
  author<-xml_find_first(art,"./AuthorList/Author[1]")
  lead<-trimws(paste(text1(author,"./ForeName"),text1(author,"./LastName")))
  lead<-ifelse(nzchar(lead),lead,text1(author,"./CollectiveName"))
  issues<-xml_find_all(mc,"./CommentsCorrectionsList/CommentsCorrections",flatten=FALSE)
  cc<-vapply(issues,function(z)join_txt(xml_attr(z,"RefType")),character(1))
  papers<-tibble(pmid=pmid,edat=ed,month=ym(ed),epub=ep,issue_date=jp,title=text1(art,"./ArticleTitle"),
    journal=text1(art,"./Journal/ISOAbbreviation"),first_author=lead,
    first_affiliation=text1(author,"./AffiliationInfo/Affiliation"),doi=text1(a,"./PubmedData/ArticleIdList/ArticleId[@IdType='doi']"),
    types=texts(art,"./PublicationTypeList/PublicationType"),corrections=cc,mesh=texts(mc,"./MeshHeadingList/MeshHeading/DescriptorName"),
    abstract=texts(art,"./Abstract/AbstractText"," "),url=paste0("https://pubmed.ncbi.nlm.nih.gov/",pmid,"/"))
  g<-xml_find_all(art,"./GrantList/Grant")
  grants<-tibble(pmid=text1(g,"ancestor::MedlineCitation/PMID"),grant_id=text1(g,"./GrantID"),
    agency=text1(g,"./Agency"),country=text1(g,"./Country")) |> distinct()
  list(papers=papers,grants=grants)
}
pm_batch<-function(ids,rev) {
  key<-paste(rev,digest::digest(ids,algo="sha256"),sep="/")
  cache_eval(paste0("parsed_pubmed/",key),function() {
    x<-pm_api("efetch",list(id=paste(ids,collapse=","),retmode="xml",rettype="abstract"),paste0("efetch/",key))
    out<-parse_pm(x)
    check_unique(out$papers,"pmid")
    missing<-setdiff(ids,out$papers$pmid)
    if(length(missing)) {
      book<-xml_text(xml_find_all(read_xml(x,options=c("NONET","HUGE")),"//PubmedBookArticle/BookDocument/PMID"))
      stopif(length(setdiff(missing,book))>0,"Missing PMIDs from EFetch: ",paste(head(missing),collapse=", "))
      out$books<-tibble(pmid=missing,exclusion="Book record")
    }
    out
  })
}
fetch_pm<-function(ids,asof,prior=NULL,freeze_before="0000-00") {
  ids<-sort(unique(ids),decreasing=TRUE)
  keep<-character()
  if(!is.null(prior))keep<-intersect(ids,prior$papers$pmid[prior$papers$month<freeze_before])
  known_books<-if(length(keep)&&identical(prior$vintage,asof))filter(prior$books,pmid%in%ids) else tibble()
  need<-setdiff(ids,c(keep,if(nrow(known_books))known_books$pmid else character()))
  groups<-split(need,ceiling(seq_along(need)/200))
  out<-map(seq_along(groups),function(i) {
    if(i%%10==1||i==length(groups))message("PubMed metadata   ",i," / ",length(groups))
    pm_batch(groups[[i]],asof)
  })
  p<-bind_rows(map(out,"papers"));g<-bind_rows(map(out,"grants"))
  if(length(keep)) {
    p<-bind_rows(p,filter(prior$papers,pmid%in%keep))
    g<-bind_rows(g,filter(prior$grants,pmid%in%keep))
  }
  b<-bind_rows(tibble(pmid=character(),exclusion=character()),known_books,bind_rows(map(out,"books")))
  check_unique(p,"pmid")
  stopif(!setequal(ids,c(p$pmid,b$pmid)),"PMID mismatch after EFetch")
  list(papers=p,grants=g,books=b)
}
# Only match NIH grant identifiers that include activity, institute and six-digit serial.
normalize_core<-function(x) {
  s<-toupper(gsub("[[:space:]-]","",x))
  str_match(s,"^(?:[0-9])?([A-Z][A-Z0-9]{2}[A-Z]{2}[0-9]{6})")[,2]
}
link_nih<-function(grants,awards) {
  valid<-unique(awards$core[!is.na(awards$core)])
  grants |> mutate(core=normalize_core(grant_id),
    nih_agency=str_detect(coalesce(agency,""),regex("\\bNIH\\b|National Institutes of Health",ignore_case=TRUE)),
    match_in_window=nih_agency & !is.na(core) & core %in% valid)
}
paper_labels <- function(papers,hits,panel,seen=character()) {
  tags<-hits |> left_join(select(panel,ID,Topic,Scope,Tickers,Workflow),by="ID",relationship="many-to-one") |>
    group_by(pmid) |> summarise(topics=join_txt(Topic),named=join_txt(Topic[Scope=="Named"]),
      named_tickers=token(Tickers[Scope=="Named"]), watch_tickers=token(Tickers),
      workflows=join_txt(Workflow), has_product_or_theme=any(Scope!="Institution"), .groups="drop")
  papers |> inner_join(tags,by="pmid",relationship="one-to-one") |>
    mutate(named_matches=if_else(named_tickers=="",0L,str_count(named_tickers," ")+1L),
      text=tolower(paste(title,abstract)),comparison=str_detect(text,"head.to.head|benchmark|comparative performance|direct comparison|compared .{2,35} (with|versus)|comparison of"),
      clinical_evidence=str_detect(text,"clinical utility|prospective|multicent(er|re)|external validation|randomi[sz]ed"),
      review_article=str_detect(types,"Review|Meta-Analysis"),
      preprint=str_detect(types,"Preprint")|str_detect(journal,regex("bioRxiv|medRxiv|^Res Sq$",TRUE)),
      notice=str_detect(paste(types,corrections),regex("retract|erratum|expressionofconcern|expression of concern|corrected|correction",TRUE)),
      quantitative=str_detect(text,"[0-9] ?%|[0-9] ?fold|[0-9]×|[0-9] times"),
      recency=if_else(epub!="",ym(epub),if_else(str_detect(issue_date,"^[0-9]{4}-[0-9]{2}"),ym(issue_date),"")),
      older_deposit=recency!="" & recency<ym(as.Date(paste0(month,"-01"))-92),
      in_panel=has_product_or_theme & !notice & !preprint,
      seen_before=pmid%in%seen, read_first=case_when(notice~"Check notice",comparison&named_matches>=2~"Platform comparison",
       clinical_evidence&!review_article~"Clinical evidence",comparison~"Comparison",TRUE~"Other"),
      study_title=str_detect(tolower(title),"compar|benchmark|head.to.head|validation|evaluat|cross.platform|clinical utility|residual disease|circulating tumo|ctdna|mrd"),
      score=4L*study_title+2L*str_detect(topics,"Liquid biopsy MRD|Multi-cancer screening|DIA proteomics|NovaSeq X family|Visium|Xenium|Bruker spatial|PacBio Revio")+5L*(named_matches>=2 & comparison)+3L*clinical_evidence+2L*comparison+2L*quantitative+1L*(named_matches>0)-
        6L*review_article-8L*preprint-20L*notice-4L*older_deposit-8L*seen_before) |> select(-text) |> arrange(desc(month),desc(score),desc(edat),pmid)
}
# Background intake uses all PubMed entries, including records outside the panel.
# It is a scale comparison, not an estimate of addressable market.
pubmed_background<-function(months,asof,freeze) {
  map(months,function(m) {
    a<-format(first_day(m),"%Y/%m/%d");b<-format(last_day(m),"%Y/%m/%d")
    q<-paste0(a,":",b,"[edat]")
    f<-list(term=q,retmode="json",retmax="0")
    key<-paste("background",revkey(m,asof,freeze),m,sep="/")
    r<-decode(pm_api("esearch",f,key),FALSE)$esearchresult
    stopif(is.null(r$count)||as.numeric(r$count)<1,"Invalid PubMed denominator for ",m)
    tibble(month=m,all_pubmed=as.integer(r$count),translation=scalar(r$querytranslation,""))
  }) |>bind_rows() |>mutate(all_3m=r3(all_pubmed),all_yoy=yoy(all_3m))
}
