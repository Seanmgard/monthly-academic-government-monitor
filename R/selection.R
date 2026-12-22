# Three fixed topics. Rank within a rule tier by score, then EDAT, then PMID.
# If a tier has no match, expand within that topic only. Never carry over a stale paper.
select_reading<-function(s) {
  u<-s$papers |> filter(month==s$end,in_panel,!older_deposit,!review_article,
    !str_detect(types,"Published Erratum|Editorial|Comment|Letter|News"),nzchar(title))
  hit<-function(id)u$pmid%in%s$hits$pmid[s$hits$ID%in%id]
  dx<-hit(c("D08","D09"))&u$clinical_evidence
  named_dx<-hit(sprintf("D%02d",1:5))
  seq<-hit(c("G03","G04","G05","G09"))&u$comparison
  tandem<-hit(c("G03","G04"))&hit("G05")
  prot<-hit(c("A01","A05","A07"))&u$comparison &
       str_detect(paste(u$title,u$topics),regex("proteo|plasma protein|Olink",TRUE))
  tiers<-list(case_when(dx&named_dx~1L,dx~2L,TRUE~0L),
              case_when(seq&tandem~1L,seq~2L,TRUE~0L),
              case_when(prot&hit("A01")&hit("A07")~1L,prot~2L,TRUE~0L))
  labels<-c("Diagnostics","Long reads","Proteomics")
  used<-character();out<-list()
  for(i in 1:3) {
    xx<-u |>mutate(slot=i,lane=labels[i],tier=tiers[[i]]) |>
      filter(tier>0,!pmid%in%used) |>arrange(tier,desc(score),desc(edat),pmid) |>
      slice_head(n=5) |> mutate(position=row_number(),featured=position==1L) |>
      select(slot,lane,tier,position,featured,pmid,score,edat,title,journal,first_author,epub,issue_date,
        named,topics,comparison,clinical_evidence,url)
    if(nrow(xx))used<-c(used,xx$pmid[1])
    out[[i]]<-xx
  }
  bind_rows(out)
}
