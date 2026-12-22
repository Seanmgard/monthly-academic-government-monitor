# Run after sourcing run_monitor.R. Smoke-test the offline slide release and editing path.
source("R/load.R",encoding="UTF-8")
folder<-latest_run("example")
x<-readRDS(file.path(folder,"Support","issue.rds"))
p<-x$slides
stopifnot(x$reviewed,isTRUE(attr(p,"custom")),length(p)==12L,
          sum(map_lgl(p,~!is.null(.x$chart)))==9L,
          identical(names(p)[11:12],c("europe","national")),
          nrow(attr(p,"pubmed"))==56L)
b<-attr(p,"bridge")
stopifnot(sum(b$abstract_coverage$notices)==179635L,
          sum(b$abstract_coverage$with_abstract)==179566L,
          identical(as.integer(b$totals),c(3717L,5192L)),
          identical(as.integer(b$reviewed),c(434L,1050L)))
xg<-filter(p$mentions$table$raw,code=="10x Genomics",period=="FY26")
stopifnot(nrow(xg)==1,xg$awards==63L,xg$dollars==35646965)
m<-grant_screen(c("Mass-spectrometry", "clinical", "Sequel IIe data","Vega", "MiSeq", "previous",
                "AVITI24", "NovaSeq X Plus", "R01", "MGH", "Therapeutic"),
     c("Visium and Xenium", "ctDNA results","PacBio", "unrelated", NA_character_, "previous",
       "Element","NovaSeq 6000","GeOmX","N/A","reaction"))
stopifnot(identical(m$mention_ids,c("MS|VI|XE","CT","SQ","","MI","","AV","N6|NX","GX","","")),
          !m$abstract_available[5],!m$abstract_available[10],
          identical(grant_labels("VI|XE",vendors=TRUE),"10x Genomics"))
tmp<-mkdir(tempfile());f<-file.path(tmp,"Slide_text.csv")
text<-deck_rows(p,x)
text$text[1]<-"An edited investment takeaway."
csv(text,f)
v<-deck_apply(x$slide_auto,x,f,TRUE)
stopifnot(v$view$sub==text$text[1],identical(p$view$table,v$view$table))
text$issue[1]<-"wrong vintage"
csv(text,f)
stopifnot(inherits(try(deck_apply(x$slide_auto,x,f,TRUE),silent=TRUE),"try-error"))
# Test all fiscal cutoffs. FYTD columns get explicit month bounds. All other columns are 12 months.
mt<-read_csv(file.path(folder,"Support","data","nih_matches.csv"),na=character(),col_types=cols(appl_id="c",.default=col_guess()),show_col_types=FALSE)
attr(mt,"rules")<-grant_dictionary()
for(mo in months_to("2026-11",12)){
 w<-dnotice(mt,mo)
 stopifnot(max(unlist(w$periods))==mo,min(unlist(w$periods))>=shift(mo,-37),
    all(lengths(w$periods)[seq_along(w$fy)]==12),all(w$table$raw$through<=mo),
    length(w$periods)%in%3:4)
 dtable_data(w$table,505,313)
}
x$reviewed<-FALSE
pdf<-file.path(tmp,"preview.pdf")
scene<-deck_draw(x$slide_auto,x,pdf)
stopifnot(length(scene)==12L,pdftools::pdf_info(pdf)$pages==12L,
   all(grepl("DRAFT",pdftools::pdf_text(pdf))))
unlink(tmp,recursive=TRUE)
message("Verified the 12-slide release, fiscal cutoffs, preview, copy edits, grant flags and distinct company totals.")
