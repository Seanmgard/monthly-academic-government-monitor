# Source from the project root. Checks the shipped reference snapshot without network access.
source("R/load.R",encoding="UTF-8")
s<-load_snapshot("snapshot/2026-11")
stopifnot(s$end=="2026-11",s$asof=="2026-12-19",s$core_asof=="2026-12-18",nrow(s$cfg$panel)==57L,
    nrow(s$control)==57L,nrow(s$cfg$cohort)==50L,!any(names(s$papers)=="abstract"))
stopifnot(identical(months_to("2024-02",3),c("2023-12","2024-01","2024-02")),
          last_day("2024-02")==as.Date("2024-02-29"),is.na(ratio(3,0)),is.na(ratio(6,-1)),
          identical(compile_query("Visium, Xenium","RNA",exclude="mouse"),
            '(("Visium"[tiab] OR "Xenium"[tiab]) AND ("RNA"[tiab])) NOT ("mouse"[tiab])'))
stopifnot(all(normalize_core(c("R01 GM130709","5R01GM130709-02"))=="R01GM130709"))
d<-analyse(s);b<-figure_set(s,d);ctx<-editorial(b,"issues/2026-11.csv")
qc<-validation_table(s,d,ctx)
stopifnot(nrow(qc)==185,all(qc$result=="PASS"),ctx$reviewed,
  identical(ctx$feature$pmid,c("43014086","43046934","43040434")),
  identical(rounded(ctx$summary$current,3),c(11.514,5.223,5192,2077,168,236,199.328,1293,93,3.724)),
  identical(ctx$meta$headline,c("+0.1%","+3.4%","+39.7%","+67.6%","+31.3%","-53.7%","+34.4%","+86.8%","+93.8%","-1.2%")),
  d$nsf$records[d$nsf$month=="2025-10"]==0,
  all(d$nih$new_rp[d$nih$month%in%c("2025-10","2025-11")]==0),
  all(d$breadth$summary$recipients==50))
stopifnot(!editorial(b)$reviewed,nrow(source_register(s))==45,same_definitions(get_inputs(),s$cfg))
altered<-get_inputs(); altered$panel$ID[1]<-"Changed"
stopifnot(!same_definitions(altered,s$cfg))
e<-s$europe
stopifnot(identical(e$cut,"2026-09"),europe_end("2027-01")=="2026-11",
    identical(e$releases$release,c("2026-11-27","2026-12-02")),
    identical(names(eu27)[names(eu27)=="EL"],"EL"),!any(e$eu$country%in%c("GB","UK","CH")),
    nrow(d$europe$geo_month)==2592,nrow(d$europe$monthly)==48,nrow(b$ex[[10]])==24,
    all(abs(b$tables[[10]]$current-c(3.723752572,571.039014,729.653768098,276.46564662,294.573367,168,511))<.0001),
    identical(pct(b$tables[[10]]$yoy),c("-1.2%","-11.0%","+11.6%","-17.4%","-4.0%","+3.1%","-8.3%")),
    sum(d$europe$countries$delta_eur>0)==11,d$europe$british$missing_funder[1]==182,
    nrow(filter(e$uk,reason=="In scope",!endsWith(financeAwardId,"/1")))==0,
    all(filter(e$eu,reason=="In scope")$month%in%e$months),
    all(d$europe$countries$herd_year==2025),all(d$europe$countries$mix_year==2023),
    abs(sum(d$europe$countries$herd_eur)-92773008000)<.01)
# If one country is missing the spending benchmark must move back for everyone.
reduced<-filter(e$annual,!(country=="DE"&year==2025))
stopifnot(all(herd_panel(reduced,"2026-11")$herd_year==2024))
bad<-e;bad$uk<-bind_rows(e$uk,filter(e$uk,reason=="In scope") |>slice(1))
stopifnot(inherits(try(europe_metrics(bad),silent=TRUE),"try-error"))
bad_eu<-list(rows=e$eu,audit=mutate(e$cordis,archive_date="2026-08-01"))
stopifnot(inherits(try(europe_join(s$end,s$asof,bad_eu,list(rows=e$uk,audit=e$gtr)),silent=TRUE),"try-error"))
badctx<-b;badctx$ex[[10]]$uk_yoy[9]<-10
stopifnot(any(validation_table(s,d,badctx)$result=="FAIL"),!editorial(badctx,"issues/2026-11.csv")$reviewed)

# Health institute extension. Independently verify both domestic windows and timing.
h<-s$health;v<-d$health;g<-v$grants
stopifnot(h$cut=="2026-09",nrow(h$de_grants)==3149,sum(h$de_grants$reason=="In scope")==2979,
          identical(g$id[1:4],c("DE","DE5","FR","INS")),all(g$records[1:4]==c(846,25,1642,850)),
          all(g$records_prior[1:4]==c(656,31,1615,843)),g$top_code[1]=="01KX2626",
          g$top_eur[1]==194074302,g$top_eur_prior[1]==83689363,pct(g$ex_largest_yoy[1])=="+22.1%",
          g$units[4]==176,g$units_prior[4]==182,g$projects[4]==583,g$projects_prior[4]==567,
          g$eur[g$id=="MDC"]==0, sum(v$monthly$id=="DE5")==48,
          v$de$year[1]==2026, v$de$basis[1]=="SOLL",v$de$total[1]==1133000000,v$de$prior[1]==1070900000,
          v$fr$lfi_eur[1]==738759000,v$fr$plf_eur[1]==749203375,v$fr$plf_year[1]==2027,
          v$fr$lfi_year[1]==2026,v$fr$plf_eur[2]==112424190,v$invest$investment_eur[1]==42000000,
          sum(v$payment$eur[1:3])==1398823262,all(v$eu$year==2025L),nrow(v$eu)==28,
          abs(v$eu$eur[1]-8677731000)<.01,all(v$eu$health_share>=0&v$eu$health_share<=1),
          n_distinct(v$named$country)==9,sum(v$named$yoy>0)==4,
          pct(v$named$yoy[v$named$id=="INSERM"])=="-54.6%",nrow(v$named_monthly)==768)
labs<-lab_panel(h)
stopifnot(nrow(labs)==1453,sum(labs$inserm)==423,all(labs$multiple[labs$inserm&labs$eur>0]),
          sum(h$fr_grants$reason=="In scope")==6525,identical(fr_cohort(),h$fr_registry),
          nrow(filter(h$fr_grants,reason=="In scope",flag=="Amounts differ",inserm))==1L,
          all(c("2024-08","2025-08")%in%filter(v$monthly,id=="FR",eur==0)$month))
# A missing country moves the entire budget comparison. A change in status never creates a mixed pair.
sparse<-filter(h$gbard,!(country=="FR"&year==2025&objective=="NABS07"))
stopifnot(all(gb_panel(sparse,s$end)$year==2024))
missing<-filter(h$de_budget,!(id=="DKFZ"&year==2026))
stopifnot(de_pair(missing)$year[1]==2024L,de_pair(missing)$basis[1]=="IST")
bad<-h;bad$cut<-"2026-08"
stopifnot(inherits(try(health_metrics(bad,e,s$end),silent=TRUE),"try-error"))
bad<-b;bad$health$fr$plf_eur[1]<-1
stopifnot(!editorial(bad,"issues/2026-11.csv")$reviewed)
bad<-b;bad$tables[[10]]$current[7]<-999
stopifnot(any(validation_table(s,d,bad)$result=="FAIL"),!editorial(bad,"issues/2026-11.csv")$reviewed)
# A unit with no starts remains a zero. A completely absent source month must stop the build.
lost<-h;lost$fr_projects<-filter(lost$fr_projects,month!="2024-08")
stopifnot(inherits(try(health_metrics(lost,e,s$end),silent=TRUE),"try-error"))
p0<-tempfile();dir.create(p0)
csv(health_values(h,v),file.path(p0,"data","health_history.csv"))
stopifnot(nrow(health_revisions(h,v,p0))==0)
v2<-v;v2$monthly$eur[1]<-v2$monthly$eur[1]+1
h2<-h;h2$de_budget$basis[1]<-"SOLL"
change<-health_revisions(h2,v2,p0)
stopifnot(nrow(change)==2,any(change$difference==1),any(grepl("IST to SOLL",change$measure)))
unlink(p0,recursive=TRUE)

changed<-b;changed$tables[[1]]$current[2]<-999
stopifnot(!editorial(changed,"issues/2026-11.csv")$reviewed)
# New label matches cannot re-use a previous article's derived flags.
mini<-list(papers=tibble(pmid=c("1","2","3","4"),month=rep("2026-01",4)),
           hits=tibble(pmid=c("1","2","3","4"),ID=rep("A",4)))
query<-list(hits=tibble(pmid=c("1","2","3"),ID=c("A","B","A")),recent_ids="3")
stopifnot(identical(unchanged_articles(mini,query,"2026-01"),"1"))
# Validate all seven Excel tables against source records before subsetting.
z<-source_tables(s,d,ctx)
a<-flat_tables(z)
g<-table_grid(a)
stopifnot(identical(names(a),names(data_names)),identical(g$rows,c(54099L,179635L,27831L,
      15056L,38L,62919L,7271L)),identical(g$table,unname(data_names)),
      n_distinct(a[["EU funding"]]$country[a[["EU funding"]]$national_headline])==27L,
      sum(a$PubMed$in_panel)==sum(z$monthly$pubmed),is.character(a$PubMed$pmid),
      is.character(a$NIH$appl_id),inherits(a$NIH$notice,"Date"),is.numeric(a$NIH$award_usd),
      setequal(a$NIH$appl_id[a$NIH$activity=="S10"],z$s10_grants$appl_id),
      all(is.na(a$NIH$technology[a$NIH$activity!="S10"])),
      all(na.omit(a$NIH$cohort_rank)%in%1:50))
sml<-excel_window(a,s$end,ctx$eu_end,3L)
stopifnot(nrow(sml[["US monthly"]])==3L,min(sml$NIH$month)==as.Date("2026-09-01"),
      min(sml[["European grants"]]$month)==as.Date("2026-07-01"),
      identical(a[["EU funding"]],sml[["EU funding"]]),
      all(vapply(list(0,49L,1.5,NA_real_,"12",integer(0)),function(n)
          inherits(try(check_excel_months(n),silent=TRUE),"try-error"),logical(1))))
# A legitimate zero-count month still produces a table with headers.
tiny<-map(a,head,3)
tiny$NSF<-tiny$NSF[0,]
tiny$PubMed$title[1:3]<-c("=SUM(A1:A2)","  Text & <angle>  ","DNA 🧬")
tiny$PubMed$pmid[1]<-"000019"
tmp<-tempfile(fileext=".xlsx")
write_data_book(tiny,tmp)
stopifnot(identical(readxl::excel_sheets(tmp),names(a)),nrow(readxl::read_excel(tmp,sheet="NSF"))==0L)
ta<-readxl::read_excel(tmp,sheet="PubMed",trim_ws=FALSE)
stopifnot(identical(ta$title,tiny$PubMed$title),ta$pmid[1]=="000019")
unlink(tmp)
message("Verified seven source tables, monthly totals, date windows, zero months and safe text.")
# The front page and optional row labels are now independent of Excel.
td<-tempfile()
write_note_inputs(ctx,td)
copy<-read_note_inputs(ctx,td)
stopifnot(identical(copy$text,ctx$text),identical(copy$labels,ctx$labels),copy$reviewed)
f<-file.path(td,"Front_page.md")
u<-readLines(f,encoding="UTF-8")
v<-sub("Status = Reviewed","Status = Draft",u,fixed=TRUE)
v[v==ctx$text[1]]<-"Test paragraph."
writeLines(v,f,useBytes=TRUE)
lab<-label_rows(ctx)
lab$label[1]<-"Test label"
readr::write_excel_csv(lab,file.path(td,"Table_labels.csv"))
copy<-read_note_inputs(ctx,td)
stopifnot(!copy$reviewed,copy$text[1]=="Test paragraph.",copy$labels[[1]][1]=="Test label",
          identical(ctx$tables,copy$tables))
writeLines(sub(ctx$key,"wrong",v,fixed=TRUE),f,useBytes=TRUE)
stopifnot(inherits(try(read_note_inputs(ctx,td),silent=TRUE),"try-error"))
unlink(td,recursive=TRUE)
# An unrelated Current folder cannot be replaced.
td<-tempfile();dir.create(td);dest<-mkdir(file.path(td,"Current"))
own<-file.path(dest,"personal.txt");writeLines("keep",own)
stage<-mkdir(file.path(td,"candidate"))
stopifnot(inherits(try(promote_data(stage,td),silent=TRUE),"try-error"),readLines(own)=="keep")
mkdir(file.path(dest,"Support"));writeLines("2026-11_2026-12-19_000000",file.path(dest,"Support","Run_ID.txt"))
suppressWarnings(stopifnot(inherits(try(promote_data(file.path(td,"missing"),td),silent=TRUE),"try-error"),
                    readLines(own)=="keep"))
promoted<-promote_data(stage,td)
stopifnot(dir.exists(promoted),!file.exists(own),length(list.files(file.path(td,"Archive"),
                     pattern="personal.txt",recursive=TRUE))==1L)
unlink(td,recursive=TRUE)
# Check the saved offline example, if built. Never read live user analysis.
p<-latest_run("example",required=FALSE)
if(!is.null(p)){
  x<-readRDS(file.path(p,"Support","issue.rds"))
  note<-file.path(p,"Note");eu<-file.path(p,"Europe")
  f<-file.path(p,book_name());copy<-read_note_inputs(x,note)
  stopifnot(identical(x$key,copy$key),nrow(copy$meta)==10,
            identical(readxl::excel_sheets(f),names(a)))
  stopifnot(pdftools::pdf_info(list.files(note,"[.]pdf$",full.names=TRUE)[1])$pages==12)
  stopifnot(length(list.files(file.path(note,"charts/png"),"[.]png$"))==10,
            length(list.files(file.path(note,"charts/svg"),"[.]svg$"))==10)
  stopifnot(pdftools::pdf_info(list.files(eu,"European_Academic_Funding.*[.]pdf$",full.names=TRUE)[1])$pages==1)
  stopifnot(pdftools::pdf_info(list.files(eu,"Health_Institute_Funding.*[.]pdf$",full.names=TRUE)[1])$pages==2)
  ep<-list.files(eu,"EU27_Research_Funding.*[.]pdf$",full.names=TRUE)[1]
  stopifnot(pdftools::pdf_info(ep)$pages==7,
     all(str_detect(pdftools::pdf_text(ep)[2:6],"Sweden")),
     length(readxl::excel_sheets(file.path(eu,paste0(eu27_name(x),".xlsx"))))==26L)
  member<-unzip(f,list=TRUE)$Name
  stopifnot(sum(grepl("^xl/tables/table[0-9]+[.]xml$",member))==7L,
            !any(grepl("^xl/(charts|drawings|externalLinks)/",member)))
}
message("Verified the supplied release, all source reconciliations, zero handling, paper mapping and stale-copy guard.")


# Cross-country and institutional series. Make one programme fail and rerun its
# aggregator to ensure a source error never inserts a zero or a stale observation.
st<-s$states;q<-d$states;ns<-q$agencies
stopifnot(nrow(q$year)==27,all(q$year$year==2023),all(q$year$total_year==2024),
    sum(q$year$public_both)==97228932000,sum(q$year$recent_total)==132424143000,
    sum(is.finite(q$year$equipment_both))==17L,sum(is.finite(q$year$medical_both))==25L,
    sum(is.finite(q$year$accounts_recent))==26L,nrow(q$co$current)==27,nrow(q$co$programmes)==155,
    all(q$co$current$period=="2026-10"),nrow(st$control)==504L,nrow(st$cohesion)==3551L,
    abs(sum(q$co$current$selected)-13341084083.60)<.01,
    abs(sum(q$co$current$fixed_selected,na.rm=TRUE)-7090827017.92)<.01,
    abs(sum(q$co$current$declared)-3265082714.47)<.01,
    all(q$participants$examples$status=="Matched"),nrow(q$participants$awards)==4872,
    sum(q$participants$countries$orgs_now)==511,sum(q$participants$countries$orgs_prior)==557,
    sum(q$participants$countries$delta>0)==13,all(ns$main$loaded),
    nrow(ns$main)==27L,sum(is.finite(ns$main$yoy))==24,
    all(ns$main$period[ns$main$country=="CY"]=="2024"),
    !any(ns$series$eligible[ns$series$series=="CY_RIF"&ns$series$period=="2025"]),
    identical(sort(ns$main$country[is.na(ns$main$prior)]),c("EL","IE","RO")),
    isTRUE(all.equal(state_roster("inputs"),st$roster)))
stopifnot(nrow(st$agencies$data)==46658L,
   sum(st$agencies$audit$screen[st$agencies$audit$group=="RAD-on universe"])==49168L,
   sum(st$agencies$data$series=="PL_NCN"&st$agencies$data$period=="2025")==822L)
part<-st$cohesion;part$declared[1]<-part$declared[1]+2
stopifnot(!all(coh_compare(part,st$control)$match))
gap<-s
gap$states$agencies<-suppressMessages(agency_pull(s$end,s$asof,function(code,end,day){
   if(code=="IE")stop("Expected unit-test interruption")
   lapply(st$agencies[c("data","files","audit")],function(x)x[x$country==code,])
}))
v<-agency_metrics(gap,d$health)$main
stopifnot(sum(v$loaded)==26,is.na(v$value[v$country=="IE"]),is.na(v$prior[v$country=="IE"]),
    identical(v$value[v$loaded],ns$main$value[ns$main$country!="IE"]))
alt<-b;alt$states$agencies$value[1]<-0
stopifnot(!editorial(alt,"issues/2026-11.csv")$reviewed)
p1<-tempfile();dir.create(p1);csv(state_history(d),file.path(p1,"data","eu27_history.csv.gz"))
stopifnot(!nrow(state_revisions(d,p1)))
alt<-d;alt$states$co$history$selected[1]<-alt$states$co$history$selected[1]+2
stopifnot(nrow(state_revisions(alt,p1))==1L)
message("Verified all EU27 tables, disclosure handling, revision checks and domestic programme availability.")


log1<-state_updates(s,d)
stopifnot(nrow(log1)==49,all(log1$status=="First observation"))
old<-log1
old$value[1]<-old$value[1]+5
old$period[2]<-"2025-12"
old$period[3]<-"2026-11"
old$coverage[4]<-26L
old$basis[5]<-"Alternate"
csv(old,file.path(p1,"data","eu27_updates.csv"))
log2<-state_updates(s,d,p1)
stopifnot(identical(log2$status[1:5],c("Revised","New period","Older period","Coverage changed","Basis changed")),
          log2$revision[1]==-5,all(log2$status[6:49]=="Unchanged"))
stopifnot(sum(is.finite(ns$institutes$value))==13,
          sum(ns$institutes$attribution=="Direct",na.rm=TRUE)==6,
          identical(sort(ns$institutes$country[ns$institutes$older]),c("HR","PT")))
europe_test<-eu_from_cordis(s$end,s$core_asof,list(rows=select(e$eu,-reason),audit=e$cordis))
stopifnot(identical(europe_test$eu,e$eu))
message("Verified release log and stand-alone Horizon collection rules.")

