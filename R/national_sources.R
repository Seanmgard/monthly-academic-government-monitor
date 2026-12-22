# Public domestic health-research series. Currency in raw fact tables is EUR.
# No income, operating grant, investment, award or appropriation is added across feeds.
de_table_url<-"https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.csv"
de_site<-"https://www.datenportal.bmftr.bund.de/portal/de/Tabelle-1.2.2.html"
foe_site<-"https://foerderportal.bund.de/foekat/jsp/StartAction.do?actionMode=list"
foe_url<-"https://foerderportal.bund.de/foekat/jsp/SucheAction.do"
plf_root<-"https://data.economie.gouv.fr/api/explore/v2.1/catalog/datasets"
anr_url<-"https://www.data.gouv.fr/api/1/datasets/60ca2086030c7b7e52e2c02e/"
anr_site<-"https://www.data.gouv.fr/datasets/anr-01-projets-anr-dos-et-dgds-detail-des-projets-et-des-partenaires"
fr_registry_url<-paste0("https://data.enseignementsup-recherche.gouv.fr/api/explore/v2.1/catalog/datasets/",
      "fr-esr-structures-recherche-publiques-actives/exports/csv?select=numero_national_de_structure,libelle,",
      "sigles_des_tutelles,uai_des_tutelles,siret_des_tutelles,annee_de_creation,code_de_niveau_de_structure,",
      "code_domaine_scientifique,domaine_scientifique")
gb_url<-"https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/gba_nabsfin07"
gb_query<-list(lang="en",unit="MIO_EUR",nabs07=c("NABS07","NABS123","NABS133","TOTAL"),.multi="explode",sinceTimePeriod="2016")
gb_site<-"https://ec.europa.eu/eurostat/databrowser/view/gba_nabsfin07/default/table?lang=en"
# Matching the recipient (not the implementing department) prevents accidental attribution to an affiliate.
de_entities<-tibble(id=c("DKFZ","HMGU","MDC","HZI","DZNE","BIH","CHAR"),
  label=c("DKFZ","Helmholtz Munich","Max Delbrück Center","HZI","DZNE","Berlin Institute of Health","Charité"),
  focus=c("Cancer","Health and environment","Molecular medicine","Infection research","Neurodegeneration","Translational medicine","University medicine"),
  recipient=c("Deutsches Krebsforschungszentrum (DKFZ)",
    "Helmholtz Zentrum München Deutsches Forschungszentrum für Gesundheit und Umwelt (GmbH)",
    "Max-Delbrück-Centrum für Molekulare Medizin in der Helmholtz-Gemeinschaft (MDC)",
    "Helmholtz-Zentrum für Infektionsforschung GmbH",
    "Deutsches Zentrum für Neurodegenerative Erkrankungen e.V. (DZNE) in der Helmholtz-Gemeinschaft",
    NA_character_,"Charité - Universitätsmedizin Berlin"),
  city=c("Heidelberg","Oberschleißheim","Berlin","Braunschweig","Bonn","Berlin","Berlin"))
five_ids<-de_entities$id[1:5]
hsh_raw<-function(raw)digest::digest(raw,algo="sha256",serialize=FALSE)
raw_file<-function(f)readBin(f,what="raw",n=file.size(f))
num_strict<-function(x,desc) {
  val<-suppressWarnings(as.numeric(x))
  stopif(any(!is.finite(val)&!is.na(x)&nzchar(x)),desc," contains a non-numeric field")
  val
}
strict_csv<-function(b,keep=NULL,heads=TRUE) {
  p<-if(is.null(keep))cols(.default="c") else do.call(cols_only,setNames(rep(list(col_character()),length(keep)),keep))
  x<-read_delim(b,delim=";",col_types=p,na="",trim_ws=TRUE,col_names=heads,
     num_threads=1,progress=FALSE,show_col_types=FALSE,locale=locale(encoding="UTF-8"),name_repair="check_unique")
  stopif(nrow(problems(x))>0,"Unexpected CSV encoding or shape. Check the source schema.")
  if(!is.null(keep))require_cols(x,keep)
  x
}
de_budget<-function(asof) {
  b<-fetch(paste0("national/",asof,"/BMFTR_122"),de_table_url)
  z<-as.matrix(strict_csv(b,heads=FALSE))
  headrow<-which(z[,1]=="Einrichtung")
  stopif(length(headrow)!=1||headrow<4||!any(grepl("institutionelle Förderung",z[,1],fixed=TRUE)),
       "BMFTR table 1.2.2 header changed.")
  rel<-str_squish(z[which(str_detect(z[,1],"^Letzte Aktualisierung:")),1])
  m<-str_match(rel,"(\\d{1,2})[.]\\s+(\\S+)\\s+(\\d{4})")
  mo<-match(m[,3],c("Januar","Februar","März","April","Mai","Juni","Juli","August","September","Oktober","November","Dezember"))
  stopif(length(mo)!=1||anyNA(mo),"Invalid BMFTR update date")
  rel<-sprintf("%s-%02d-%02d",m[,4],mo,as.integer(m[,2]))
  stopif(rel>asof,"A later German budget revision cannot be backdated.")
  types<-str_extract(z[headrow-3,-1],"^(IST|SOLL)")
  yrs<-suppressWarnings(as.integer(z[headrow-2,-1]));roles<-z[headrow-1,-1]
  stopif(anyNA(yrs)||anyNA(types)||any(z[headrow,-1]!="Mio. Euro")||
     !setequal(roles,c("Insgesamt","Bund","Länder")),"BMFTR status, units or fiscal years changed")
  v<-c(de_entities$id[1:6],"DFG","MPG","HGF","FhG","LEIB")
  data<-map_dfr(v,function(tag){
    hit<-if(tag=="LEIB")which(startsWith(z[,1],"Einrichtungen der Leibniz")) else
       which(str_detect(z[,1],fixed(paste0("(",tag,")"))))
    stopif(length(hit)!=1,"Check the German institute code ",tag)
    a<-z[hit,-1]
    a[a%in%c("-","y",".","…")]<-NA_character_
    tibble(id=tag,reported_name=str_squish(z[hit,1]),year=yrs,basis=types,part=roles,
       eur=round(num_strict(sub(",",".",a,fixed=TRUE),"BMFTR 1.2.2")*1e6)) |>
       filter(year>=2016)
  }) |>mutate(part=c(Insgesamt="total",Bund="federal","Länder"="states")[part]) |>
      pivot_wider(names_from=part,values_from=eur) |>mutate(updated=rel) |>arrange(year,match(id,v))
  check_unique(data,c("id","year"))
  stopif(anyNA(data)||any(data$total<=0)||any(abs(data$federal+data$states-data$total)>100001),
    "German federal and state shares do not reconcile within the published 0.1 million rounding.")
  list(table=data,sha=hsh_raw(b),updated=rel)
}
# The catalogue exposes a public form and a CSV export for that search. Keep its temporary
# session for those two requests only. Search all projects, including completed ones.
foe_request<-function(from) {
  jar<-tempfile()
  on.exit(unlink(jar),add=TRUE)
  req<-request(foe_url) |>req_cookie_preserve(jar) |>req_user_agent("AcademicGovernmentMonitor/4.0 (public research reporting)") |>req_timeout(100)
  a<-req |>req_body_form(actionMode="searchlist",suche.detailSuche="true",suche.nurVerbund="N",
        suche.lfdVhb="N",suche.ZeSt="ZE","suche.lpsysSuche[0]"="AA%",
        "suche.laufzeitVonSuche[0]"=format(first_day(from),"%d.%m.%Y"),suche.ausdruckSuchParam="0",
        submitAction="Detailsuche starten") |>req_perform()
  page<-iconv(rawToChar(resp_body_raw(a)),from="ISO-8859-15",to="UTF-8")
  n<-str_match(str_squish(xml_text(read_html(page,encoding="UTF-8"))),
       "Suchergebnis\\s*\\(([0-9.]+)\\s+Treffer")[,2]
  n<-as.integer(gsub(".","",n,fixed=TRUE))
  stopif(!is.finite(n)||n<=0||!str_detect(page,"presentationType=csv"),"No usable Förderkatalog result or export.")
  pause_host("foerderportal.bund.de",.55)
  b<-req |>req_url_query(actionMode="print",presentationType="csv") |>req_perform()
  stopif(!grepl("csv",resp_content_type(b)),"Förderkatalog returned a page instead of a CSV.")
  list(total=n,bytes=resp_body_raw(b))
}
foe_parse<-function(src,months) {
  txt<-iconv(rawToChar(src$bytes),from="ISO-8859-15",to="UTF-8")
  # Formula-wrapped text and a final empty column are features of the official download.
  txt<-gsub('(^|[;\\n])="','\\1"',txt,perl=TRUE)
  tmp<-strict_csv(I(txt),heads=FALSE)
  header<-as.character(unlist(tmp[1,],use.names=FALSE))
  pos<-c(1,2,6,8,11,18,19,20,21,22,23,26)
  keys<-c("FKZ","Ressort","Förderempfänger /Auftragnehmer","Stadt/Gemeinde","Staat","Thema des geförderten Vorhabens",
    "Leistungsplansystematik","Klartext Leistungsplansystematik","Laufzeit von","Laufzeit bis",
    "Förder- / Auftragssumme (Anteil des Bundes) in EUR","Förderart")
  stopif(!identical(header[pos],keys)||nrow(tmp)-1L!=src$total,"German grant export does not match its count or column definitions.")
  x<-tmp[-1,pos];names(x)<-c("reference","ministry","recipient","city","country","title","code","programme","start","end","amount","route")
  parse_day<-function(x)as.character(as.Date(x,"%d.%m.%Y"))
  x<-x |>mutate(start=parse_day(start),end=parse_day(end),month=ym(start),recipient=clean(recipient),city=clean(city),
     eur=num_strict(sub(",",".",gsub(".","",amount,fixed=TRUE),fixed=TRUE),"Förderkatalog")) |>select(-amount)
  check_unique(x,"reference")
  stopif(anyNA(x[c("recipient","start","end","code","country","eur","route")])||any(x$eur<0)||
    any(!startsWith(x$code,"AA"))||any(x$start>x$end),"Unexpected German grant scope or value")
  # Restrict to the first date in the window locally too, in case the portal returns overlapping dates.
  x<-x |>left_join(filter(de_entities,!is.na(recipient)) |>select(id,recipient,city),by=c("recipient","city"),relationship="many-to-one") |>
    mutate(reason=case_when(!month%in%months~"Outside 48 months",country!="Deutschland"~"Foreign recipient",
       route!="Direkte Projektförderung"~"Not direct",eur<=0~"No positive amount",TRUE~"In scope"),
       url=paste0(foe_url,"?actionMode=searchlist&suche.detailSuche=false&suche.schnellSuche=",
           vapply(reference,utils::URLencode,character(1),reserved=TRUE))) |>arrange(start,reference)
  active<-filter(x,reason=="In scope")
  stopif(!setequal(months,unique(active$month))||!all(c(five_ids,"CHAR")%in%active$id),
       "Incomplete 48-month German project coverage or changed recipient name. Verify the federal catalogue.")
  x
}
foe_pull<-function(asof,months) {
  key<-paste("national",asof,"federal_health_AA",months[1],sep="/")
  cache_eval(key,function() {
    for(i in 1:3) {
      obj<-tryCatch({
        src<-foe_request(months[1])
        list(table=foe_parse(src,months),total=src$total,sha=hsh_raw(src$bytes))
      },error=function(e)e)
      if(!inherits(obj,"error"))return(obj)
      if(i<3)Sys.sleep(2^i)
    }
    stop("Germany: ",conditionMessage(obj),call.=FALSE)
  })
}

# France's Direction du Budget publishes LFI (initial law) and PLF (original bill)
# side by side. Use CP only. A proposal is never relabelled as a subsequent law.
plf_pull<-function(asof) {
  prefix<-paste0("national/",asof,"/plf/")
  cat<-decode(fetch(paste0(prefix,"register"),plf_root,
     list(where='search("opérateurs") and search("subventions")',limit=100)),FALSE)
  stopif(cat$total_count!=length(cat$results),"French budget catalogue response incomplete")
  ids<-map_chr(cat$results,"dataset_id")
  candidates<-grep("^plf-[0-9]{4}-pap-operateurs-subventions-lfi-n-1-et-plf-n$",ids,value=TRUE)
  stopif(!length(candidates),"No operator subsidy table in the French budget catalogue.")
  id<-sort(candidates,decreasing=TRUE)[1]
  year<-as.integer(substr(id,5,8))
  stopif(year>as.integer(substr(asof,1,4))+1L,"Unexpected French draft vintage")
  series<-c(subsidy=id,detail=paste0("plf-",year,"-pap-operateurs-details-des-subventions-par-operateur"),
      capex=paste0("plf-",year,"-operateurs-budgets-initiaux-situation-patrimoniale"),
      payment=paste0("plf-",year,"-operateurs-budgets-initiaux-depenses-recettes"))
  files<-imap(series,function(code,key){
    endpoint<-paste0(plf_root,"/",code)
    info<-decode(fetch(paste0(prefix,code,"/metadata"),endpoint),FALSE)
    fields<-info$metas$default
    stopif(!identical(info$dataset_id,code)||substr(fields$modified,1,10)>asof,"Check French budget vintage")
    buf<-fetch(paste0(prefix,code,"/csv"),paste0(endpoint,"/exports/csv"))
    tab<-strict_csv(buf)
    stopif(!nrow(tab)||nrow(tab)!=fields$records_count,"Incomplete PLF export ",key)
    list(tab=tab,record=tibble(dataset=key,year=year,updated=substr(fields$modified,1,10),
        url=paste0(endpoint,"/exports/csv"),count=nrow(tab),sha256=hsh_raw(buf)))
  })
  idmap<-tibble(id=c("Inserm","INCa","ANR","CNRS"),siren=c("180036048","187512777","130002504","180089013"))
  filter_plf<-function(tab) {
    require_cols(tab,c("programme","operateur"))
    tab |>mutate(id=c(INSERM="Inserm",INCA="INCa",ANR="ANR",CNRS="CNRS")[toupper(word(operateur,1))]) |>
      filter(!is.na(id),programme=="172"|(programme=="204"&id=="INCa"))
  }
  sel<-filter_plf(files$subsidy$tab)
  check_unique(sel,c("programme","id"))
  stopif(nrow(sel)!=5||!all(idmap$id%in%sel$id),"Unexpected French operator/programme lines")
  details<-filter_plf(files$detail$tab) |>group_by(programme,id) |>
    summarise(scsp=sum(num_strict(cp_scsp_32_ventiles_vers_les_operateurs,"SCSP details"),na.rm=TRUE),
      t6=sum(num_strict(cp_transferts_t6_ventiles_vers_les_operateurs,"Transfer details"),na.rm=TRUE),.groups="drop")
  lines<-map_dfr(c("scsp_32","transferts_t6"),function(channel){
    a<-num_strict(sel[[paste0("lfi_n_1_cp_",channel)]],"LFI")
    b<-num_strict(sel[[paste0("plf_n_cp_",channel)]],"PLF")
    stopif(length(a)!=5||length(b)!=5||anyNA(c(a,b))||any(c(a,b)<0),"French CP credits missing or negative")
    sel |>transmute(id,operator=operateur,programme,category=if(channel=="scsp_32")"Operating subsidy" else "Transfer",
       lfi_year=year-1L,lfi_eur=a,plf_year=year,plf_eur=b) |>
      left_join(details,by=c("programme","id"),relationship="one-to-one") |>
      mutate(detail_eur=if(channel=="scsp_32")scsp else t6) |>select(-scsp,-t6)
  })
  stopif(anyNA(lines$detail_eur)||any(abs(lines$detail_eur-lines$plf_eur)>.01),"PLF action-level detail does not reconcile.")
  cleaned<-function(t) {
    require_cols(t,"siren_si_un_seul_operateur")
    t |> mutate(siren=sub("[.]0+$","",siren_si_un_seul_operateur)) |>inner_join(idmap,by="siren",relationship="one-to-one")
  }
  investment<-paste0("sp_emplois_investissements_bi_",year-1L)
  init<-cleaned(files$capex$tab) |>transmute(id,siren,year=year-1L,
         investment_eur=num_strict(.data[[investment]],"Investment")) |>arrange(match(id,idmap$id))
  plan<-cleaned(files$payment$tab) |>filter(id=="Inserm")
  number<-function(key)num_strict(plan[[paste0("ep_depenses_",key)]],"EPST spending")
  k<-paste0("bi_",year-1L,"_")
  cp<-paste0("cp_",k)
  amounts<-c(number(paste0(k,"personnel")),number(paste0(cp,"fonctionnement_et_investissement_non_programme")),
     number(paste0(cp,"investissement_programme_et_autres_operations_en_capital")),number(paste0(cp,"total_depenses")))
  stopif(nrow(init)!=4||anyNA(init)||nrow(plan)!=1||length(amounts)!=4||anyNA(amounts)||
        abs(sum(amounts[1:3])-amounts[4])>.01,"The French operator budgets do not reconcile.")
  payment<-tibble(id="Inserm",year=year-1L,category=c("Staff","Operations and unprogrammed investment",
      "Planned investment and other capital operations","Total planned payment credits"),eur=amounts)
  list(lines=arrange(lines,match(id,idmap$id),desc(programme),category),initial=init,payment=payment,
    files=map_dfr(files,"record"),site=paste0("https://data.economie.gouv.fr/explore/dataset/",id,"/information/"))
}

# The frozen RNSR roster uses only public institutional attributes. No investigator fields.
# There is no mutable name-based override. A rebase would require a new historical series.
fr_cohort<-function(inputs="inputs") {
  f<-file.path(inputs,"FR_registry_2026-12-16.csv")
  stopif(!file.exists(f)||!identical(sha(f),"b27f427e367094614562819475fe48716c3ed07930b98a464a0401a716079f06"),
     "Use the supplied 16 Dec 2026 RNSR roster. A new cohort needs an explicit version change.")
  r<-strict_csv(f) |>transmute(rnsr=numero_national_de_structure,unit=libelle,created=as.integer(annee_de_creation),
    sponsor=sigles_des_tutelles,siret=siret_des_tutelles,uai=uai_des_tutelles,domains=code_domaine_scientifique,
    medicine=str_detect(coalesce(domains,""),"(^|,)5(,|$)"),
    inserm=str_detect(coalesce(siret,""),"(^|,)180036048[0-9]{5}(,|$)"),
    multiple=map_lgl(strsplit(coalesce(siret,""),",",fixed=TRUE),
          ~n_distinct(substr(.x[nchar(.x)==14],1,9))>1L),eligible=medicine&coalesce(created<2024L,FALSE)) |>arrange(rnsr)
  check_unique(r,"rnsr")
  stopif(nrow(r)!=4760||sum(r$eligible)!=1453||sum(r$eligible&r$inserm)!=423||
         any(r$inserm!=str_detect(coalesce(r$uai,""),"(^|,)0755364Y(,|$)")),"French registry checksum or agency mapping changed")
  r
}

# Download the *same* DGDS vintage for both files. Never infer a legal recipient
# from the spelling of the partner. ANR sometimes reports a joint unit by name.
anr_sources<-function(asof,cut) {
  raw<-fetch(paste0("national/",asof,"/anr/metadata"),anr_url)
  meta<-decode(raw,FALSE)
  stopif(!identical(meta$id,"60ca2086030c7b7e52e2c02e")||isTRUE(meta$archived),"Unexpected ANR dataset")
  items<-map_dfr(meta$resources,function(q)tibble(url=q$url,title=tolower(q$title),
      size=as.numeric(scalar(q$filesize,NA_real_)),checksum=scalar(q$checksum$value),alg=scalar(q$checksum$type)))
  r<-str_match(items$title,"^anr-dgds-depuis-2010-projets-finances-([0-9]{8})-(projets|partenaires)[.]csv$")
  tab<-items |>mutate(released=as.character(as.Date(r[,2],"%Y%m%d")),member=r[,3]) |>filter(!is.na(member))
  stopif(nrow(tab)!=2||n_distinct(tab$member)!=2||n_distinct(tab$released)!=1||
      any(!str_detect(tab$url,"^https://static[.]data[.]gouv[.]fr/"))||
      anyNA(tab[c("released","size")]),"Expected one matched ANR CSV pair from data.gouv.fr.")
  rel<-as.Date(tab$released[1])
  stopif(rel>as.Date(asof)||rel<=last_day(cut)||rel<as.Date(asof)-65,"The ANR release is outside the allowed window.")
  tab
}
anr_member<-function(files,k,cols) {
  r<-files[files$member==k,]
  cache_eval(paste0("national/anr/",digest::digest(r$url,serialize=FALSE,algo="sha256"),"_",k,"_v1"),function(){
    b<-get_bytes(r$url)
    stopif(length(b)!=r$size,"Partial ANR ",k," file")
    if(!is.na(r$checksum)&&r$alg%in%c("sha1","sha256","md5"))
      stopif(digest::digest(b,algo=r$alg,serialize=FALSE)!=r$checksum,"ANR resource checksum mismatch")
    # Read just the reporting keys, dates and amounts, omitting abstracts and investigator fields.
    f<-tempfile(fileext=".csv");on.exit(unlink(f),add=TRUE)
    writeBin(b,f)
    z<-strict_csv(f,cols)
    list(table=z,sha=hsh_raw(b))
  })
}
anr_tables<-function(project,partner,months,reg) {
  p<-project |>transmute(project=Projet.Code_Decision,call_year=as.integer(AAP.Edition),
       start=as.character(as.Date(.data[["Projet.T0 scientifique"]],"%Y-%m-%d")),month=ym(start),
       project_eur=num_strict(Projet.Montant.AF.Aide_allouee.ANR,"ANR project"))
  a<-partner |>transmute(project=Projet.Code_Decision,reference=Projet.Partenaire.Code_Decision,
       applicant=Projet.Partenaire.Nom_organisme,rnsr=Projet.Partenaire.Code_RNSR,country=Projet.Partenaire.Adresse.Pays,
       eur=num_strict(Projet.Partenaire.Aide_allouee.ANR,"ANR award"),source=Projet.Partenaire.Financement.Source)
  check_unique(p,"project");check_unique(a,"reference")
  key_mismatch<-!startsWith(a$reference,paste0(a$project,"-"))
  stopif(any(key_mismatch & coalesce(a$eur,0)>0)||any(a$eur<0,na.rm=TRUE),
          "ANR partner key or amount invalid")
  ps<-a |>group_by(project) |>summarise(partners=n(),reported_partners=sum(!is.na(eur)),
     partners_eur=sum(eur,na.rm=TRUE),.groups="drop")
  j<-full_join(p,ps,by="project",relationship="one-to-one")
  stopif(any(is.na(j$call_year)&j$partners_eur>0,na.rm=TRUE)||any(is.na(j$month)&j$call_year>=as.integer(substr(months[1],1,4)),na.rm=TRUE),
      "Positive unmatched ANR funding or missing recent T0 date")
  recent<-j |>filter(month%in%months) |>
    mutate(difference=partners_eur-project_eur,flag=case_when(is.na(project_eur)~"No ANR project amount",
         abs(difference)>.01~"Amounts differ",TRUE~"Reconciled")) |>arrange(start,project)
  stopif(anyNA(recent$partners)||!setequal(recent$month,months),"Missing project references or periods in the ANR export.")
  # Keep every in-window partner for independent tie-outs. The partner amount always wins.
  x<-a |>inner_join(select(recent,project,month,start,call_year,flag),by="project",relationship="many-to-one") |>
     left_join(select(reg,rnsr,eligible,inserm),by="rnsr",relationship="many-to-one",na_matches="never") |>
     mutate(reason=case_when(is.na(country)|country!="France"~"Other or unknown location",
       is.na(source)|source!="ANR"~"Not ANR funded",is.na(eur)~"Unreported amount",eur<=0~"No positive amount",
       is.na(rnsr)~"No registry ID",is.na(eligible)~"Outside frozen roster",!eligible~"Outside fixed field or formation year",
       TRUE~"In scope"),url=paste0("https://anr.fr/Projet-",project)) |>arrange(start,reference)
  stopif(any(x$reason=="Unreported amount"),"A domestic ANR-funded row is missing its partner value.")
  audit<-tibble(projects=nrow(p),partners=nrow(a),nonfunded_key_mismatches=sum(key_mismatch),unmatched_projects=sum(is.na(j$call_year)),
     unmatched_eur=sum(j$partners_eur[is.na(j$call_year)],na.rm=TRUE),
     undated_projects=sum(is.na(p$start)),undated_project_eur=sum(p$project_eur[is.na(p$start)],na.rm=TRUE),
     window_projects=nrow(recent),window_partners=nrow(x),discrepant_projects=sum(recent$flag=="Amounts differ"),
     discrepancy_eur=sum(recent$difference[recent$flag=="Amounts differ"]),missing_project_eur=sum(is.na(recent$project_eur)))
  list(data=x,projects=recent,audit=audit)
}
anr_pull<-function(asof,months,registry) {
  files<-anr_sources(asof,tail(months,1))
  p<-anr_member(files,"projets",c("Projet.Code_Decision","AAP.Edition","Projet.T0 scientifique","Projet.Montant.AF.Aide_allouee.ANR"))
  a<-anr_member(files,"partenaires",c("Projet.Code_Decision","Projet.Partenaire.Code_Decision",
        "Projet.Partenaire.Nom_organisme","Projet.Partenaire.Code_RNSR","Projet.Partenaire.Adresse.Pays",
        "Projet.Partenaire.Aide_allouee.ANR","Projet.Partenaire.Financement.Source"))
  y<-anr_tables(p$table,a$table,months,registry)
  y$files<-files |>mutate(sha256=if_else(member=="projets",p$sha,a$sha))
  y
}

# Eurostat GBARD. Missing values stay missing. Budget objectives are intentionally
# separate from medical sciences classified under the general advancement of knowledge.
gb_pull<-function(asof) {
  b<-fetch(paste0("national/",asof,"/gbard"),gb_url,gb_query)
  x<-decode(b,FALSE)
  dims<-unlist(x$id);sizes<-as.integer(unlist(x$size))
  stopif(!setequal(dims,c("freq","nabs07","unit","geo","time"))||
    length(sizes)!=length(dims)||!identical(x$source,"ESTAT"),"Check Eurostat budget dimensions")
  vals<-unlist(x$value,use.names=TRUE);status<-unlist(x$status,use.names=TRUE)
  pos<-as.numeric(names(vals))
  stopif(!length(vals)||length(pos)!=length(vals)||anyNA(pos)||any(pos<0|pos>=prod(sizes)),
    "Expected sparse Eurostat JSON-stat data")
  axes<-setNames(vector("list",length(dims)),dims)
  for(j in rev(seq_along(dims))) {
    index<-unlist(x$dimension[[dims[j]]]$category$index)
    stopif(length(index)!=sizes[j]||!setequal(as.integer(index),seq_len(sizes[j])-1L),
        "Unexpected GBARD category index")
    axes[[j]]<-names(index)[match(pos%%sizes[j],index)]
    pos<-pos%/%sizes[j]
  }
  flags<-if(length(status))unname(status[names(vals)]) else rep("",length(vals))
  a<-as_tibble(axes) |>mutate(flag=coalesce(as.character(flags),""),eur=round(as.numeric(vals)*1e6),
    updated=substr(x$updated,1,10)) |>filter(geo%in%c("EU27_2020",names(eu27)))
  stopif(!all(a$freq=="A"&a$unit=="MIO_EUR")||!setequal(a$nabs07,gb_query$nabs07)||
      anyNA(a)||any(a$updated>asof)||any(a$eur<0),"Eurostat budget series missing or inconsistent")
  z<-a |>transmute(country=geo,year=as.integer(time),objective=nabs07,eur,flag,updated) |>arrange(year,country,objective)
  check_unique(z,c("country","year","objective"))
  list(table=z,sha=hsh_raw(b),updated=unique(z$updated))
}
health_pull<-function(report,asof,inputs="inputs") {
  cut<-europe_end(report);months<-months_to(cut,48L)
  message("Refreshing domestic health grants and budget tables. Grant cutoff ",cut)
  lookup<-fr_cohort(inputs)
  de<-de_budget(asof)
  grants<-foe_pull(asof,months)
  plf<-plf_pull(asof)
  anr<-anr_pull(asof,months,lookup)
  gb<-gb_pull(asof)
  sources<-bind_rows(
    tibble(dataset="German institutes",updated=de$updated,url=de_table_url,count=nrow(de$table),sha256=de$sha),
    tibble(dataset="German health grants",updated=asof,url=foe_url,count=grants$total,sha256=grants$sha),
    plf$files |>select(-year),
    anr$files |>transmute(dataset=paste("ANR",member),updated=released,url,count=if_else(member=="projets",anr$audit$projects,anr$audit$partners),sha256),
    tibble(dataset="French registry",updated="2026-12-16",url=fr_registry_url,count=nrow(lookup),sha256=sha(file.path(inputs,"FR_registry_2026-12-16.csv"))),
    tibble(dataset="EU health budgets",updated=gb$updated,url=gb_url,count=nrow(gb$table),sha256=gb$sha)
  ) |>mutate(checked=asof,basis=case_when(dataset=="German health grants"~"Catalogue retrieval date",
        dataset=="French registry"~"Fixed roster release",TRUE~"Source update or extraction date"))
  # Source counts for DE institutional and GBARD are normalized, selected observations.
  stopif(anyNA(sources)||any(sources$updated>asof)||!all(nchar(sources$sha256)==64),"National source provenance incomplete")
  list(cut=cut,months=months,checked=asof,de_budget=de$table,de_grants=grants$table,
      fr_subsidies=plf$lines,fr_initial=plf$initial,fr_payment=plf$payment,fr_budget_site=plf$site,
      fr_registry=lookup,fr_grants=anr$data,fr_projects=anr$projects,fr_audit=anr$audit,
      gbard=gb$table,files=sources)
}
