# Fixed institute references. Scope is the exact CORDIS legal participant, not all affiliates.
ec_institutes<-tibble(
  id=c("DKFZ","HMGU","MDC","HZI","DZNE","INSERM","PASTEUR","CURIE","ROUSSY","ISS","ISCIII","RIVM","KI","SSI","SCIENSANO","INSA"),
  country=c(rep("DE",5),rep("FR",4),"IT","ES","NL","SE","DK","BE","PT"),
  organisationID=c("999990073","999994729","999990461","999470347","974626416","999997833","999993080","999896759",
   "999454924","999978821","999507886","999991431","999978530","999937402","906160809","998308190"),
  institution=c(de_entities$label[1:5],"Inserm","Institut Pasteur","Institut Curie","Gustave Roussy","Istituto Superiore di Sanità",
    "Instituto de Salud Carlos III","RIVM","Karolinska Institutet","Statens Serum Institut","Sciensano","Instituto Ricardo Jorge"))
de_pair<-function(b) {
  # Match two adjacent budgets on the same status. Only use actuals if a pair of estimates is unavailable.
  check_unique(b,c("id","year"))
  ids<-de_entities$id[1:6]
  status<-b |>filter(id%in%ids) |>count(year,basis) |>filter(n==length(ids)) |>arrange(year)
  pairs<-status |>filter(lag(year)==year-1L,basis==lag(basis)) |>arrange(desc(year))
  stopif(!nrow(pairs),"No two comparable German institute years.")
  year_now<-pairs$year[1];state<-pairs$basis[1]
  previous<-b |>filter(year==year_now-1L,basis==state) |>select(id,prior=total,prior_federal=federal,prior_states=states)
  z<-b |>filter(year==year_now,basis==state) |>select(id,total,federal,states) |>inner_join(previous,by="id",relationship="one-to-one") |>
     left_join(select(de_entities,id,label,focus),by="id") |>mutate(scope=if_else(id%in%ids,"Health panel","Broader system"),
      label=coalesce(label,c(DFG="DFG",MPG="Max Planck Society",FhG="Fraunhofer",LEIB="Leibniz Association",HGF="Helmholtz")[id]),
      focus=coalesce(focus,"All disciplines"))
  total<-z |>filter(id%in%ids) |>summarise(across(where(is.numeric),sum)) |>
      mutate(id="DE6",label="Six institutes",focus="Six institutional lines",scope="Panel sum")
  bind_rows(total,z) |>mutate(year=year_now,prior_year=year_now-1L,basis=state,change_eur=total-prior,
        yoy=ratio(total,prior),federal_change_eur=federal-prior_federal,states_change_eur=states-prior_states) |>
        select(id,label,focus,scope,year,prior_year,basis,prior,total,change_eur,yoy,prior_federal,federal,prior_states,states,
            federal_change_eur,states_change_eur)
}
fr_pair<-function(lines) {
  # Retain both INCa channels in addition to the sum for those two specific lines.
  a<-lines |>filter(plf_eur>0|lfi_eur>0) |>
    mutate(tag=paste0(id,"_",programme,if_else(category=="Transfer","_T6","_SCSP")),
        function_name=if_else(category=="Operating subsidy","Operating subsidy","Transfer"))
  stopif(!all(c("Inserm_172_SCSP","INCa_172_T6","INCa_204_SCSP","ANR_172_T6","ANR_172_SCSP","CNRS_172_SCSP")%in%a$tag),
     "Review changes to the French programme channels.")
  selected<-a |>filter(tag%in%c("INCa_172_T6","INCa_204_SCSP"))
  agg<-selected |>summarise(id="INCa",operator=first(operator),programme="172 + 204",category="Two selected lines",
        lfi_year=first(lfi_year),lfi_eur=sum(lfi_eur),plf_year=first(plf_year),plf_eur=sum(plf_eur),detail_eur=sum(detail_eur),
        tag="INCa_both",function_name="Two selected lines")
  bind_rows(a,agg) |>mutate(delta_eur=plf_eur-lfi_eur,change_ratio=ratio(plf_eur,lfi_eur)) |>
     select(tag,id,category,programme,lfi_year,plf_year,lfi_eur,plf_eur,delta_eur,change_ratio,operator) |>
     arrange(match(tag,c("Inserm_172_SCSP","INCa_both","INCa_204_SCSP","INCa_172_T6","ANR_172_T6","ANR_172_SCSP","CNRS_172_SCSP")))
}
gb_panel<-function(a,report) {
  check_unique(a,c("country","year","objective"))
  b<-a |>filter(year<as.integer(substr(report,1,4))) |>
    select(country,year,objective,eur,flag) |> pivot_wider(names_from=objective,values_from=c(eur,flag))
  require_cols(b,c("eur_TOTAL","eur_NABS07","eur_NABS123","eur_NABS133"))
  ok<-b |>group_by(year) |>summarise(complete=setequal(country,c(names(eu27),"EU27_2020"))&&
    all(is.finite(eur_NABS07)&is.finite(eur_TOTAL)&eur_NABS07>=0&eur_NABS07<=eur_TOTAL),.groups="drop") |>
    filter(complete) |>pull(year)
  pair<-ok[(ok-1L)%in%ok]
  stopif(!length(pair),"No two complete EU27 health budget years")
  yr<-max(pair)
  b |>filter(year==yr) |>inner_join(b |>filter(year==yr-1L) |>
         select(country,prior_eur=eur_NABS07,prior_flag=flag_NABS07),by="country",relationship="one-to-one") |>
    transmute(country,name=if_else(country=="EU27_2020","EU27",unname(eu27[country])),year,prior_eur,eur=eur_NABS07,
       delta_eur=eur-prior_eur,yoy=ratio(eur,prior_eur),flag=flag_NABS07,prior_flag,total_rd_eur=eur_TOTAL,
       health_share=eur/total_rd_eur,total_flag=flag_TOTAL,guf_medical_eur=eur_NABS123,other_medical_eur=eur_NABS133,
       guf_flag=flag_NABS123,other_flag=flag_NABS133) |>arrange(desc(country=="EU27_2020"),desc(eur),country)
}
# Each series has its own denominator. Do not sum the parent and its children.
nat_labels<-c(DE="German federal health",DE5="Five German centres",FR="French ANR labs",INS="Inserm-linked labs",
   DKFZ="DKFZ",HMGU="Helmholtz Munich",MDC="Max Delbrück Center",HZI="HZI",DZNE="DZNE",CHAR="Charité")
nat_groups<-function(h) {
  g<-h$de_grants |>filter(reason=="In scope") |>
    transmute(month,reference,project=reference,site=recipient,eur,id,url)
  f<-h$fr_grants |>filter(reason=="In scope") |>
    transmute(month,reference,project,site=rnsr,eur,inserm,url)
  c(list(DE=g,DE5=filter(g,id%in%five_ids),FR=f,INS=filter(f,inserm)),
    setNames(lapply(c(five_ids,"CHAR"),function(k)filter(g,id==k)),c(five_ids,"CHAR")))
}
nat_summary<-function(h,groups) {
  one<-function(d,fin) {
    q<-d |>filter(month%in%months_to(fin,12)) |>arrange(desc(eur),reference)
    total<-sum(q$eur)
    v<-nrow(q)
    tibble(eur=total,records=v,projects=n_distinct(q$project),units=n_distinct(q$site),
      mean_eur=if(v)mean(q$eur) else NA_real_,median_eur=if(v)median(q$eur) else NA_real_,
      top_eur=if(v)q$eur[1] else NA_real_,top_share=if(v)q$eur[1]/total else NA_real_,
      ex_largest_eur=if(v)total-q$eur[1] else 0,top_code=if(v)q$reference[1] else "",
      top_unit=if(v)q$site[1] else "",top_url=if(v)q$url[1] else "")
  }
  imap_dfr(groups,function(d,k) {
    a<-one(d,h$cut)
    b<-one(d,shift(h$cut,-12)) |>rename_with(~paste0(.x,"_prior"))
    bind_cols(tibble(id=k,series=unname(nat_labels[k]),end=h$cut),a,b)
  }) |>mutate(yoy=ratio(eur,eur_prior),delta_eur=eur-eur_prior,
       records_yoy=ratio(records,records_prior),projects_yoy=ratio(projects,projects_prior),
       mean_yoy=ratio(mean_eur,mean_eur_prior),median_yoy=ratio(median_eur,median_eur_prior),
       ex_largest_yoy=ratio(ex_largest_eur,ex_largest_eur_prior))
}
nat_months<-function(h,groups) {
  roll<-function(x)as.numeric(stats::filter(x,rep(1,12),sides=1))
  imap_dfr(groups,function(d,k) {
    d |>group_by(month) |>summarise(eur=sum(eur),records=n(),projects=n_distinct(project),.groups="drop") |>
        complete(month=h$months,fill=list(eur=0,records=0L,projects=0L)) |>arrange(month) |>
        mutate(id=k,series=unname(nat_labels[k]),eur_12m=roll(eur),records_12m=roll(records),projects_12m=roll(projects),
          eur_yoy=yoy(eur_12m),records_yoy=yoy(records_12m),projects_yoy=yoy(projects_12m),.before=1)
  })
}

ec_panel_records<-function(e) {
  refs<-ec_institutes
  check_unique(refs,"organisationID")
  x<-e$eu |>filter(reason=="In scope",organisationID%in%refs$organisationID) |>
    inner_join(refs,by=c("organisationID","country"),relationship="many-to-one") |>
    arrange(id,ecSignatureDate,projectID)
  stopif(!setequal(x$id,refs$id)||nrow(x)!=sum(e$eu$reason=="In scope"&e$eu$organisationID%in%refs$organisationID),
      "An institute participant ID or country changed. Review the panel.")
  x |>mutate(url=paste0("https://cordis.europa.eu/project/id/",projectID))
}
ec_panel<-function(e) {
  x<-ec_panel_records(e)
  refs<-ec_institutes
  tab<-function(end){
    x |>filter(month%in%months_to(end,12L)) |>group_by(id) |>
      summarise(eur=sum(netEcContribution),grants=n_distinct(projectID),health_eur=sum(netEcContribution[health]),
         largest_eur=max(netEcContribution),.groups="drop") |>
      right_join(select(refs,id),by="id",relationship="one-to-one") |>
      mutate(across(c(eur,grants,health_eur),~coalesce(.x,0)))
  }
  now<-tab(e$cut);prior<-tab(shift(e$cut,-12L)) |>rename_with(~paste0(.x,"_prior"),-id)
  refs |>left_join(now,by="id",relationship="one-to-one") |>left_join(prior,by="id",relationship="one-to-one") |>
    mutate(yoy=ratio(eur,eur_prior),delta_eur=eur-eur_prior,projects_yoy=ratio(grants,grants_prior),end=e$cut,
           largest_share=if_else(eur>0,largest_eur/eur,NA_real_))
}
ec_institute_months<-function(e) {
  ec_panel_records(e) |>group_by(month,id) |>
     summarise(eur=sum(netEcContribution),projects=n_distinct(projectID),health_eur=sum(netEcContribution[health]),.groups="drop") |>
     complete(month=e$months,id=ec_institutes$id,fill=list(eur=0,projects=0L,health_eur=0)) |>
     left_join(ec_institutes,by="id",relationship="many-to-one") |>
     arrange(id,month) |>group_by(id) |>mutate(
        eur_12m=as.numeric(stats::filter(eur,rep(1,12),sides=1)),eur_yoy=yoy(eur_12m)) |>ungroup()
}
lab_panel<-function(h) {
  scope<-filter(h$fr_grants,reason=="In scope")
  by_year<-function(finish)scope |>filter(month%in%months_to(finish,12)) |>group_by(rnsr) |>
     summarise(eur=sum(eur),records=n(),projects=n_distinct(project),.groups="drop")
  h$fr_registry |>filter(eligible) |>select(rnsr,unit,inserm,multiple,sponsor,domains,created) |>
    left_join(by_year(h$cut),by="rnsr",relationship="one-to-one") |>
    left_join(by_year(shift(h$cut,-12)) |>rename_with(~paste0(.x,"_prior"),-rnsr),by="rnsr",relationship="one-to-one") |>
    mutate(across(c(eur,records,projects,eur_prior,records_prior,projects_prior),~coalesce(.x,0)),delta_eur=eur-eur_prior,
      yoy=ratio(eur,eur_prior)) |>arrange(desc(eur),rnsr)
}
health_metrics<-function(h,e,report) {
  stopif(is.null(h)||h$cut!=e$cut||!identical(e$months,h$months),"Use a release with matching domestic and European funding snapshots.")
  g<-nat_groups(h)
  tn<-nat_summary(h,g);mon<-nat_months(h,g)
  check_unique(mon,c("id","month"))
  # A supported month can have no recipients from the frozen roster. Test the full source before filtering.
  stopif(!setequal(tn$id,names(nat_labels))||!setequal(h$fr_projects$month,h$months)||!all(h$months%in%h$de_grants$month)||any(tn$records[1:4]<1),
      "A broad health project screen is missing activity. Inspect the source files before release.")
  list(de=de_pair(h$de_budget),fr=fr_pair(h$fr_subsidies),invest=h$fr_initial,payment=h$fr_payment,
       grants=tn,monthly=mon,eu=gb_panel(h$gbard,report),named=ec_panel(e),named_monthly=ec_institute_months(e),
       provenance=h$files |>select(dataset,updated,checked),fr_site=tibble(url=h$fr_budget_site))
}
# Tidy comparison series used to detect overlapping revisions and status changes.
health_values<-function(h,d) {
  key1<-h$de_budget |>transmute(month=as.character(year),measure=paste0("DE_",id,"_institution_EUR"),
       latest=total,basis)
  key2<-d$fr |>filter(tag!="INCa_both") |>
    reframe(month=as.character(c(lfi_year,plf_year)),latest=c(lfi_eur,plf_eur),basis=c("LFI","PLF"),.by=tag) |>
    transmute(month,measure=paste0("FR_",tag,"_EUR"),latest,basis)
  key3<-h$gbard |>filter(objective=="NABS07") |>transmute(month=as.character(year),measure=paste0("Health_",country,"_GBARD_EUR"),
        latest=eur,basis=if_else(flag=="","unflagged",flag))
  key4<-d$monthly |>select(month,id,eur,records,projects) |>pivot_longer(c(eur,records,projects),names_to="field",values_to="latest") |>
    transmute(month,measure=paste("Health",id,field,sep="_"),latest,basis="Start")
  key5<-h$fr_initial |>transmute(month=as.character(year),measure=paste0("FR_",id,"_investment_EUR"),
        latest=investment_eur,basis="BI")
  key6<-d$named_monthly |>select(month,id,eur,projects,health_eur) |>
     pivot_longer(c(eur,projects,health_eur),names_to="field",values_to="latest") |>
     transmute(month,measure=paste("Horizon",id,field,sep="_"),latest,basis="Signature")
  key7<-h$fr_payment |>transmute(month=as.character(year),measure=paste0("FR_Inserm_CP_",row_number(),"_EUR"),
     latest=eur,basis="BI")
  bind_rows(key1,key2,key3,key4,key5,key6,key7) |>arrange(month,measure)
}
health_revisions<-function(h,d,prior=NULL) {
  file<-if(!is.null(prior))file.path(prior,"data","health_history.csv") else ""
  if(!file.exists(file))return(NULL)
  a<-health_values(h,d)
  old<-read_csv(file,col_types=cols(month="c",measure="c",latest="d",basis="c"),show_col_types=FALSE,progress=FALSE) |>
       rename(previous=latest,prior_basis=basis)
  inner_join(a,old,by=c("month","measure"),relationship="one-to-one") |>
     filter(abs(latest-previous)>.005|prior_basis!=basis) |>
     transmute(month,measure=if_else(prior_basis!=basis,paste0(measure," (",prior_basis," to ",basis,")"),measure),
       previous,latest,difference=latest-previous,previous_run=basename(prior)) |>arrange(desc(month),measure)
}
