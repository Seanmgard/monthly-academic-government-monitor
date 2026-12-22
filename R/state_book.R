# The EU subset can be run without US data. Its workbook has a separate renderer.
eu_index<-c("EU27 view"="Choose a country to compare funding measures.",
  "Horizon Health"="All HES and REC allocations by member state.",
  "National detail"="One fixed programme per country in local currency.",
  "EU funding mix"="Government support and health budgets.",
  "EU costs"="Medical, hospitals, capital and equipment.",
  "EU cohesion"="Selection and declared costs across 27 states.",
  "EU27 sources"="Publication, scope and limits for every series.",
  "Health flows"="Monthly funding by recipient sector.",
  "Cohesion cycles"="Comparable cumulative snapshots.",
  "EU reporting"="National reporting years and missing values.",
  "Local institutes"="Direct budgets and projects tied to a health body.",
  "Release log"="New periods, revisions and gaps since last run.")
eu_additional<-c("EU charts"="Two editable Excel charts for the EU note.",
  "Programme history"="Reported and eligible series by period.",
  "Programme records"="Local values before aggregation.",
  "Institution subsets"="Karolinska and Ljubljana in national reports.",
  "Grant recipients"="All EC education and research participants.",
  "Grant records"="Signed Horizon Health participant allocations.",
  "Programme list"="Regional funds by managing programme.",
  "Eurostat annual"="All country values, flags and release dates.",
  "Coverage by year"="Reporter and matched-pair counts, with growth.",
  "Local filters"="Country release controls and exclusions.",
  "Funding sources"="EU and domestic data register.",
  "Files"="Public URLs and source checksums.",
  "EU checks"="Controls for the 27-country supplement.")
eu_local_institute_table<-function(ctx){
  keys<-local_keys() |>group_by(country) |>summarise(key=join_txt(key),.groups="drop")
  ctx$states$local |>left_join(keys,by="country",relationship="one-to-one") |>
     transmute(name,attribution,institution,period,currency,prior_m=prev/1e6,latest_m=value/1e6,
         yoy,status,organisationID,instrument,basis,programme_period,reported,series,method,url,notes,key)
}
eu_sources_table<-function(z){
  z$national_comparisons |>transmute(name,series,source,primary,scope,basis,frequency,period,
      currency,latest_m=value/1e6,prior_period,prior_m=prior/1e6,yoy,
      url,method,caution,records,reported,prior_records,prior_reported,checked,loaded,message)
}
eu_sheet_data<-function(ctx,z){
  x<-z$eu27_summary
  v<-z$health_examples
  g<-z$health_country_totals |>left_join(v |>transmute(country,example=institution,example_prior=eur_prior/1e6,
       example_now=eur_now/1e6,pic_id=organisationID,pic_status=status),by="country",relationship="one-to-one")
  local<-eu_local_institute_table(ctx)
  list(
    "Local institutes"=local,
    "Horizon Health"=g |>transmute(name,orgs_now,prior_m=eur_prior/1e6,latest_m=eur_now/1e6,yoy,change_m=delta/1e6,
       example,example_prior,example_now,pic_id,pic_status,education_m=hes_now/1e6,research_m=rec_now/1e6,
       orgs_prior,projects_now,projects_prior,all_fields_m=all_now/1e6,all_yoy,leader,leader_share,leader_pic=pic,country),
    "National detail"=z$national_countries |>transmute(name,label,period,currency,prior_m=prior/1e6,latest_m=value/1e6,
       yoy,basis,url,source,scope,frequency,reported,records,caution,method,series,loaded,checked,message),
    "EU funding mix"=x |>transmute(name,year,education_m=public_hes/1e6,govt_m=public_gov/1e6,public_m=public_both/1e6,
       public_share,all_m=total_both/1e6,total_year,newer_all_m=recent_total/1e6,budget_year,health_plan_m=budget_recent/1e6,
       spend_year=accounts_year,health_spend_m=accounts_recent/1e6,country),
    "EU costs"=x |>transmute(name,year,medical_hes_m=medical_hes/1e6,medical_gov_m=medical_gov/1e6,
       medical_both_m=medical_both/1e6,natural_both_m=natural_both/1e6,hospitals_m=hospitals/1e6,
       capital_both_m=capital_both/1e6,tools_hes_m=equipment_hes/1e6,tools_gov_m=equipment_gov/1e6,tools_both_m=equipment_both/1e6,country),
    "EU cohesion"=z$cohesion_countries |>transmute(name,period,plan_m=plan/1e6,selected_m=selected/1e6,change_m=delta_selected/1e6,
       fixed_m=fixed_selected/1e6,declared_m=declared/1e6,declared_share,flag,prior_period,prior_m=selected_prior/1e6,
       prev_declared_m=declared_prior/1e6,delta_spent_m=delta_declared/1e6,eu_plan_m=eu_plan/1e6,
       fixed_spent_m=fixed_declared/1e6,intangible_m=intangibles/1e6,activity_m=activity/1e6,programmes,older,under_review,country),
    "EU27 sources"=eu_sources_table(z),
    "Health flows"=z$health_participant_months |>transmute(month,education_12m=health_hes_12m/1e6,
        research_12m=health_rec_12m/1e6,total_12m=both_12m/1e6,total_yoy=both_12m_yoy,hes_yoy=health_hes_12m_yoy,
        rec_yoy=health_rec_12m_yoy,education_m=health_hes/1e6,research_m=health_rec/1e6,total_m=both/1e6,projects,funded),
    "Cohesion cycles"=z$cohesion_cycles |>transmute(period,selected_bn=selected/1e9,declared_bn=declared/1e9,
        plan_bn=plan/1e9,fixed_bn=fixed_selected/1e9,intangible_bn=intangibles/1e9,activity_bn=activity/1e9,
        declared_share,programmes,rows,older,under_review),
    "EU reporting"=if(!is.null(z$eu27_reporting))z$eu27_reporting |>select(name,series,year,value,unit,prior,yoy,n_years,country))
}
# Each row is tied to a country name, never a source row position. Cached formula values
# allow a reader to open the file offline. Data validation keeps sorting and filters safe.
eu_matrix<-function(ctx){
  a<-ctx$states$year[1,];k<-ctx$states$co[1,]
  list(
    list(tab="National detail",r=8L,heads=c("Domestic programme","Series","Period","Currency","Prior, M","Latest, M","Y/Y","Basis"),
       cells=c("J","B","C","D","E","F","G","H"),kind=c("s","s","s","s","m","m","p","s")),
    list(tab="Horizon Health",r=11L,heads=c("Horizon Health, €M","Prior","Latest","Y/Y","Funded entities","Fixed example","Prior, €M","Latest, €M"),
       cells=c(NA,"C","D","E","B","G","H","I"),kind=c("h","m","m","p","n","s","m","m")),
    list(tab="EU funding mix",r=14L,heads=c("Public funding, €M","Education","Govt performers","Public total","Public share",
                 paste("All sources",a$total_year),paste("Health plan",a$budget_year),paste("Health spend",a$accounts_year)),
       cells=c(NA,"C","D","E","F","I","K","M"),kind=c("h","m","m","m","p","m","m","m")),
    list(tab="EU costs",r=17L,heads=c("R&D costs, €M","Medical HES","Medical GOV","Medical total","Hospitals","Equip. HES","Equip. GOV","Equip. total"),
       cells=c(NA,"C","D","E","G","I","J","K"),kind=c("h","m","m","m","m","m","m","m")),
    list(tab="EU cohesion",r=20L,heads=c("Cohesion, €M","Planned","Selected","Change","Fixed assets","Declared","Declared %","Flag"),
       cells=c(NA,"C","D","E","F","G","H","I"),kind=c("h","m","m","m","m","m","p","s")),
    list(tab="Local institutes",r=23L,heads=c("Local evidence","Same institution","Period","Currency","Prior, M","Latest, M","Y/Y","Status"),
       cells=c("B","C","D","E","F","G","H","I"),kind=c("s","s","s","s","m","m","p","s")))
}
eu_cell_formula<-function(tab,letter){
  rowid<-paste0("MATCH($B$5,'",tab,"'!$A$5:$A$31,0)")
  s<-paste0("INDEX('",tab,"'!$",letter,"$5:$",letter,"$31,",rowid,")")
  paste0('IFERROR(IF(ISBLANK(',s,'),"–",',s,'),"–")')
}
eu_view<-function(ctx,data,w,setup,headrow,textcell,sheetline,helper,block){
  tab<-"EU27 view";k<-ctx$states$co[1,];v<-ctx$states$year[1,]
  setup(tab,paste0("EU27    /    Member state funding     •     ",mlab(ctx$end,TRUE)),
      "Select a member state in B5. Each row has its own basis and period. National programmes use local currency. The remaining rows show millions of euros. Open the linked tables for definitions and source releases.",
      c(24,27,18,17,18,28,18,19),navy,0,5)
  setRowHeights(w,tab,1:28,c(37,43,20,10,31,10,rep(c(27,38,30),6),9,31,32,31))
  style<-list(
     s=createStyle(fontSize=10,fontColour=ink,valign="center",wrapText=TRUE,halign="center"),
     p=createStyle(numFmt='0.0%;[Red](0.0%);0.0%',fontSize=11,textDecoration="bold",fontColour=navy,valign="center",halign="center"),
     n=createStyle(numFmt='#,##0',fontSize=11,textDecoration="bold",fontColour=navy,valign="center",halign="center"),
     m=createStyle(numFmt='#,##0.00;[Red](#,##0.00);0.00',fontSize=11,textDecoration="bold",fontColour=navy,valign="center",halign="center"))
  textcell(tab,5,1,"Member state",block)
  textcell(tab,5,2,unname(eu27[1]),createStyle(textDecoration="bold",fontSize=13,fgFill="#DBEFFB",fontColour=navy,valign="center",indent=1))
  sheetline(tab,5,3:8,paste0("Source review    /    ",daylabel(ctx$asof),"      •      ",sum(is.finite(ctx$states$agencies$value)),
        " of 27 national series available      •      Choose a country from the list."),helper)
  info<-c("A domestic commitment, budget or expense can overlap the other rows. Check National detail for the specific scope, timing and release notes.",
    "EU27 education and research organisations in Horizon Health. The example is included in the country total. Zeros mean no new allocation to that identifier.",
    paste0("The government share is based on ",v$year," funding. Later all-source R&D, health appropriations and health accounts have different bases. Do not sum them."),
    "HES covers higher education. GOV covers government performers. Equipment includes all fields. A total requires both sectors. Dashes indicate no usable observation.",
    paste0("Selected and declared costs include national co-financing. Change since ",mlab(k$prior_period),". B = older row, R = status check, * = prior-cycle flag."),
    "Direct covers an institutional budget or recipient commitment. Linked is an associated project or schedule. See Local institutes for scope and older matches.")
  names1<-c("",paste0("Year to ",mlab(ctx$eu_end)),paste0(v$year," funding"),paste0(v$year," spending"),mlab(k$period,TRUE))
  mats<-eu_matrix(ctx)
  for(i in seq_along(mats)){
    a<-mats[[i]];r<-a$r;headrow(tab,r-1,1,a$heads)
    for(j in 1:8){
      if(a$kind[j]=="h"){textcell(tab,r,j,names1[i],block);next}
      val<-data[[a$tab]][[col2int(a$cells[j])]][1]
      if(is.na(val)||identical(val,""))val<-"–"
      textcell(tab,r,j,val,style[[a$kind[j]]])
    }
    sheetline(tab,r+1,1:8,info[i],helper)
  }
  sheetline(tab,26,1:8,"The linked tables below use the same country names and monetary values as the PDF supplement.",block)
  sheetline(tab,28,1:8,"The local sources can have different reference years. EU reporting lists the latest observations separately for each series. Prefer common years for country comparisons.",helper)
}
eu_view_xml<-function(doc,ctx){
  for(a in eu_matrix(ctx))for(j in which(a$kind!="h")){
    id<-paste0(int2col(j),a$r)
    cell<-xml_find_first(doc,paste0("//*[local-name()='c' and @r='",id,"']"))
    stopif(inherits(cell,"xml_missing"),"Missing formula cell ",id)
    v<-xml_find_first(cell,"./*[local-name()='v']")
    if(identical(xml_attr(cell,"t"),"s")){
       # Supply the literal text of the selected release rather than the shared-string index.
       txt<-switch(a$tab,"National detail"=ctx$states$agencies[[c("source","label","period","currency","prior","value","yoy","basis")[j]]][1],
            "Horizon Health"=ctx$states$examples$institution[1],
            "EU cohesion"=ctx$states$co$flag[1],
            "Local institutes"=as.character(eu_local_institute_table(ctx)[[j+1]][1]),NA_character_)
       if(is.na(txt)||!nzchar(txt))txt<-"–"
       xml_set_attr(cell,"t","str");xml_text(v)<-txt
    }
    xml_add_sibling(v,"f",eu_cell_formula(a$tab,a$cells[j]),.where="before")
  }
  before<-xml_find_first(doc,"/*/*[local-name()='hyperlinks' or local-name()='pageMargins']")
  dv<-xml_add_sibling(before,"dataValidations",count="1",.where="before")
  rule<-xml_add_child(dv,"dataValidation",type="list",allowBlank="0",showErrorMessage="1",
             errorTitle="Member state",error="Select one of the 27 member states.",sqref="B5")
  xml_add_child(rule,"formula1",paste0('"',paste(unname(eu27),collapse=","),'"'))
  invisible(doc)
}
eu_view_links<-function(jump){
  jump("EU27 view",3,1,"Index")
  jump("EU27 view",3,2:3,"EU27 sources","Programme definitions")
  jump("EU27 view",3,4:5,"Health flows","Monthly allocations")
  jump("EU27 view",3,6:7,"Cohesion cycles","Cohesion cycles")
  jump("EU27 view",3,8,"Release log","What changed")
  for(i in 1:8)jump("EU27 view",27,i,c("National detail","Horizon Health","EU funding mix","EU costs","EU cohesion","Local institutes","EU27 sources","EU reporting")[i])
}


eu_sheets<-function(ctx,z,tabwrite,w,setup,headrow,textcell,sheetline,helper,block,focus=FALSE){
  a<-ctx$states$year[1,];k<-ctx$states$co[1,]
  data<-eu_sheet_data(ctx,z)
  eu_view(ctx,data,w,setup,headrow,textcell,sheetline,helper,block)
  # Common layout for the two workbooks. Amount suffixes _m and _bn are always scaled.
  put<-function(nm,x,title,desc,widths,height=23L,wrap=NULL,freeze=1L,datacol=NULL){
    stopif(length(widths)!=ncol(x),"Review field count for ",nm,". Expected ",length(widths)," got ",ncol(x))
    tabwrite(nm,x,title,desc,if(nm%in%names(eu_index))navy else "#22635F",widths,freeze,height,wrap)
    setRowHeights(w,nm,2,57)
    setRowHeights(w,nm,4,39)
    if(!nrow(x))return(invisible(NULL))
    for(j in seq_along(x)){
      if(!is.numeric(x[[j]]))next
      key<-names(x)[j]
      fmt<-if(grepl("yoy|share",key))'0.0%;[Red](0.0%);0.0%' else
         if(grepl("year$|^yr$",key))'0' else
         if(grepl("_m$|_bn$|_12m$|^health_48m$|^example_(prior|now)$|^value$|^seen_value$|^revision$|^prior$|^amount$|^eur$|_eur$|^selected$|^declared$|^plan$|^pair_now$|^pair_prior$|^total$|^actual$|^expected$",key))
            '#,##0.00;[Red](#,##0.00);0.00' else '#,##0;[Red](#,##0);0'
      addStyle(w,nm,createStyle(numFmt=fmt,fontColour=if(key%in%c("latest_m","public_m","tools_both_m","declared_m"))navy else ink,
              fontSize=10,valign="center"),seq_len(nrow(x))+4L,j,gridExpand=TRUE,stack=TRUE)
    }
    if(!is.null(datacol))conditionalFormatting(w,nm,rows=5:(4+nrow(x)),cols=datacol,type="databar",style="#6090A7")
    invisible(NULL)
  }
  put("Horizon Health",data[["Horizon Health"]],paste0("Horizon Health    /    12 months to ",mlab(ctx$eu_end)),
    "Positive net contributions by signature to EU27 education and research organisations. Values in €M. The fixed example is part of the country total. The leader is the largest funded recipient in the latest period. A common project can span several countries.",
    c(19,14,15,15,14,15,35,15,15,19,22,16,16,15,16,16,17,14,48,17,19,12),48,c("example","leader","pic_status"),1)
  put("National detail",data[["National detail"]],"Domestic funding    /    Local currency, millions",
    "One series per country. Names, periods, currencies and scopes vary. A rolling year ends in the displayed month. Lithuania uses the same year-to-date quarter. Amounts cannot be added. Reported and records are observations, which can be recipients, programme lines or grants.",
    c(19,28,15,14,16,16,14,22,16,28,19,17,14,13,42,59,19,13,17,43),73,
    c("label","basis","source","scope","caution","method","message"))
  put("EU funding mix",data[["EU funding mix"]],paste0("Government-funded R&D    /    ",a$year," common year"),
    "€M. Education and government performer amounts use domestic government funds. All_m uses all funding sources in the same year. The newer all-source comparison, NABS 07 appropriations and COFOG 07.5 outturns are separate. The latter two include other sectors.",
    c(20,12,18,16,17,17,17,14,17,14,17,14,18,13),25,datacol=6L)
  put("EU costs",data[["EU costs"]],paste0(a$year,"    /    Medical sciences, hospitals, capital and instruments"),
    "€M. HES = higher education. GOV = government. Medical covers FORD3, natural sciences FORD1. Hospitals are university hospitals. Tools means capital R&D instruments and equipment across all fields. Blanks are unreported. Combined values require two reported sectors.",
    c(19,12,18,18,19,19,16,18,16,16,17,13),25,datacol=11L)
  put("EU cohesion",data[["EU cohesion"]],paste0("Cohesion policy    /    ",mlab(k$period)," vs ",mlab(k$prior_period)),
    "€M. Cumulative ERDF and JTF eligible costs for research facilities and activity. EU and national shares. Change is the net difference from the preceding full cycle. B = older reference row. R = status other than Sent. * = prior-cycle flag. A missing field stays blank.",
    c(19,14,16,16,16,16,16,18,10,15,17,20,19,17,18,17,17,17,13,18,12),25,datacol=8L)
  put("EU27 sources",data[["EU27 sources"]],"Domestic programmes    /    Sources and definitions",
    "Select Open source for each national data product. The primary series appears on National detail. Additional series can overlap, cover different years, or refer to a particular institution. The Files register in the EU27 workbook identifies exact downloads.",
    c(19,19,31,13,18,21,17,15,13,16,16,16,14,17,63,42,13,15,16,17,17,13,42),78,
    c("source","scope","basis","method","caution","message"))
  put("Health flows",data[["Health flows"]],"Horizon Health    /    EU27 education and research organisations",
    "€M. Monthly signed allocations. The first three numeric columns are trailing 12-month amounts. HES covers the education sector. REC covers research organisations. Projects and funded participants count distinct monthly identifiers.",
    c(15,19,19,16,14,14,14,17,17,17,15,15))
  put("Cohesion cycles",data[["Cohesion cycles"]],"Cohesion policy    /    Cumulative eligible costs",
    "€B. Each cycle covers the same 27 countries. Plan, selected projects and declared costs are separate stages. Fixed, intangible and activity costs add to selected project costs. The timing of releases is irregular.",
    c(15,17,17,17,17,17,17,18,16,12,12,17))
  put("EU reporting",data[["EU reporting"]],"Latest observations    /    Reporting year by country and series",
    "Latest available value in full euros, except public_share, expressed as a fraction. Prior refers to the immediately preceding year. Empty year means no observed value. The common years used for the note can be earlier than the latest national data.",
    c(20,31,13,24,14,24,14,13,12),23,NULL,2)
  put("Local institutes",data[["Local institutes"]],"The 27 health institutions    /    Domestic evidence",
    "Amounts in millions of local currency. A direct record is a budget or recipient commitment. Linked values are entire projects or schedules. A blank is unavailable. Where no fixed match exists the source link opens the national screen. Check keys in the last column.",
    c(19,14,35,15,15,16,16,14,20,19,22,20,17,14,16,18,16,53,73),68,c("institution","status","instrument","basis","notes","key"))
  setRowHeights(w,"Local institutes",4+which(data[["Local institutes"]]$name=="Slovakia"),130)
  put("Release log",z$eu27_updates,"Funding releases    /    What changed since the last run",
      "Full currency units. Status compares the displayed value with the prior build, separate from year-on-year growth. Revised means the value changed for the same period and basis. Coverage counts reporting countries for EU rows. First observation means no earlier log entry.",
      c(18,38,22,16,14,23,16,23,20,21,14,17,16,16,15,15,22,22,16,16),38,c("measure","basis","seen_basis"))
  if(focus)eu_details(ctx,z,w,put)
}
eu_details<-function(ctx,z,w,put){
  put("Programme history",z$national_history |>select(country,series,period,currency,value,eligible,comment,records,reported,known_hosts,quarters),
    "Domestic series    /    Reporting history",
    "Full local currency. Eligible periods can enter the comparison. For rolling series, periods are 12-month blocks ending at the common cutoff month. Known hosts counts unique names in this field only. A missing reported value stays blank.",
    c(14,19,16,15,23,13,42,13,13,15,14),29,"comment",2)
  # Consolidate only comparable record columns. Country row basis and currency are preserved.
  local<-z$national_data |>select(country,series,period,currency,amount,institution,reference,institution_id,programme,status)
  de<-z$de_grants |> filter(reason=="In scope") |>transmute(country="DE",series="DE_FK",period=month,currency="EUR",
          amount=eur,institution=recipient,reference,institution_id=id,programme=code,status="Start")
  fr<-z$fr_partner_awards |> filter(reason=="In scope") |>transmute(country="FR",series="FR_ANR",period=month,currency="EUR",
          amount=eur,institution=applicant,reference,institution_id=rnsr,programme=project,status="Partner")
  full<-bind_rows(local,de,fr) |>arrange(country,series,desc(period),desc(amount),reference)
  put("Programme records",full,"Domestic releases    /    Underlying records",
    "Full local currency. Filter on series, period and country before calculating. Records can be budget lines, annual instalments, project commitments or partner allocations. Ambiguous records in the Polish screen are excluded. Original links and other fields are in the data exports.",
    c(14,19,16,14,23,50,32,25,36,22),22,NULL,2)
  put("Institution subsets",z$national_institutes |>select(country,entity,series,period,currency,value,total,share,records),
      "Named recipients    /    Subsets of domestic series",
      "Full local currency. Use the Swedish project-year overlap with Karolinska and the Slovenian recipient ID 302. Shares are of the respective programme totals. See the German and French tables in the full backup for additional institutional detail.",
      c(14,39,20,15,14,24,24,16,13),31,"entity")
  put("Grant recipients",z$health_recipients |>transmute(country,organisationID,name,activityType,health_rank,
         latest_m=eur_now/1e6,prior_m=eur_prior/1e6,yoy,projects_now,projects_prior,health_48m=eur_48m/1e6,
         latest_health,all_fields_m=all_now/1e6,all_yoy),
      "Horizon Europe    /    Legal participants by country",
      "€M. Education and research organisations with a positive contribution in the 48-month window. Health rank uses the latest 12 months. An empty rank means no positive Health allocation. Health_48m covers the full window. All fields is the latest rolling year.",
      c(14,20,55,16,16,16,16,16,16,16,17,17,17,15),38,"name",2)
  put("Grant records",z$health_participants |>transmute(country,month,name,net_eur=netEcContribution,projectID,
         organisationID,order,role,activityType,period,url,ecSignatureDate,project_status,endOfParticipation),
      "Horizon Health    /    Participant contributions",
      "Full EUR. Participant order identifies distinct rows for the same organisation and project. A common project can have more than one funded organisation or country. Use the URL for the project record.",
      c(14,16,53,20,17,19,12,18,18,16,18,18,22,18),38,"name",2)
  put("Programme list",z$cohesion_programmes |>select(country,programme,title,plan,selected,declared,declared_share,rows,older,under_review),
       "Regional funds    /    Managing programmes",
       "Full EUR. Current cycle by CCI and country across the three research fields. Do not add observations from one cumulative release to another. Older counts carried rows. Under review counts statuses other than Sent.",
       c(14,24,55,22,22,22,17,12,12,16),39,"title",2)
  vals<-bind_rows(z$eu27_values,z$health_gbard |>filter(country%in%names(eu27)) |>
       transmute(dataset="gba_nabsfin07",country,year,sector="GBARD",detail=objective,eur,flag,updated))
  put("Eurostat annual",vals |>arrange(country,dataset,desc(year),sector,detail),
       "Eurostat    /    Underlying annual values",
       "Amounts converted from MIO_EUR to full EUR. Flag codes include p provisional, e estimated, b break, d different definition and c confidential. A missing number can still have a source flag. The availability of breakdowns varies.",
       c(23,14,13,15,25,24,15,19))
  put("Coverage by year",z$eu27_pairs,"Eurostat    /    Reporter coverage and matched growth",
       "Reported total = sum of reporting member states, in EUR. Pair_now and pair_prior require the same countries in adjacent years. The reported total may cover more countries than the paired change. No missing value is converted to zero.",
       c(12,31,15,13,25,25,25,16))
  put("Local filters",z$national_filters,"Domestic funding    /    Source controls",
       "Published and screen counts follow each named release. Exclusions can refer to coverage, duplicate records or missing data. The note gives their basis. National detail identifies the last comparable period.",
       c(14,30,15,14,14,78),50,c("note","group"))
  put("Funding sources",z$sources |>filter(!source%in%c("U.S. Treasury","NIH RePORTER","PubMed","NSF Award Search","USAspending","UKRI Gateway to Research")) |>
         mutate(endpoint=paste("API / file",endpoint)),"Source register    /    European Union",
       "Source family, publication, reference period, time field, inclusion rules, checked date and endpoint. National sources are grouped by release family. See EU27 sources for every included domestic series.",
       c(32,22,19,36,33,56,57,44,73,18,18,18,16,27),118,c("source","figures","product","time_field","measure","population","pull","endpoint","unit"))
  files<-bind_rows(z$eu27_files |>transmute(code="EU",file,url,rows=records,checked,sha256),
       z$health_sources |>transmute(code=case_when(dataset=="EU health budgets"~"EU",startsWith(dataset,"German")~"DE",TRUE~"FR"),
          file=dataset,url,rows=count,checked,sha256),
       z$national_files |>transmute(code=country,file,url,rows,checked=ctx$asof,sha256)) |>arrange(code,file)
  put("Files",files,"European and national releases    /    Retrieval log",
      "Public archive and request links. File hashes cover the received bytes. A portal can require a separate query or public token. Polish cursor pages share an endpoint. See the separate CORDIS metadata in the data folder.",
      c(15,32,19,16,18,75))
  put("EU checks",z$validation |>slice(match("EU27 reference years match government funding coverage",check):n()),"EU27 checks    /    Reconciliations",
      "The workflow verifies raw data against published totals and source filters before publication. An optional domestic programme with an explicit gap can pass the disclosure test. Review the loaded field in National detail.",
      c(68,25,25,18,15))
}

eu_book_index<-function(ctx,w,setup,headrow,textcell,sheetline,helper,block){
  link<-createStyle(fontSize=10,fontColour=navy,fgFill="#EFF4F7",textDecoration=c("underline","bold"),valign="center",halign="center")
  jumpstyle<-createStyle(fontSize=10.5,fontColour=navy,textDecoration="underline",valign="center",indent=1)
  refs<-list()
  jump<-function(tab,row,cols,dest,display=dest,style=link) {
    sheetline(tab,row,cols,display,style)
    address<-paste0(int2col(min(cols)),row)
    refs[[tab]][[address]]<<-dest
  }
  eu_view_links(jump)
  for(tab in setdiff(names(w),"EU27 view")){
    jump(tab,3,1,"Index")
    jump(tab,3,2:3,"EU27 view","Member state")
    jump(tab,3,4:5,"EU charts")
    setRowHeights(w,tab,3,20)
  }
  tab<-"Index"
  setup(tab,paste0("EU27 Research Funding    /    ",mlab(ctx$end,TRUE)),
      "Choose a sheet below. On EU27 view, use the list in B5 to switch countries. The PDF and workbook share the same source vintage. All monetary values are nominal. The full data exports contain additional fields, sources and release flags.",
      c(27,53,27,53),navy,0,4)
  jump(tab,3,1,"EU27 view");jump(tab,3,2,"EU charts");jump(tab,3,3,"National detail");jump(tab,3,4,"EU27 sources")
  setRowHeights(w,tab,3:21,c(22,27,rep(30,17)))
  headrow(tab,4,1,c("Member state tables","Scope","Source details","Scope"))
  lookup<-c(eu_index,eu_additional)
  stopif(!setequal(names(lookup),setdiff(names(w),"Index")),"Review EU book index")
  for(i in seq_along(lookup)){
    j<-if(i<=13)1 else 3;r<-4+(i-1)%%13+1L
    key<-names(lookup)[i];jump(tab,r,j,key,key,jumpstyle)
    textcell(tab,r,j+1,lookup[[i]],helper)
  }
  sheetline(tab,18,1:4,paste("How to read the",mlab(ctx$end,TRUE),"comparison"),block)
  for(i in 1:3)sheetline(tab,18+i,1:4,eu_kicker(ctx)[i],helper)
  setRowHeights(w,tab,19:21,38)
  refs
}
eu_chart_tab<-function(ctx,w,setup,headrow,textcell,sheetline,helper,block){
  nm<-"EU charts"
  setup(nm,"EU27 Research Funding    /    Chart data",
    "The charts are linked to the tables on this sheet. Changes to those cells affect these charts only. Refresh all published outputs in R. Monthly signed amounts are rolling sums. Cohesion policy data are cumulative at irregular reporting dates.",
    c(17,18,18,15,15,15,15,15,15,15),navy,0,4)
  x<-eu_chart_inputs(ctx)
  for(i in 1:2){
    row<-c(4L,44L)[i]
    sheetline(nm,row,1:10,c("A    /    Horizon Health allocations by recipient sector    •    Rolling year, €M",
           "B    /    Public research under cohesion policy    •    Cumulative eligible cost, €B")[i],block)
    setRowHeights(w,nm,row,27)
    headrow(nm,row+1,1,names(x[[i]]))
    writeData(w,nm,x[[i]],startRow=row+2,colNames=FALSE)
    rr<-row+1+seq_len(nrow(x[[i]]))
    addStyle(w,nm,createStyle(numFmt=if(i==1)'#,##0.00' else '#,##0.000',fontSize=10,valign="center"),rr,2:3,gridExpand=TRUE)
    addStyle(w,nm,createStyle(fontSize=10,fontColour=navy,valign="center"),rr,1,gridExpand=TRUE)
    setRowHeights(w,nm,rr,17)
    setRowHeights(w,nm,row+1,30)
  }
  sheetline(nm,23,4:10,"B    /    Research projects selected and expenditure declared",block)
  sheetline(nm,43,1:10,"Source A   EC CORDIS. Each amount covers a full year ending in the displayed month. The series moves forward one month at a time.",helper)
  sheetline(nm,45,4:10,"Reading the comparisons",block)
  for(i in 1:3){
    r<-46+2*(i-1)
    mergeCells(w,nm,cols=4:10,rows=r:(r+1))
    textcell(nm,r,4,eu_kicker(ctx)[i],helper)
    setRowHeights(w,nm,r:(r+1),25)
  }
  sheetline(nm,54,1:10,"Source B   EC DG REGIO. EU and national eligible costs. Compare releases by difference. Do not add the columns together.",helper)
  setRowHeights(w,nm,c(23,43,54),24)
}
eu_chart_inputs<-function(ctx){
  x<-ctx$states$health_monthly |>filter(is.finite(both_12m))
  a<-tail(ctx$states$cycles,8)
  list(tibble(Period=short_month(x$month),Education=x$health_hes_12m/1e6,Research=x$health_rec_12m/1e6),
       tibble(Period=short_month(a$period),Selected=a$selected/1e9,Declared=a$declared/1e9))
}
