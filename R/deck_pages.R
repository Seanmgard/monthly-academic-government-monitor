# Stable, data-driven draft text. An issue-specific copy file can refine these
# points without overriding the chart series or precomputing any table cells.
deck_pages<-function(ctx,z){
  e<-ctx$end;eu<-ctx$eu_end;m<-z$monthly |>arrange(month)
  en<-dmonth(e);f<-drange(e,3);tt<-drange(e,12);ey<-drange(eu,12)
  base<-as.integer(substr(e,6,7))
  long<-dmonth(e,TRUE);eu_long<-dmonth(eu,TRUE)
  u<-function(k){
    # R's dynamic lookup is deliberate here. This refers to a fixed source label.
    x<-z$sources$url[match(k,z$sources$source)]
    if(length(x)!=1||is.na(x)||!grepl("^https://",x))return("")
    x
  }
  treasury<-u("U.S. Treasury");nih<-u("NIH RePORTER");pub<-u("PubMed")
  gov<-u("USAspending");nsf<-u("NSF Award Search");ec<-u("EC CORDIS")
  d<-list()
  b<-function(lead,body,url="") list(lead=lead,body=body,url=url)
  add<-function(id,title,sub,left,chart,table,foot,source,url,insights,group,width=463,method="",right="Analyst insights"){
    d[[id]]<<-list(id=id,title=title,sub=sub,left=left,right=right,chart=chart,table=table,foot=foot,
      source=source,url=url,insights=insights,group=group,width=width,method=method)
  }
  ch<-function(pair)ratio(pair[2],pair[1])
  hy<-function(v,n=3)dp(ch(dpair(v,n)))
  val<-function(pair,scale=1,d=0)dn(pair[2]/scale,d)
  latest<-function(v,n=3,scale=1,d=0)val(dpair(v,n),scale,d)
  line<-function(pair,pre="",post="",digits=0)paste0(pre,dn(pair[2],digits),post," versus ",pre,dn(pair[1],digits),post," a year earlier (",dp(ch(pair)),").")
  comp<-function(x,k=3,s=1)dpair(x,k)/s
  rate<-function(a) vapply(tail(seq_along(a),12),function(i)ch(dpair(head(a,i),12))*100,numeric(1))
  cash<-comp(m$outlays,3,1e6);grant<-comp(m$awards,3,1e6);starts<-comp(m$new_rp)
  s10<-comp(m$s10,12);s10m<-comp(m$s10_usd,12,1e6)
  cont<-comp(m$net_obligations,3,1e6);ns<-comp(m$nsf);pm<-comp(m$pubmed)
  h<-z$health_allocation;ge<-z$health_country_totals
  hp<-c(h$eur_prior,h$eur_now)/1e6
  x<-dchart(substr(dmonth(tail(m$month,12)),1,3),rate(m$outlays),rate(m$awards),
    c("NIH cash outlays","NIH grant dollars"),"0%","line","Y/Y")
  tab<-dtab(c("NIH cash outlays","NIH grant awards","Lab contracts","EU Horizon Health"),
    list(comp(m$outlays,12,1e9),comp(m$awards,12,1e9),comp(m$net_obligations,12,1e6),hp),
    "Trailing 12 months",c(2,2,1,1),c("$","$","$","€"),c("B","B","M","M"),pct=c(2,1,1,1))
  add("view","Monthly Academic & Government Monitor",
    paste0("Over the past year, NIH grants changed ",hy(m$awards,12)," and net outlays changed ",hy(m$outlays,12),". Horizon Health commitments to EU27 institutions changed ",dp(ch(hp)),"."),
    "NIH funding growth  /  trailing 12 months",x,tab,
    paste0("US through ",en,". Horizon Health through ",dmonth(eu),"."),
    "US Treasury, NIH RePORTER, USAspending, PubMed and European Commission CORDIS.",treasury,
    list(b("US funding",paste0("In ",f,", NIH reported ",val(starts)," new research project awards. Grant dollars changed ",dp(ch(grant))," and net cash outlays changed ",dp(ch(cash)),".")),
      b("Shared equipment",paste0("Over 12 months NIH awarded ",val(s10)," S10 grants worth $",val(s10m,1,1),"M. Average funding per award changed ",dp(ch(s10m/s10)),".")),
      b("Research activity",paste0("Our PubMed panel captured ",val(pm)," papers in three months, a change of ",dp(ch(pm)),", versus ",hy(m$all_pubmed)," for all entries.")),
      b("European funding",paste0("EU27 higher education and research organisations secured €",val(hp,1,1),"M. Allocations rose in ",sum(ge$delta>0)," of 27 countries."))),
    "Investment view",right="Our take")
  a<-m$outlays
  ft<-list(comp(a,1,1e6),cash,comp(a,base,1e6),comp(a,12,1e6))
  tab<-dtab(c(long,"Last 3 months","Calendar YTD","Trailing 12 months"),ft,"Net outlays  ($M)",0,"$",pct=c(1,1,1,2))
  add("cash","NIH cash outlays",
    paste0("NIH disbursed $",val(cash,1e3,2),"B in ",f,". Cash outlays changed ",dp(ch(cash))," year over year versus ",dp(ch(grant))," for grant dollars."),
    "Monthly net outlays  /  $ billions",dmonthly(m$month,a,1e9,"$0.0"),tab,
    "YTD begins in January. Each comparison uses the same months a year earlier.",
    "US Treasury, Monthly Treasury Statement, Table 5. Net outlays cover all NIH activities.",treasury,
    list(b("Latest month",paste0("NIH recorded ",line(ft[[1]],"$","M"))),
      b("Three-month trend",paste0("Over the latest three months, net outlays totaled ",line(cash/1e3,"$","B",2))),
      b("Calendar-year comparison",paste0("Grant dollars changed ",hy(m$awards,base)," year over year and net outlays changed ",hy(a,base)," over the same period.")),
      b("Implications for lab suppliers","Cash includes payments on earlier commitments. Compare the next three months of outlays with new grant activity before revising recurring supply assumptions.")),
    "US funding")
  my<-comp(m$myf_usd,3,1e6);regular<-comp(m$non_myf,3,1e6)
  zavg<-(comp(m$new_rp_usd)-comp(m$new_rp_myf_usd))/(starts-comp(m$new_rp_myf))/1e3
  tab<-dtab(c("Total grant funding","Multiyear funding","Other grant funding","New project awards","Average, ex multiyear"),
    list(grant,my,regular,starts,zavg),f,0,c("$","$","$","","$"),c("M","M","M","","K"))
  add("grants","NIH awards and new projects",
    paste0("New research project awards changed ",dp(ch(starts))," in ",f,". The average award excluding multiyear projects changed ",dp(ch(zavg)),"."),
    "New research project awards  /  count",dmonthly(m$month,m$new_rp),tab,
    "The average covers new research projects only. Funding rows cover all grants.",
    "NIH RePORTER. Positive parent notices by notice date. New projects use type 1 and research project mechanism RP.",nih,
    list(b("New research projects",paste0("NIH made ",line(starts))),
      b("Funding mix",paste0("Multiyear awards accounted for ",dp(my[2]/grant[2],1,FALSE)," of grant dollars versus ",dp(my[1]/grant[1],1,FALSE)," last year. Other grant funding changed ",dp(ch(regular)),".")),
      b("Funding per new project",paste0("After excluding multiyear awards, the average new research grant was ",line(zavg,"$","K"))),
      b("Academic breadth",paste0("Funding increased at ",tail(m$higher,1)," of the fixed 50 academic recipients. The cohort’s combined funding changed ",dp(tail(m$cohort_yoy,1)),"."))),
    "US funding")
  s<-z$s10_grants
  ins<-function(k)filter(s,month%in%months_to(if(k==0)e else shift(e,-12),12))
  ib<-ins(-12);ia<-ins(0)
  labs<-c("Microscopy","Mass spectrometry","Magnetic resonance","Cytometry","Computing","Genomics & spatial")
  amt<-function(a)map_dbl(labs,~sum(a$amount[a$technology==.x])/1e6)
  v<-c(median(ib$amount),median(ia$amount))/1000
  group<-c(sum(ib$amount>=1e6),sum(ia$amount>=1e6))
  tab<-dtab(c("S10 awards","Total funding","Average award","Median award","Awards of $1M or more"),
     list(s10,s10m,s10m*1000/s10,v,group),"Trailing 12 months",c(0,1,0,0,0),c("","$","$","$",""),c("","M","K","K",""))
  add("equipment","NIH shared instrumentation",
    paste0("NIH made ",val(s10)," S10 awards worth $",val(s10m,1,1),"M over the past year. The award count changed ",dp(ch(s10))," and funding changed ",dp(ch(s10m)),"."),
    "S10 funding by technology  /  $ millions",
    dchart(c("Microscopy","Mass spec","MRI / NMR","Cytometry","Computing","Genomics¹"),amt(ib),amt(ia),c("Year earlier",tt),"$0"),
    tab,"¹ Genomics includes spatial tools. The table includes all technology categories.",
    "NIH RePORTER. S10 notices, classified once by title. Awards represent equipment funding commitments.",nih,
    list(b("Funding per award",paste0("Median award size was ",line(v,"$","K"))),
     b("Higher-value purchases",paste0("NIH awarded ",group[2]," grants of at least $1M versus ",group[1]," in the prior year. This threshold helps separate large systems from smaller instruments.")),
     b("Microscopy",paste0("Microscopy funding reached ",line(c(amt(ib)[1],amt(ia)[1]),"$","M",1))),
     b("Mass spectrometry",paste0("NIH awarded ",sum(ia$technology==labs[2])," mass spectrometry grants versus ",sum(ib$technology==labs[2])," last year. Their combined value changed ",dp(ch(c(amt(ib)[2],amt(ia)[2]))),"."))),
    "US instrumentation")
  ns12<-comp(m$nsf,12);mri<-comp(m$mri,12)
  tab<-dtab(c(long,"Last 3 months","All fields, 12 months","Instrumentation, 12m"),
    list(comp(m$nsf,1),ns,ns12,mri),"NSF awards")
  add("nsf","National Science Foundation awards",
    paste0("NSF recorded ",val(ns12)," awards in the past year (",dp(ch(ns12)),"). Major Research Instrumentation awards totaled ",val(mri)," versus ",dn(mri[1])," a year earlier."),
    "Newly reported NSF awards  /  all fields",dmonthly(m$month,m$nsf),tab,
    "Instrumentation awards form a subset of the all-field count.",
    "NSF Award Search. Distinct IDs by award date. Major Research Instrumentation uses a title and program screen.",nsf,
    list(b("Award cycle",paste0("Across all fields, the latest three months accounted for ",line(ns))),
       b("Latest month",paste0("NSF reported ",line(comp(m$nsf,1)))),
       b("Equipment exposure",paste0("The Major Research Instrumentation program represented ",dp(mri[2]/ns12[2],1,FALSE)," of all NSF awards over 12 months, versus ",dp(mri[1]/ns12[1],1,FALSE)," last year.")),
       b("Supplier implications","Broad awards indicate the size of the future research base. The instrumentation program and NIH S10 awards are more specific measures of equipment funding.")),
    "US funding")
  H<-comp(m$HHS,3,1e6);V<-comp(m$VA,3,1e6)
  tab<-dtab(c("HHS","Veterans Affairs","Total obligations","Contract actions"),
     list(H,V,cont,comp(m$actions)),f,c(1,1,1,0),c("$","$","$",""),c("M","M","M",""),bold=3L)
  add("contracts","Federal lab equipment and supplies",
    paste0("HHS and Veterans Affairs recorded $",val(cont,1,1),"M of net lab obligations in ",f,". The dollar change was ",dp(ch(cont))," on ",hy(m$actions)," growth in contract actions."),
    "Net contract obligations  /  $ millions",dmonthly(m$month,m$net_obligations,1e6,"$0"),tab,
    "Net obligations include additions and cancellations. Actions include modifications.",
    "USAspending. HHS and VA contract transactions, product and service code 6640, by action date.",gov,
    list(b("Agency mix",paste0("HHS obligations reached ",line(H,"$","M",1))),
       b("Veterans Affairs",paste0("The VA accounted for ",dp(V[2]/cont[2],1,FALSE)," of the total. Its obligations changed ",dp(ch(V))," year over year.")),
       b("Latest month",paste0("In ",en,", net obligations totaled ",line(comp(m$net_obligations,1,1e6),"$","M",1))),
       b("Revenue implications","Large federal contracts can cover several delivery periods. Use signed obligations to assess order timing and check delivery dates before changing quarterly sales estimates.")),
    "US procurement")
  screen<-z$papers |>filter(in_panel)
  pubpair<-function(q,n=3)c(sum(q$month%in%months_to(shift(e,-12),n)),sum(q$month%in%months_to(e,n)))
  excl<-pubpair(filter(screen,!review_article))
  nm<-pubpair(filter(screen,named_matches>0))
  allp<-comp(m$all_pubmed)
  tab<-dtab(c("Screened papers","Excluding reviews¹","Named platforms²","All PubMed entries"),
    list(pm,excl,nm,allp),f)
  pa<-map(1:3,function(i)b(ctx$feature$lane[i],unname(ctx$text[paste0("paper_",i)]),
    if(is.na(ctx$feature$pmid[i]))"" else paste0("https://pubmed.ncbi.nlm.nih.gov/",ctx$feature$pmid[i],"/")))
  add("papers","PubMed research activity",
     paste0("We identified ",val(pm)," papers in ",f,", a change of ",dp(ch(pm))," year over year. Excluding reviews and meta-analyses, growth was ",dp(ch(excl)),"."),
     "Monthly papers in the tracked panel",dmonthly(m$month,m$pubmed),tab,
     "¹ Excludes meta-analyses too.   ² Includes named companies and products.",
     "NCBI PubMed, by entry date. Counts use distinct PMIDs. The three study headings link to their abstracts.",pub,
     c(list(b("Breadth of research",paste0("The panel represented ",dn(1e5*pm[2]/allp[2])," per 100,000 new PubMed records versus ",dn(1e5*pm[1]/allp[1])," last year."))),pa),
     "Research activity",right="Analyst insights and selected papers")
  pt<-dpapers(z,e)
  themes<-dptable(pt,"Theme");devices<-dptable(pt,"Named")
  pnote<-paste0("Latest 12m covers ",tt,". The 3m column covers ",f,".")
  psource<-"NCBI PubMed, title and abstract queries by entry date. One PMID per row topic. A paper can appear in multiple rows."
  top<-themes$raw[1,]
  insight<-function(id,name){
     a<-filter(pt,ID==id)
     if(nrow(a)==0)return(b(name,"This topic is outside the active search panel. Check the saved search definitions."))
     b(name,paste0("The latest year produced ",dn(a$latest)," matches versus ",dn(a$prior)," previously. The last three months contributed ",dn(a$latest3)," versus ",dn(a$prior3)," a year ago."))
  }
  add("themes","PubMed mentions by research area",
    paste0(top$Topic," had the largest publication count in the tracked themes. It generated ",dn(top$latest)," papers in the past year versus ",dn(top$prior)," previously."),
    "Research themes  /  distinct papers",NULL,themes,pnote,psource,pub,
    list(insight(top$ID,top$Topic),insight("D08","Liquid biopsy and residual disease"),
         insight("A05","Proteomics workflows"),b("Interpreting ticker exposure","The tickers identify companies exposed to a research area. A paper can discuss a method without referring to a particular supplier.")),
    "Research activity",width=493,method="Ranked by latest count. Related tickers indicate exposure. Growth compares equal periods a year apart.")
  add("devices","PubMed mentions by platform",
     paste0("Named companies and platforms appeared in ",val(nm)," papers in ",f," (",dp(ch(nm)),"). The broader research panel changed ",dp(ch(pm)),"."),
     "Selected companies and platforms  /  distinct papers",NULL,devices,pnote,psource,pub,
    list(insight("S03","10x Genomics"),insight("S04","Bruker spatial platforms"),insight("G05","Oxford Nanopore"),
        b("Small denominators","A new platform can post triple-digit growth with very few additional papers. Compare the absolute change with the broader platform family.")),
    "Research activity",width=482,method="Selected recurring searches. A product can also match a broader company search. The latest three months are part of the last 12 months.")
  mt<-z$nih_matches;attr(mt,"rules")<-z$nih_mention_rules
  hn<-dnotice(mt,e)
  gn<-hn$table$raw
  fy<-hn$year;lastfy<-paste0("FY",substr(fy,3,4))
  g<-function(key,k="awards"){
    w<-gn |> filter(code==key,period%in%paste0("FY",substr(c(fy-1L,fy),3,4))) |>arrange(through)
    as.numeric(w[[k]])
  }
  item<-function(code,tag)b(tag,paste0("Matching notices totaled ",dn(g(code)[2])," versus ",dn(g(code)[1])," in the previous fiscal year. Total award value was $",val(g(code,"dollars"),1e6,1),"M."))
  foot<-if(hn$partial)paste0("* October–",month.name[base]," only.  A dash indicates zero matches.") else "Full fiscal years ending September. A dash indicates zero matches."
  if(base==10)foot<-"* October only. A dash indicates zero matches."
  cov<-z$nih_text_coverage
  when<-if(!is.null(ctx$mention_asof))ctx$mention_asof else ctx$core_asof
  add("mentions","NIH grant mentions by platform",
      paste0("In ",lastfy,", ",val(g("10x Genomics"))," grants cited a tracked 10x product and ",val(g("Bruker"))," cited a Bruker spatial product. Grant dollars measure the full research award."),
    "NIH title and abstract matches",NULL,hn$table,foot,
    paste0("NIH RePORTER. ",dn(sum(cov$with_abstract))," abstracts and ",dn(sum(cov$title_only))," title-only notices screened. Grant text checked ",daylabel(when),"."),nih,
    list(item("10x Genomics","10x Genomics"),item("Bruker","Bruker"),item("MS","Mass spectrometry"),
      b("What the dollars measure","Each company total counts an application only once across its listed products. The full award may also fund staff, facilities and other equipment.")),
    "Grant mentions",width=505,method="Rows show full grant value and distinct application IDs. A company row counts each grant once across its products.")
  hes<-c(sum(ge$hes_prior),sum(ge$hes_now))/1e6;rec<-c(sum(ge$rec_prior),sum(ge$rec_now))/1e6
  uniqueorgs<-function(s){
   v<-z$health_participants |>filter(period==s,netEcContribution>0)
   n_distinct(v$organisationID)
  }
  org<-c(uniqueorgs("Prior"),uniqueorgs("Latest"));pro<-c(h$projects_prior,h$projects_now)
  top6<-head(arrange(ge,desc(eur_now),country),6)
  cn<-top6$name;cn[cn=="Netherlands"]<-"Netherlands"
  tab<-dtab(c("Higher education","Research bodies","EU27 total","Distinct projects","Recipient institutions"),
     list(hes,rec,hp,pro,org),"Trailing 12 months",c(1,1,1,0,0),c("€","€","€","",""),c("M","M","M","",""),bold=3L)
  stopif(any(abs(hes+rec-hp)>.00001)||nrow(ge)!=27L,"Horizon Health reconciliation failed.")
  add("europe","EU health research funding",
    paste0("Horizon Europe Health commitments to EU27 higher education and research organisations reached €",val(hp,1,1),"M (",dp(ch(hp)),") in the year to ",eu_long,"."),
    "Horizon Health commitments  /  € millions",
    dchart(cn,top6$eur_prior/1e6,top6$eur_now/1e6,c("Year earlier",ey),"€0"),
    tab,"The chart shows the six largest current recipients by country. The table covers all 27.",
    "European Commission CORDIS. Positive net contributions to EU27 education and research bodies by grant signature date.",ec,
    list(b("Higher education",paste0("EU commitments to higher education institutions totaled ",line(hes,"€","M",1))),
      b("Project size",paste0("Across ",pro[2]," distinct projects, average EU27 institutional funding per project was ",line(hp/pro,"€","M",2))),
      b("Country breadth",paste0("Funding rose in ",sum(ge$delta>0)," of 27 countries. ",ge$name[which.max(ge$delta)]," saw the largest increase and ",ge$name[which.min(ge$delta)]," the largest decrease.")),
      b("Scope of the signal","These project commitments can span multiple years. Check domestic grant activity before extrapolating to total institutional purchasing.")),
    "Europe")
  # Four recurring national programs share the year-end but have different
  # funding bases. No national inputs are summed or translated into Horizon euros.
  ids<-c("DE","FR","ES","AT");keys<-c("DE","FR_ANR","ES","AT_FWF")
  national<-z$national_countries
  names2<-c("Germany","France","Spain","Austria")
  local<-national[match(ids,national$country),]
  flags<-local$loaded %in% TRUE & local$currency%in%"EUR" & local$period%in%eu & local$prior_period%in%shift(eu,-12) &
            is.finite(local$value)&is.finite(local$prior)&local$prior>0
  nh<-ge[match(ids,ge$country),]
  amounts<-unname(cbind(local$prior,local$value))/1e6;amounts[!flags,]<-NA
  tab<-dtab(c("Germany  /  Federal","France  /  ANR","Spain  /  AES","Austria  /  FWF"),
      lapply(1:4,function(i)amounts[i,]),"National programs",1,"€","M")
  chartok<-flags & is.finite(nh$yoy)
  bar<-if(any(chartok))dchart(names2[chartok],100*nh$yoy[chartok],100*local$yoy[chartok],
                 c("Horizon Health","Domestic program"),"0%",unit="Y/Y") else NULL
  eub<-z$health_countries |>filter(country=="EU27_2020")
  add("national","European national health programs",
    paste0("In the year to ",eu_long,", ",sum(local$yoy[flags]>0)," of ",sum(flags)," comparable national programs reported higher commitments. National measures differ in coverage."),
    "National and EU health funding  /  year-over-year change",bar,tab,
    paste0("Each series covers ",ey,". Program amounts are separate and cannot be added."),
    "CORDIS, German Förderkatalog, French ANR, Spain’s ISCIII, Austrian FWF and Eurostat health R&D budgets.",u("Federal Förderkatalog"),
    list(b("Germany",if(flags[1])paste0("Federal health project starts totaled ",line(amounts[1,],"€","M",1)) else "No matched year of federal project starts is available."),
      b("France",if(flags[2])paste0("ANR shares for health laboratories totaled ",line(amounts[2,],"€","M",1)) else "The ANR partner series has no matched year."),
      b("Spain and Austria","Spain records health grant decisions and Austria records health approvals. Each growth rate uses the prior year of its own program."),
      b("National context",paste0("Eurostat estimates EU27 government health R&D budgets at €",dn(eub$eur/1e9,2),"B for ",eub$year," (",dp(eub$yoy),"). This annual budget series covers a different period."))),
    "Europe")
  attr(d,"pubmed")<-pt
  attr(d,"national")<-tibble(country=ids,through=eu,prior_eur=amounts[,1]*1e6,latest_eur=amounts[,2]*1e6,
     local_yoy=ifelse(flags,local$yoy,NA_real_),horizon_yoy=nh$yoy,shown=chartok)
  attr(d,"bridge")<-list(reviewed=pm-excl,anynamed=nm,totals=pm,abstract_coverage=cov,years=hn$periods,health=hp)
  d
}
