# One portable HTML note. No network request is needed for charts or values.
note_web<-function(ctx,path,art) {
  esc<-escape_xml;style<-paste(readLines(file.path("assets","note.css"),warn=FALSE,encoding="UTF-8"),collapse="\n")
  body<-c('<!doctype html><html lang="en"><head><meta charset="utf-8">',
      '<meta name="viewport" content="width=device-width,initial-scale=1">',
      paste0("<title>",esc(publication_title)," | ",esc(status_text(ctx)),"</title><style>",style,"</style></head><body>"),
      '<main id="top"><article class="lead sheet">',paste0('<header><span>',esc(coverage_title),'</span><b>',status_text(ctx),'</b></header>'),
      paste0('<h1>',esc(publication_title),'</h1>'),
      paste0('<nav><a href="#f1">US AND EUROPE &nbsp; / &nbsp; FIGURES 1–10</a><span>',period_text(ctx),'</span></nav>'))
  spec<-copy_spec()
  for(j in seq_along(section_names)){
    body<-c(body,paste0("<section><h2>",section_names[j],"</h2>"))
    if(j==4)body<-c(body,'<div class="pair">')
    if(j>1)body<-c(body,if(j==6)'<ul class="papers">' else "<ul>")
    for(k in which(spec$section==j)) {
      snippet<-esc(ctx$text[k])
      if(j==6){
        a<-ctx$feature[k-9,]
        link<-if(!is.na(a$url))paste0('<a href="',esc(a$url),'">',esc(a$lane),'</a>') else esc(a$lane)
        snippet<-paste0('<b>',link,'</b><span>',snippet,'</span>')
      }
      body<-c(body,paste0(if(j==1)"<p>" else "<li>",snippet,if(j==1)"</p>" else "</li>"))
    }
    if(j>1)body<-c(body,"</ul>")
    if(j==4)body<-c(body,paste0('<aside><strong>EXCEL BACKUP</strong>',esc(backup_text(ctx)),'</aside></div>'))
    body<-c(body,"</section>")
  }
  body<-c(body,paste0('<footer>Data through ',daylabel(last_day(ctx$end)),' &nbsp; / &nbsp; Prepared ',daylabel(ctx$asof),'</footer></article>'))
  tr<-function(x,tag="td")paste0("<tr>",paste0("<",tag,">",esc(x),"</",tag,">",collapse=""),"</tr>")
  tbl<-function(dat)paste0('<table><thead>',tr(names(dat),"th"),'</thead><tbody>',
      paste0(apply(dat,1,tr),collapse=""),'</tbody></table>')
  for(i in seq_along(ctx$ex)){
    if(i%in%c(1,4,7))body<-c(body,paste0('<article class="figures sheet"><header><a href="#top">',esc(publication_title),'</a><b>',status_text(ctx),'</b></header>'))
    key<-chart_key(i);g<-ctx$meta[i,];name<-paste0(key,".svg")
    blob<-base64enc::base64encode(file.path(art,"svg",name))
    print_art<-if(i>=7)paste0('<img class="paper-chart" aria-hidden="true" alt="" width="1088" height="338" src="data:image/svg+xml;base64,',
           base64enc::base64encode(file.path(art,"print",name)),'">') else ""
    alt_link<-if(i==10)paste0('<a href="',access_urls[7],'">UKRI</a> ') else ""
    # The small-screen view stacks the graph above its table using the same SVG coordinate system.
    graph<-read_xml(file.path(art,"svg",name))
    xml_set_attr(graph,"viewBox","0 24 323 162");xml_set_attr(graph,"width","323");xml_set_attr(graph,"height","162")
    mobile<-base64enc::base64encode(charToRaw(enc2utf8(as.character(graph))))
    bytes<-base64enc::base64encode(file.path(art,"data",paste0(key,".csv")))
    tablebytes<-base64enc::base64encode(file.path(art,"data",paste0(key,"_table.csv")))
    dat<-ctx$ex[[i]]
    for(j in 2:ncol(dat))dat[[j]]<-if(i==10)pct(dat[[j]]) else fmt(dat[[j]],if(i%in%c(1,2,7))3 else 0)
    names(dat)<-c(if(i%in%c(5,8))"Category" else "Month",ctx$keys[[i]])
    desc<-paste(g$figure_name,g$unit,g$label,g$headline)
    extra<-more<-institutes<-""
    if(i==10) {
      eu<-ctx$europe$countries |>arrange(desc(herd_eur),country)
      uk<-ctx$europe$british;hh<-herd_info(eu)
      csv_link<-function(name,lab,d)paste0('<a download="',name,'.csv" href="data:text/csv;base64,',
          base64enc::base64encode(charToRaw(enc2utf8(readr::format_csv(d,na="")))),'">',lab,'</a>')
      institutes<-paste0(web_states(ctx,tbl,csv_link,esc),web_health(ctx,tbl,csv_link,esc))
      extra<-paste0('<a href="',access_urls[8],'">Eurostat</a>',
             csv_link("EU27_exposure","EU27 CSV",eu),csv_link("UK_grants","UK sample CSV",uk))
      tab_e<-eu |>transmute(Country=name,'R&D weight'=pct(herd_share,2,FALSE),'HES €M'=fmt(hes_eur/1e6,1),
          'Y/Y'=pct(hes_yoy),'Health €M'=fmt(health_eur/1e6,1),'REC €M'=fmt(rec_eur/1e6,1),'Govt share'=pct(gov_share,1,FALSE))
      tab_u<-uk |>transmute(Code=code,'Value £M'=fmt(gbp/1e6,1),'Y/Y'=pct(gbp_yoy),
             Starts=fmt(starts),'Starts Y/Y'=pct(starts_yoy),'Mean £K'=fmt(mean_gbp/1e3),'Median £K'=fmt(median_gbp/1e3))
      more<-paste0('<h3>EU27 country exposure</h3><p>Weights use ',hh$year,' ',hh$qualifier,
           ' Eurostat higher education R&amp;D. Government share uses ',hh$mix,', the latest common funding breakdown. ',
           'Horizon values cover the 12 months to ',mlab(ctx$eu_end),'. Health in this table covers HES only. REC covers research organisations across all fields. See the EU27 section below for combined Health.</p>',tbl(tab_e),
           '<h3>UK academic-led starts</h3>',tbl(tab_u),'<p>MR and BB are medical and bioscience finance references. UKRI lists no funder for ',
            fmt(uk$missing_funder[1]),' of ',fmt(uk$starts[1]),' starts. The sample includes both Research Grant and Research and Innovation.</p>')
    }
    body<-c(body,paste0('<figure id="f',i,'"><div class="phone"><h3>',esc(g$figure_name),'</h3><b>',esc(g$label),' &nbsp; ',esc(g$headline),'</b></div>',
       '<div class="wide">',print_art,'<picture><source media="screen and (max-width:750px)" width="323" height="162" srcset="data:image/svg+xml;base64,',mobile,'">',
       '<img loading="eager" alt="',esc(desc),'" width="1088" height="446" src="data:image/svg+xml;base64,',blob,'"></picture></div>',
       '<div class="phone"><strong>',esc(g$table_head),'</strong>',tbl(published_table(ctx,i)),
       '<p><a href="',access_urls[g$source_id],'">',if(i==10)"CORDIS" else "Source",'</a> &nbsp; ',esc(g$source),'</p><p>',alt_link,esc(g$note),'</p></div>',
       '<figcaption><details><summary>',if(i==10)"View EU27 countries, UK sample &amp; downloads" else "View data &amp; downloads",'</summary><div class="actions">',
       '<a href="',access_urls[g$source_id],'">',if(i==10)"CORDIS" else "Source",'</a>',alt_link,
       '<a download="',key,'.csv" href="data:text/csv;base64,',bytes,'">Series CSV</a>',
       '<a download="',key,'_table.csv" href="data:text/csv;base64,',tablebytes,'">Table CSV</a>',
       '<a download="',name,'" href="data:image/svg+xml;base64,',blob,'">Chart SVG</a>',
       extra,'</div><p>',esc(desc),'</p>',tbl(published_table(ctx,i)),more,tbl(dat),
       '<p>',esc(g$source),'</p></details>',institutes,'</figcaption></figure>'))
    if(i%in%c(3,6,10))body<-c(body,'<footer>Prior means the same period one year earlier. Changes use unrounded values. &nbsp; <a href="#top">Back to takeaways</a></footer></article>')
  }
  writeLines(enc2utf8(c(body,"</main></body></html>")),path,useBytes=TRUE)
  invisible(path)
}

# This expandable block stays outside the four-page print layout. No remote resources.
web_health<-function(ctx,tbl,csv_link,esc) {
  h<-ctx$health;d<-h$de;f<-h$fr;e<-h$eu;m<-ctx$eu_end
  scroller<-function(dat)paste0('<div class="table-scroll" tabindex="0">',tbl(dat),'</div>')
  grants<-h$grants[1:4,] |>transmute(Group=series,'Prior €M'=millions(eur_prior),'Latest €M'=millions(eur),
     'Y/Y'=pct(yoy),'Ex top'=pct(ex_largest_yoy),'Awards'=fmt(records),'Median €K'=fmt(median_eur/1e3))
  de<-d[c(2:7,1),] |>transmute(Institute=label,Field=if_else(id=="DE6","Selected institutions",focus),
      Prior=millions(prior),Latest=millions(total),'Y/Y'=pct(yoy),'Δ €M'=signed(change_eur/1e6))
  names(de)[3:4]<-paste(c(d$prior_year[1],d$year[1]),"€M")
  fr<-f[1:4,] |>transmute(Institute=id,Line=category,Programme=programme,
        Prior=millions(lfi_eur),Latest=millions(plf_eur),Change=pct(change_ratio))
  names(fr)[4:5]<-c(paste(f$lfi_year[1],"law €M"),paste(f$plf_year[1],"bill €M"))
  inst<-h$named |>transmute(Institute=institution,Country=country,'Prior €M'=millions(eur_prior,2),
         'Latest €M'=millions(eur,2),'Y/Y'=pct(yoy),Projects=fmt(grants),'Health €M'=millions(health_eur,2))
  eu<-e |>transmute(Country=name,Prior=millions(prior_eur),Latest=paste0(millions(eur),flag),
         'Y/Y'=pct(yoy),'% of R&D'=pct(health_share,1,FALSE))
  names(eu)[2:3]<-paste(c(e$year[1]-1L,e$year[1]),"€M")
  paste0('<details id="institutes"><summary>View health institutes, German and French grants &amp; budgets</summary>',
     '<h3>Domestic research grants</h3><p>Project starts in ',period(m,12),' versus ',period(shift(m,-12),12),
     '. ',esc(health_source_line(h)),'</p>',scroller(grants),
     '<p>Germany counts direct federal health projects across sectors. France counts ANR partner awards at 1,453 research units. ',
     'Five centres and the 423 Inserm-linked units are subsets of their country panels. Joint supervision does not establish parent income. ',
     'Ex top removes the largest record in each year. Recent starts can be revised.</p>',
     '<div class="actions"><a href="',esc(foe_site),'">Förderkatalog</a><a href="',esc(anr_site),'">ANR DGDS</a>',
        csv_link("Health_grants","Awards CSV",select(h$grants,-top_unit,-top_unit_prior)),
        csv_link("Health_monthly","Monthly CSV",h$monthly),'</div>',
     '<h3>Germany · Institutional funding</h3><p>Joint federal and state ',if(d$basis[1]=="SOLL")"plans" else "actuals",
     ' for six institutes. A separate project match is unavailable for the Berlin Institute of Health.</p>',
      scroller(de),'<div class="actions"><a href="',esc(de_site),'">BMFTR 1.2.2</a>',csv_link("German_institutes","German budgets CSV",d),'</div>',
     '<h3>France · State funding</h3><p>The initial law and the following year’s original proposal are separate from cash received. ',
       'The two INCa components are included in the combined line. Inserm’s ',h$invest$year[1],' initial plan includes €',millions(h$invest$investment_eur[1]),
       'M for investment across all asset types.</p>',scroller(fr),
       '<div class="actions"><a href="',esc(h$fr_site$url),'">Direction du Budget</a>',
        csv_link("French_institutes","French credits CSV",f),csv_link("French_investment","Investment CSV",h$invest),
         csv_link("Inserm_plan","Inserm payments plan CSV",h$payment),'</div>',
     '<h3>Horizon Europe · Allocations by institute</h3><p>One legal participant ID per institution. ',
      'All disciplines by signature date in the two periods above. Health is a subset. The amounts may overlap with EU sector totals.</p>',
       scroller(inst),'<div class="actions"><a href="',esc(access_urls[6]),'">EC CORDIS</a>',
       csv_link("Horizon_institutes","Institutes CSV",h$named),csv_link("Institute_history","History CSV",h$named_monthly),'</div>',
     '<h3>Government R&amp;D budgets for health</h3><p>Health objective, NABS 07, all sectors. ',
     'The share uses the country’s total R&amp;D budget. The EU27 aggregate comes from Eurostat. ',
     'Flags include p for provisional, e for estimated, b for a series break and d for a different definition.</p>',scroller(eu),
      '<div class="actions"><a href="',esc(gb_site),'">Eurostat GBARD</a>',csv_link("Health_budgets","Health budgets CSV",e),'</div>',
      '<p>Use each source separately. National budgets, institutional support and project commitments can overlap.</p></details>')
}

web_states<-function(ctx,tbl,csv_link,esc){
  q<-ctx$states;g<-q$countries;v<-q$examples[match(g$country,q$examples$country),];b<-q$year;k<-q$co;p<-q$agencies
  sc<-function(d)paste0('<div class="table-scroll" tabindex="0">',tbl(d),'</div>')
  block<-function(id,subject,body,x,raw,text="Download CSV"){
    paste0('<h3>',esc(subject),'</h3><p>',esc(body),'</p>',sc(x),'<div class="actions">',csv_link(id,text,raw),'</div>')
  }
  cp<-p |>transmute(Country=name,Measure=label,Basis=basis,Period=coalesce(period,"–"),Unit=coalesce(currency,"–"),
       'Prior M'=eu_n(prior,2),'Latest M'=eu_n(value,2),'Y/Y'=eu_pct(yoy))
  hh<-g |>transmute(Country=name,Recipients=fmt(orgs_now),'Prior €M'=eu_n(eur_prior,2),'Latest €M'=eu_n(eur_now,2),
       'Y/Y'=eu_pct(yoy),Example=v$institution,'Example €M'=eu_n(v$eur_now,2))
  row<-b |>transmute(Country=name,'Govt to education'=eu_n(public_hes),'Govt to govt'=eu_n(public_gov),
       'Govt share'=eu_pct(public_share,FALSE),'Medical'=eu_n(medical_both),'Equipment'=eu_n(equipment_both),
       'Budget'=eu_n(budget_recent),'Outturn'=eu_n(accounts_recent))
  li<-q$local |>transmute(Country=name,Institution=institution,Attribution=coalesce(attribution,"–"),
     Period=coalesce(period,"–"),Unit=coalesce(currency,"–"),'Latest M'=eu_n(value,2),Status=status)
  ch<-k |>transmute(Country=name,Plan=eu_n(plan),Selected=eu_n(selected),'Change'=eu_n(delta_selected,1,delta=TRUE),
      'Fixed assets'=eu_n(fixed_selected),'Declared'=eu_n(declared),'Share'=eu_pct(declared_share,FALSE),Flag=flag)
  paste0('<details id="eu27"><summary>EU27 investment, national programmes and health institutions</summary>',
     '<p>',paste(esc(eu_kicker(ctx)),collapse="</p><p>"),'</p>',
     block("EU27_Health","Horizon Health recipients",
        paste0("Education and research organisations in the year to ",mlab(ctx$eu_end),". The fixed example is included in each country’s total. Zero means no positive allocation signed in this period."),hh,
        left_join(g,select(v,country,institution,example_eur=eur_now,example_prior=eur_prior,organisationID),by="country"),"Health recipients CSV"),
     block("EU27_programmes","Domestic releases",
        "Millions of local currency. Compare within a row. Month dates denote rolling years. Cyprus relies on partial OpenAIRE data. Greece uses one preliminary component and Romania a call ceiling. See the source list for scope and exclusions.",cp,q$programme,"All national series CSV"),
     '<div class="actions">',paste0('<a href="',esc(p$url),'">',esc(p$name),'</a>',collapse=""),'</div>',
     block("Local_institutes","Domestic evidence for the 27 health institutions",
        "Direct covers institutional budgets or recipient commitments. Linked covers full projects or schedules. Unavailable matches remain blank. Earlier matches are explicitly dated.",li,q$local,"Local institute series CSV"),
     block("EU27_performers","Domestic government funding, health and equipment",
        paste0("€M. Government funding to the two performer sectors, government share, medical science and instruments use ",b$year[1],
        ". Health appropriations use ",b$budget_year[1],", accounts ",b$accounts_year[1],". The series overlap. A dash means missing."),row,b,"Annual measures CSV"),
     block("EU27_cohesion","Cohesion funding for public research",
        paste0("€M of total eligible costs in ",mlab(k$period[1])," vs ",mlab(k$prior_period[1]),
        ". B indicates older data, R a reporting status check and * an earlier-cycle flag. Declared spending and selected projects are cumulative."),ch,k,"Programme totals CSV"),
     '<div class="actions"><a href="',coh_site,'">DG REGIO</a>',csv_link("EU27_cycles","Cohesion cycles CSV",q$cycles),
     csv_link("EU27_Health_flows","Horizon Health monthly CSV",q$health_monthly),'</div></details>')
}
