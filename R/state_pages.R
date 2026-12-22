# Fixed seven-page EU27 companion. All analysis, dates, exception labels and country rows
# are constructed from the same checked tables used in Excel and the main publication.
eu27_name<-function(ctx)paste0("EU27_Research_Funding_",ctx$end)
eu_chapters<-c("EU27 funding signals","Horizon Health recipients","Domestic programmes",
                "Public funding by performer","Medical research and instruments","Cohesion policy","Domestic institute funding")
eu_n<-function(x,d=1,div=1e6,delta=FALSE){
  z<-x/div
  ifelse(!is.finite(x),"–",ifelse(x==0,"0",ifelse(abs(z)<10^(-d),paste0(ifelse(z<0,"−",""),"<",fmt(10^(-d),d)),
          if(delta)signed(z,d) else fmt(z,d))))
}
eu_pct<-function(x,sign=TRUE)ifelse(is.finite(x),pct(x,1,sign),"–")
eu_b<-function(x,d=2)paste0("€",fmt(x/1e9,d),"B")
eu_m<-function(x,d=1)paste0("€",fmt(x/1e6,d),"M")
eu_dir<-function(x,d=1)if(!is.finite(x))"had no comparable base" else if(abs(x)<.0005)"were flat" else
      paste(if(x>0)"rose" else "fell",pct(abs(x),d,FALSE))
eu_move<-function(x,unit=eu_b)if(abs(x)<.01)"unchanged" else paste(if(x>0)"up" else "down",unit(abs(x)))
eu_sum<-function(z)if(any(is.finite(z)))sum(z,na.rm=TRUE) else NA_real_
eu_heading<-function(ctx,i,title,deck,tag){
  grid.newpage();surface(612,792)
  tx(38,30,coverage_title,11.25)
  tx(574,30,status_text(ctx),9.45,ink,TRUE,"right")
  tx(38,56,title,22.1,red,fit=395)
  tx(574,57,tag,8.45,muted,TRUE,"right",fit=132)
  tx(38,80,deck,9.6,ink,TRUE,fit=536)
  ln(38,91,574,91,"#909DA6",.78)
}
eu_bottom<-function(ctx,i,src){
  ln(38,738,574,738,"#98A8B3",.8)
  tx(38,750,src,8,muted,fit=491,italic=TRUE)
  tx(574,750,paste0(i,"   /   7"),8.5,ink,TRUE,"right")
  tx(38,765,paste0("Data through ",daylabel(ctx$asof),"     /     Nominal amounts. A dash marks an unavailable value or comparison. Changes use full precision."),7.9,muted,fit=536)
  popViewport()
}
eu_legend<-function(x,y,name,col){
  box_at(x,y-3.2,7.7,6.4,col);tx(x+12,y,name,8.5,ink,TRUE)
}
eu_kicker<-function(ctx){
  v<-ctx$states;z<-v$countries;h<-v$health;b<-v$year;co<-tail(v$cycles,2)
  d1<-head(arrange(z,delta),2);d2<-head(arrange(z,desc(delta)),1)
  balance<-if(all(d1$delta<0)&&d2$delta>0)
    paste0(d1$name[1]," and ",d1$name[2]," together lost ",eu_m(-sum(d1$delta)),", while ",d2$name," gained ",eu_m(d2$delta),".")
    else paste(sum(z$delta>0),"countries recorded increases.")
  c(paste0("Horizon Health allocations to EU27 education and research organisations ",eu_dir(h$yoy)," to ",
      eu_m(h$eur_now)," in the year to ",mlab(ctx$eu_end),". ",balance),
    paste0("Domestic governments funded ",eu_b(sum(b$public_both))," of R&D in higher education and government institutions in ",b$year[1],
       ", or ",pct(sum(b$public_both)/sum(b$total_both),1,FALSE)," of their total. This is the latest common funding breakdown for all 27 countries."),
    paste0("Cohesion programmes selected ",eu_b(co$selected[2])," in public research projects by ",mlab(co$period[2]),
       ", ",eu_move(co$delta_selected[2])," since ",mlab(co$period[1]),". Beneficiaries declared ",eu_b(co$declared[2])," in eligible spending."))
}
eu_front<-function(ctx){
  z<-ctx$states
  eu_heading(ctx,1,"EU27 Research Funding","Public research institutes, universities and health funding across all 27 member states","FIGURE 10    /    EUROPE")
  tx(38,107,"OUR TAKE",9.65,ink,TRUE)
  lines<-eu_kicker(ctx)
  for(i in 1:3){
    y<-126+(i-1)*34.7
    dot(43,y,1.6,red)
    para(53,y,lines[i],519,10.22,12.45,n=2)
  }
  # Horizon rolling-year line chart and a fixed two-period table.
  tx(38,235,"A.  Horizon Health allocations by recipient sector",12.35,ink,TRUE)
  tx(574,235,"Rolling 12 months    /    €M",8.9,muted,TRUE,"right")
  ln(38,247,574,247,ink,.87)
  eu_legend(40,262,"Education",navy);eu_legend(116,262,"Research organisations",rust)
  u<-z$health_monthly |>filter(is.finite(both_12m))
  ticks<-pretty(c(0,u$health_hes_12m,u$health_rec_12m)/1e6,n=4)
  ticks<-ticks[ticks>=0]
  xx<-seq(68,370,length.out=nrow(u));yy<-function(y)385-106*y/max(ticks)
  for(i in ticks){
    ln(68,yy(i),370,yy(i),if(i==0)"#87949F" else light,.65)
    tx(60,yy(i),fmt(i),8.2,muted,FALSE,"right")
  }
  for(i in seq(1,nrow(u),6))tx(xx[i],398,short_month(u$month[i]),8.1,muted,align="center")
  for(j in 1:2){
    val<-u[[c("health_hes_12m","health_rec_12m")[j]]]/1e6;col<-c(navy,rust)[j]
    trace_line(xx,yy(val),col,2.1)
    dot(tail(xx,1),yy(tail(val,1)),2.45,col,white,.55)
  }
  zt<-eu_health_rows(list(monthly=z$health_monthly,countries=z$countries,eu=z$health),ctx$eu_end)
  xs<-c(396,485,530,572)
  for(j in 1:4)tx(xs[j],282,c("12 months","Prior","Latest","Y/Y")[j],8,ink,TRUE,if(j==1)"left" else "right")
  ln(396,291,574,291,ink,.77)
  for(i in 1:5){
    yy0<-302+(i-1)*18.2
    if(i==3)box_at(393,yy0-8.6,181,17.25,pale)
    row<-c(c("Education","Research","Total (€M)","Projects","Recipients")[i],
         fmt(zt$prior[i],if(i<=3)1 else 0),fmt(zt$current[i],if(i<=3)1 else 0),pct(zt$yoy[i]))
    for(j in 1:4)tx(xs[j],yy0,row[j],8.6,if(j==4&&zt$yoy[i]<0)rust else ink,
          i==3||j==3,if(j==1)"left" else "right",fit=c(49,37,37,39)[j])
  }
  ln(396,385,574,385,"#87949F",.66)
  tx(38,418,"EC CORDIS. Positive net allocations by signature date. Count each project once and each funded legal participant once per period.",8.6,muted,fit=536)
  tx(38,449,"B.  Research investment under EU cohesion policy",12.35,ink,TRUE)
  tx(574,449,"Cumulative eligible cost    /    €B",8.9,muted,TRUE,"right")
  ln(38,461,574,461,ink,.87)
  eu_legend(40,476,"Selected projects",navy);eu_legend(144,476,"Declared expenditure","#40938C")
  a<-tail(z$cycles,8)
  x<-seq(74,538,length.out=nrow(a))
  lim<-max(a$selected,a$declared)/1e9
  for(i in seq_len(nrow(a))){
    m<-c(a$selected[i],a$declared[i])/1e9
    for(k in 1:2) {
      x0<-x[i]+c(-10.5,10.5)[k];height<-112*m[k]/lim
      box_at(x0-9.3,617-height,18.6,height,c(navy,"#40938C")[k])
      tx(x0,609-height,if(m[k]>0&&m[k]<.01)"<.01" else fmt(m[k],2),8.1,
         c(navy,"#176B66")[k],TRUE,"center",fit=20.7)
    }
    tx(x[i],630,short_month(a$period[i]),8.4,muted,FALSE,"center")
  }
  ln(38,617,574,617,"#87949F",.75)
  para(38,651,"DG REGIO. Public research centres and higher education across all disciplines. Costs include national co-financing. Reporting dates are irregular. Each column shows the cumulative position at that date.",536,8.8,11.3,n=2,color=muted)
  tx(38,692,"COUNTRY TABLES",8.8,ink,TRUE)
  for(i in 1:6){
    tx(c(38,132,223,308,401,487)[i],712,c("2   Horizon Health","3   Programmes","4   Public funds","5   Health & tools","6   Cohesion","7   Institutes")[i],
       9.15,navy,TRUE)
  }
  eu_bottom(ctx,1,"Sources    EC CORDIS    /    Eurostat    /    EC Directorate-General for Regional and Urban Policy (DG REGIO).")
}
# A single coordinate system for every country page. All 27 countries in stable alphabetical order.
eu_table_head<-function(heading,description,fields,ends,left,pivot=NULL){
  tx(38,114,heading,12.8,ink,TRUE,fit=536)
  para(38,136,description,534,10.05,12.4,n=3,color=muted)
  box_at(38,174,536,31,"#263B4B")
  starts<-c(38,head(ends,-1))
  for(j in seq_along(ends)){
    x<-if(j%in%left)starts[j]+4 else ends[j]-4
    if(j%in%pivot)box_at(starts[j],174,ends[j]-starts[j],31,navy)
    s<-strsplit(fields[j],"|",fixed=TRUE)[[1]]
    for(k in seq_along(s))tx(x,189.5+(k-(length(s)+1)/2)*10.3,s[k],8.3,white,TRUE,
       if(j%in%left)"left" else "right",fit=ends[j]-starts[j]-6.2)
  }
}
eu_row_y<-function(i)213.15+15.45*(i-1)+ifelse(i==28,2.6,0)
eu_line<-function(i,values,ends,left,pivot=NULL,colour=NULL,large=NULL,shade=NULL,rule=TRUE){
  starts<-c(38,head(ends,-1));y<-eu_row_y(i);total<-i==28
  if(total)box_at(38,y-9,536,18,pale) else if(i%%2==0)box_at(38,y-7.72,536,15.44,"#F3F6F8")
  if(!is.null(shade))shade(y)
  for(j in seq_along(ends)){
    col<-if(j%in%pivot)navy else ink
    if(j%in%colour)col<-if(grepl("^[−-]",values[j]))rust else if(grepl("^\\+",values[j]))"#146961" else muted
    if(!length(values[j])||is.na(values[j])||values[j]=="–"){values[j]<-"–";col<-soft}
    x<-if(j%in%left)starts[j]+4 else ends[j]-4
    tx(x,y,values[j],if(j%in%large)9 else 8.98,col,total||j%in%c(pivot,large),
       if(j%in%left)"left" else "right",fit=ends[j]-starts[j]-7.4)
  }
  if(i==27&&rule)ln(38,y+8,574,y+8,"#7B8F9D",.85)
}
eu_notes<-function(head,copy1,copy2){
  tx(38,658,head,9.2,ink,TRUE)
  para(38,676,copy1,535,9.08,11.1,n=2,color=muted)
  para(38,705,copy2,535,9.08,11.1,n=2,color=muted)
}

eu_health_page<-function(ctx){
  s<-ctx$states;g<-s$countries;w<-s$examples[match(g$country,s$examples$country),];h<-s$health
  eu_heading(ctx,2,"Horizon Health recipients",paste0("12 months to ",mlab(ctx$eu_end,TRUE),"    /    Comparison with the 12 months to ",mlab(shift(ctx$eu_end,-12),TRUE),"    /    €M"),"EU27    /    ALLOCATIONS")
  ends<-c(111,154,198,244,291,332,494,534,574);left<-c(1,7)
  eu_table_head(paste0("Funding rose in ",sum(g$delta>0)," countries. ",fmt(sum(g$orgs_now))," organisations received an allocation."),
      "The first five columns after country cover all education and research organisations. The last three follow a fixed health institution in each country. The amount for each institution is already in the country total.",
      c("Country","Funded|entities","Prior|total","Latest|total","Change|€M","Change|Y/Y","Health institution|Fixed example","Prior|€M","Latest|€M"),
      ends,left,c(4,9))
  t<-bind_rows(g,tibble(name="EU27",orgs_now=sum(g$orgs_now),eur_prior=h$eur_prior,eur_now=h$eur_now,delta=h$delta,yoy=h$yoy))
  w<-bind_rows(w,tibble(institution=paste(sum(is.finite(w$eur_now)),"examples"),eur_now=eu_sum(w$eur_now),eur_prior=eu_sum(w$eur_prior)))
  for(i in 1:28)eu_line(i,c(t$name[i],fmt(t$orgs_now[i]),eu_n(t$eur_prior[i],2),eu_n(t$eur_now[i],2),
       eu_n(t$delta[i],2,delta=TRUE),eu_pct(t$yoy[i]),w$institution[i],eu_n(w$eur_prior[i],2),eu_n(w$eur_now[i],2)),
       ends,left,pivot=c(4,9),colour=c(5,6),large=1)
  sam<-sum(w$eur_now[1:27]>0,na.rm=TRUE)
  eu_notes("WHAT AN INSTITUTIONAL ZERO MEANS",
    paste0(sam," of the 27 examples received a positive allocation in this period. A zero means no new positive Horizon Health signature for that legal ID. Institutions can still draw on earlier grants and other programmes."),
    "Horizon Europe Health uses HORIZON.2.1 and its child codes. A participant’s country is its registered location. The workbook includes every eligible recipient and project, plus the 27 fixed legal identifiers.")
  eu_bottom(ctx,2,"Source    EC CORDIS    /    Horizon Europe, education and research organisations    /    Participant net contributions.")
}
eu_local_page<-function(ctx){
  x<-ctx$states$agencies
  eu_heading(ctx,3,"Domestic funding programmes","One recurring series for every member state    /    Local currency, millions    /    Select a programme to open its source","EU27    /    LOCAL SOURCES")
  ends<-c(104,228,302,361,397,457,519,574);left<-c(1,2,3)
  eu_table_head(paste0(sum(is.finite(x$value))," national observations, ",sum(is.finite(x$yoy))," with a year-earlier comparison"),
     "Each row follows a specific agency, programme or budget line. Compare across time within a row. The programmes differ in size, scope and reporting basis, so the amounts cannot be ranked or added across countries.",
     c("Country","Programme or measure","Funding basis","Latest|period","Unit","Year|earlier","Latest","Change|Y/Y"),
     ends,left,c(2,7))
  for(i in 1:27){
    p<-x$period[i]
    when<-if(!is.na(p)&&x$frequency[i]=="Rolling year")paste0("12m ",short_month(p)) else if(!is.na(p)&&x$frequency[i]=="Quarterly")paste0(substr(p,5,6)," ’",substr(p,3,4)) else p
    eu_line(i,c(x$name[i],x$label[i],x$basis[i],when,x$currency[i],eu_n(x$prior[i],2),eu_n(x$value[i],2),eu_pct(x$yoy[i])),
       ends,left,pivot=c(2,7),colour=8,large=1)
  }
  tx(38,632,"12m = year to the month shown. Lithuania compares the same year-to-date period. Sweden reports scheduled funding.",8.75,navy,TRUE,fit=535)
  eu_notes("COMPARABILITY AND TIMING",
    "Cyprus uses a partial OpenAIRE index with starts in all four quarters. Slovakia uses the latest populated call. The Netherlands counts disclosed amounts only. Poland excludes conflicting project references.",
    "Greece shows one preliminary component. Its published totals disagree. Ireland has a partial inaugural year. Romania shows a call ceiling. Programme definitions, additional releases and exclusions are in the workbook.")
  eu_bottom(ctx,3,"Sources    National agencies and statistical offices    /    OpenAIRE for Cyprus    /    Source links on each programme name.")
}
eu_public_page<-function(ctx){
  x<-ctx$states$year;yrs<-x[1,]
  eu_heading(ctx,4,"Domestic government funding","R&D by sector of performance    /    All disciplines    /    Annual expenditure in €M","EU27    /    FUNDING MIX")
  ends<-c(111,162,214,266,359,412,469,523,574);left<-1
  share<-sum(x$public_both)/sum(x$total_both)
  eu_table_head(paste0("Governments funded ",pct(share,1,FALSE)," of university and government R&D in ",yrs$year),
    paste0("The first four measures use the latest common year for the funding mix. All sources includes business, international and other funds. The last two columns show separate health R&D definitions across all sectors."),
    c("Country",paste0("Education|",yrs$year),paste0("Govt orgs|",yrs$year),"Public|funds",
      "Government share|of R&D",paste0("All sources|",yrs$year),paste0("All sources|",yrs$total_year),
      paste0("Health|budget ",yrs$budget_year),paste0("Health|spend ",yrs$accounts_year)),
    ends,left,c(4,5))
  vars<-c("public_hes","public_gov","public_both","total_both","recent_total","budget_recent","accounts_recent")
  t<-bind_rows(x,x |>summarise(name="Sum shown",across(all_of(vars),eu_sum),public_share=share))
  for(i in 1:28){
    r<-t[i,]
    eu_line(i,c(r$name,eu_n(r$public_hes),eu_n(r$public_gov),eu_n(r$public_both),eu_pct(r$public_share,FALSE),
         eu_n(r$total_both),eu_n(r$recent_total),eu_n(r$budget_recent),eu_n(r$accounts_recent)),
         ends,left,pivot=4,large=1,shade=function(y){
           box_at(271,y-2.3,48,4.6,"#DDE6EB");box_at(271,y-2.3,r$public_share*48,4.6,navy)
         })
  }
  eu_notes("FUNDING SOURCE, PERFORMER AND HEALTH OBJECTIVE",
    paste0("The first two columns cover higher education and government institutions. Together they spent ",eu_b(sum(x$recent_total))," in ",yrs$total_year," from all sources. The share uses government funding divided by all sources in ",yrs$year,"."),
    paste0("Health budget uses NABS 07 appropriations. Health spend uses COFOG 07.5 government accounts, reported by ",sum(is.finite(x$accounts_recent))," countries. The two classifications differ. Neither amount can be added to the performer totals."))
  eu_bottom(ctx,4,"Source    Eurostat    /    rd_e_gerdfund    /    gba_nabsfin07    /    gov_10a_exp    /    Sums of reported national values.")
}
eu_cost_page<-function(ctx){
  x<-ctx$states$year;yr<-x$year[1]
  eu_heading(ctx,5,"Medical research and equipment",paste0(yr,"    /    Higher education and government performers    /    All funding sources    /    €M"),"EU27    /    R&D COSTS")
  ends<-c(113,166,219,272,334,385,441,491,533,574);left<-1
  vars<-c("medical_hes","medical_gov","medical_both","natural_both","hospitals","capital_both","equipment_hes","equipment_gov","equipment_both")
  eu_table_head(paste0(sum(is.finite(x$medical_both))," countries report both medical series. ",sum(is.finite(x$equipment_both))," report both equipment series."),
     "Medical and natural sciences identify research fields. Hospitals identify an institution type. Capital and equipment cover all disciplines. Those views overlap, and a combined value requires both performers to report.",
     c("Country","Medical|education","Medical|govt","Medical|both","Natural sci.|both","University|hospitals","Capital|both","Equipment|education","Equip.|govt","Equip.|both"),
     ends,left,c(4,10))
  t<-bind_rows(x,x |>summarise(name="Sum shown",across(all_of(vars),eu_sum)))
  for(i in 1:28)eu_line(i,c(t$name[i],eu_n(as.numeric(unlist(t[i,vars],use.names=FALSE)),1)),
       ends,left,pivot=c(4,10),large=1)
  tx(42,648,"Reporters",8.1,muted,TRUE)
  for(i in seq_along(vars))tx(ends[i+1]-4,648,fmt(sum(is.finite(x[[vars[i]]]))),8.2,muted,TRUE,"right")
  tx(38,670,"READING THE EQUIPMENT SERIES",9.1,ink,TRUE)
  para(38,687,paste0("The ",sum(is.finite(x$equipment_both))," reporting pairs spent ",eu_b(eu_sum(x$equipment_both))," on instruments and equipment. This is a partial sample. The data include fields outside life sciences and give no supplier breakdown."),535,9.05,11.1,n=2,color=muted)
  para(38,715,"Column sums use available observations. A missing sector stays blank in the combined column. Source flags and more recent partial releases remain in the workbook.",535,9.05,11.1,n=2,color=muted)
  eu_bottom(ctx,5,"Source    Eurostat    /    rd_e_gerdsc    /    rd_e_gerdins    /    rd_e_gerdcost    /    Expenditure in current euros.")
}
eu_co_page<-function(ctx){
  z<-ctx$states;x<-z$co;u<-tail(z$cycles,1)
  eu_heading(ctx,6,"Cohesion funding for research",paste0("2021–27 programmes    /    ",mlab(x$period[1],TRUE)," compared with ",mlab(x$prior_period[1],TRUE),"    /    Cumulative eligible costs in €M"),"EU27    /    PROJECTS")
  ends<-c(113,167,224,277,337,390,442,542,574);left<-1
  eu_table_head(paste0(eu_b(u$declared)," declared on ",eu_b(u$selected)," of selected research projects"),
     paste0("The ",u$programmes," programmes include EU and national financing for public research centres and higher education. Fixed assets include research infrastructure. The change in selections also reflects programme revisions."),
     c("Country","Planned","Selected","Change|selected","Of which|fixed assets","Declared","Change|declared","Declared as %|of selected cost","Flag"),
     ends,left,c(3,6))
  t<-bind_rows(x,mutate(u,name="EU27",flag=""))
  for(i in 1:28){
    r<-t[i,]
    eu_line(i,c(r$name,eu_n(r$plan),eu_n(r$selected),eu_n(r$delta_selected,1,delta=TRUE),eu_n(r$fixed_selected),
         eu_n(r$declared),eu_n(r$delta_declared,1,delta=TRUE),eu_pct(r$declared_share,FALSE),r$flag),
         ends,left,pivot=c(3,6),colour=c(4,7),large=1,shade=function(y) {
           if(is.finite(r$declared_share)){
            box_at(447,y-2.3,52,4.6,"#DDE6EB");box_at(447,y-2.3,52*pmin(1,r$declared_share),4.6,"#347E79")
           }
         })
  }
  eu_notes("REPORTING AND SCOPE",
      paste0("B marks an older reference period, R marks a status other than Sent and * marks a prior-cycle flag. The latest cycle has ",u$older," older rows and ",u$under_review," with another status. Selections can exceed current plans."),
      "ERDF and JTF intervention fields 004, 008 and 012 cover fixed assets, intangible assets and research activities. Declared expenditure is a reporting milestone. It does not establish cash paid to a laboratory or vendor.")
  eu_bottom(ctx,6,"Source    European Commission, DG REGIO    /    Cohesion Open Data    /    3git-md5z    /    Latest complete 27-country cycle.")
}
state_pages<-function(ctx,path){
  lk<-function(i,rect,to)list(page=i,rect=rect,to=to)
  links<-c(map(1:6,function(i)lk(1,c(c(38,132,223,308,401,487)[i],700,c(130,221,306,399,485,574)[i],725),i+1)),
      map(2:7,~lk(.x,c(425,43,574,69),1)),
      map(1:27,function(i)lk(3,c(104,eu_row_y(i)-7.65,228,eu_row_y(i)+7.65),ctx$states$agencies$url[i])),
      list(lk(1,c(38,223,574,247),access_urls[6]),lk(1,c(38,438,574,460),coh_site),
         lk(2,c(38,740,540,761),access_urls[6]),lk(4,c(38,740,220,761),stat_link("rd_e_gerdfund")),
         lk(4,c(221,740,304,761),gb_site),lk(4,c(305,740,510,761),stat_link("gov_10a_exp")),
         lk(5,c(38,740,175,761),stat_link("rd_e_gerdsc")),lk(5,c(176,740,260,761),stat_link("rd_e_gerdins")),
         lk(5,c(261,740,535,761),stat_link("rd_e_gerdcost")),lk(6,c(38,740,535,761),coh_site)))
  matched<-eu_local_groups(ctx)
  for(i in 1:2)for(j in seq_len(nrow(matched[[i]]))){
    y<-eu_loc_y(i,j)
    links[[length(links)+1]]<-lk(7,c(67,y-8,240,y+7),matched[[i]]$url[j])
  }
  grDevices::cairo_pdf(path,width=8.5,height=11,family=sans,bg=white)
  tryCatch({eu_front(ctx);eu_health_page(ctx);eu_local_page(ctx);eu_public_page(ctx);eu_cost_page(ctx);eu_co_page(ctx);eu_institute_page(ctx)},finally=dev.off())
  pdf_links(path,links,paste0("EU27 Research Funding - ",ctx$end),eu_chapters)
  invisible(path)
}

eu_local_groups<-function(ctx){
  x<-ctx$states$local
  list(filter(x,attribution=="Direct"),filter(x,attribution=="Linked"))
}
eu_loc_y<-function(i,j) c(201,444)[i]+(j-1)*29.55
eu_institute_page<-function(ctx){
  x<-ctx$states$local;g<-eu_local_groups(ctx)
  eu_heading(ctx,7,"Domestic institute funding","The same fixed institutions as page 2    /    Millions of local currency    /    Select an institution to open the source","EU27    /    INSTITUTIONS")
  tx(38,113,paste0(sum(is.finite(x$value))," of the 27 institutions have a verified domestic figure"),12.45,ink,TRUE)
  para(38,132,"A national programme can identify a direct budget line, an award recipient or a project lead. The two tables distinguish the amount attributed to a named body from the full value of associated projects.",535,9.8,11.7,n=2,color=muted)
  ends<-c(67,240,336,390,429,479,528,574);beg<-c(38,head(ends,-1))
  desc<-c("Budget lines and recipient commitments","Projects associated with the institution")
  fields<-c("Code","Institution","Measure","Period","Unit","Prior","Latest","Y/Y")
  for(i in 1:2){
    a<-g[[i]];y<-eu_loc_y(i,1)
    tx(38,y-39,desc[i],10.65,ink,TRUE)
    tx(574,y-39,if(i==1)"National programme or appropriation" else "Project value can cover other recipients",8.45,muted,TRUE,"right")
    box_at(38,y-29,536,18.2,"#263B4B")
    for(j in 1:8)tx(if(j<=3)beg[j]+4 else ends[j]-4,y-20,fields[j],8.5,white,TRUE,if(j<=3)"left" else "right",fit=ends[j]-beg[j]-7.5)
    for(j in seq_len(nrow(a))){
      r<-a[j,];yy<-eu_loc_y(i,j)
      if(j%%2==0)box_at(38,yy-9.9,536,29.6,"#F3F6F8")
      per<-if(is.na(r$period))"–" else if(nchar(r$period)==7)paste0("12m ",short_month(r$period)) else r$period
      ss<-c(r$country,r$institution,r$instrument,paste0(per,if(r$older)"*" else ""),coalesce(r$currency,"–"),eu_n(r$prev,2),eu_n(r$value,2),eu_pct(r$yoy))
      for(k in 1:8)tx(if(k<=3)beg[k]+4 else ends[k]-4,yy,ss[k],9.1,
          if(k%in%c(2,7))navy else if(k==8&&startsWith(ss[k],"-"))rust else ink,
          k%in%c(1,2,7),if(k<=3)"left" else "right",fit=ends[k]-beg[k]-7.2)
      note<-if(r$country=="DE")paste0(r$basis,". ",r$notes) else if(r$country%in%c("FR","CZ","SI","SE"))r$notes else paste0(coalesce(r$basis,"No record"),". ",r$notes)
      tx(71,yy+11.15,note,8.25,muted,fit=498)
    }
    ln(38,eu_loc_y(i,nrow(a))+19.7,574,eu_loc_y(i,nrow(a))+19.7,"#9FAEB8",.72)
  }
  eu_notes("COVERAGE LIMITS",
     "An asterisk marks an institution whose most recent match predates the national comparison period. Prior uses the same measure one year earlier. A dash indicates an unavailable comparison. No missing grant has been assigned zero.",
     "The Local institutes sheet lists all 27 institutions and the basis of each match. An unmatched institution can receive other public funds. Do not combine these values with Horizon Health, the country series or one another.")
  eu_bottom(ctx,7,"Sources    National budgets, grant registries and agency accounts    /    The funder and exact match keys are in the workbook.")
}

