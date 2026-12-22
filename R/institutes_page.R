# Fixed supporting pages for Figure 10. Every value and statement is regenerated.
millions<-function(x,k=1)fmt(x/1e6,k)
health_source_line<-function(h) {
  a<-h$grants[1,];i<-h$grants[4,]
  paste0("German grants ",pct(a$ex_largest_yoy)," excluding each year’s largest award. ",
      fmt(i$units)," Inserm-linked labs won ANR funding, versus ",fmt(i$units_prior)," a year earlier.")
}
health_head<-function(ctx,title,sub,tag) {
  grid.newpage();surface(612,792)
  tx(38,32,coverage_title,11.7);tx(574,32,status_text(ctx),9.7,ink,TRUE,"right")
  tx(38,57,title,22.7,red,fit=395)
  tx(574,59,tag,8.8,muted,TRUE,"right",fit=150)
  tx(38,80,sub,9.45,ink,TRUE,fit=365)
  tx(574,80,paste0("12 months to ",mlab(ctx$eu_end)),9.2,navy,TRUE,"right")
  ln(38,92,574,92,"#909CA4",.8)
}
health_tail<-function(ctx,i,src) {
  ln(38,741,574,741,"#96A5B0",.75)
  tx(38,752,src,7.95,muted,italic=TRUE,fit=490)
  tx(574,752,paste0(i,"   /   2"),8.35,ink,TRUE,"right")
  tx(38,765,paste0("Prepared ",daylabel(ctx$asof),"     /     All amounts are nominal. Changes use unrounded values. A missing comparison is marked n.m."),7.9,muted,fit=536)
  popViewport()
}
health_trail<-function(x,v,y,width,col) {
  bounds<-range(v)
  yy<-if(diff(bounds)<1e-6)rep(y,length(v)) else y+7-14*(v-min(v))/diff(bounds)
  xx<-seq(x,x+width,length.out=length(v))
  ln(x,yy[1],x+width,yy[1],"#B5C2CA",.78,2)
  trace_line(xx,yy,col,1.48)
  dot(tail(xx,1),tail(yy,1),1.95,col,white,.45)
}
health_page_one<-function(ctx) {
  h<-ctx$health;cut<-ctx$eu_end;a<-h$grants;v<-h$de;f<-h$fr;g<-a[1,]
  d<-v[1,];current<-d$year;old<-d$prior_year
  status<-if(d$basis=="SOLL")"plan" else "actual"
  health_head(ctx,"Health Institute Funding","GERMANY AND FRANCE    /    DOMESTIC GRANTS AND INSTITUTE BUDGETS","FIGURE 10    /    DETAIL")
  tx(38,107,health_source_line(h),9.35,ink,TRUE,fit=536)
  tx(38,128,"DOMESTIC RESEARCH GRANTS",10,ink,TRUE)
  tx(574,128,paste0("Projects starting in ",period(cut,12)," vs. ",period(shift(cut,-12),12)),8.6,muted,FALSE,"right")
  box_at(38,138,536,17,ink)
  tx(44,146.5,"Recipient group",8.1,white,TRUE)
  tx(216,146.5,"24-month trend",8.05,white,TRUE,"center")
  xp<-c(310,360,403,465,521,569)
  tx(xp,146.5,c("Prior €M","Latest €M","Y/Y","Prior no.","Latest no.","Median¹"),8.15,white,TRUE,"right")
  labels<-c("DE    Federal health projects","Five health centres","FR    ANR lab panel","Inserm-linked labs")
  for(i in 1:4){
    z<-a[i,];yy<-155+26*(i-1);y<-yy+13;major<-i%in%c(1,3)
    if(major)box_at(38,yy,536,26,"#EAF1F5")
    tx(if(major)44 else 68,y,labels[i],8.9,if(major)ink else muted,major,fit=if(major)123 else 101)
    if(!major){ln(54,y-6,54,y,"#8095A4",1);ln(54,y,62,y,"#8095A4",1)}
    trail<-h$monthly |>filter(id==z$id) |>arrange(month) |>tail(24)
    health_trail(177,trail$eur_12m,y,78,if(major)navy else "#39718F")
    vals<-c(millions(z$eur_prior),millions(z$eur),pct(z$yoy),fmt(z$records_prior),fmt(z$records),paste0("€",fmt(z$median_eur/1e3),"k"))
    for(k in 1:6)tx(xp[k],y,vals[k],9.05,if(k==2)navy else if(k%in%c(1,4))muted else ink,
        k==2||major&&k%in%c(3,5),"right",fit=43)
  }
  ln(38,259,574,259,"#9DAAB2",.75)
  tx(38,271,paste0("The largest German award was €",millions(g$top_eur),"M to ",if(g$top_unit==de_entities$recipient[7])"Charité" else clip_copy(g$top_unit,52),
       " (",pct(g$top_share,1,FALSE)," of the total). The five centres received ",fmt(a$records[2])," awards, versus ",fmt(a$records_prior[2])," a year earlier."),8.85,ink,TRUE,fit=536)
  tx(38,285,"¹ Median commitment per record. Counts cover federal project IDs in Germany and ANR partner awards in France. Indented rows are subsets.",8.28,muted,fit=536)
  tx(38,297,"Lines show trailing 12-month euros on separate scales. Federal records appear at least 60 days after approval. Both sources can revise recent data.",8.28,muted,fit=536)
  tx(38,309,"France covers all fields at 1,453 biology, medicine and health units, 423 linked to Inserm. Joint labs can have several supervisors.",8.28,muted,fit=536)
  tx(38,333,"GERMANY    /    INSTITUTIONAL FUNDING",10,ink,TRUE)
  tx(574,333,"Joint federal and state support, € millions",8.7,muted,FALSE,"right")
  box_at(38,344,536,16,ink)
  tx(44,352,"Six health institutes",8.3,white,TRUE)
  tx(187,352,"Research focus",8.2,white,TRUE)
  tx(396,352,paste0("Annual ",status,"s"),8.3,white,TRUE,"center")
  tx(525,352,"Project starts²",8.1,white,TRUE,"center")
  box_at(38,360,536,15,"#DFE9EF")
  tx(44,367.5,"Institution",8.05,ink,TRUE);tx(187,367.5,"Field",8.05,ink,TRUE)
  xp<-c(337,384,428,472,523,569)
  tx(xp,367.5,c(as.character(old),as.character(current),"Δ €M","Y/Y","Prior €M","Latest €M"),8.0,ink,TRUE,"right")
  for(i in 1:7) {
    z<-v[c(2:7,1)[i],];yy<-375+17.5*(i-1);y<-yy+8.75;sumrow<-i==7
    j<-match(z$id,a$id)
    if(sumrow||i%%2==0)box_at(38,yy,536,17.5,if(sumrow)"#DFE9EF" else lt)
    tx(44,y,z$label,8.85,ink,sumrow,fit=138)
    tx(187,y,if(sumrow)"Selected panel" else z$focus,8.45,if(sumrow)ink else muted,sumrow,fit=101)
    vals<-c(millions(z$prior),millions(z$total),signed(z$change_eur/1e6),pct(z$yoy),
      if(is.na(j))c("–","–") else c(millions(a$eur_prior[j],2),millions(a$eur[j],2)))
    for(k in 1:6)tx(xp[k],y,vals[k],8.7,if(k%in%c(2,6))navy else if(!sumrow&&k%in%c(1,5))muted else ink,
       sumrow||k==2,"right",fit=40)
  }
  for(x in c(292,477.5))ln(x,344,x,497.5,"#BFCED8",.62)
  ln(38,497.5,574,497.5,"#9DAAB2",.75)
  lead<-v[2:7,] |>arrange(desc(change_eur),id) |>slice_head(n=2)
  driver<-if(d$change_eur>0 && all(v$change_eur[2:7]>=0))paste0(lead$label[1]," and ",lead$label[2]," accounted for ",
       pct(sum(lead$change_eur)/d$change_eur,1,FALSE)," of the €",millions(d$change_eur),"M increase across the six institutes.") else
       paste0("Funding rose at ",sum(v$change_eur[2:7]>0)," of the six institutes. The combined change was €",signed(d$change_eur/1e6),"M (",pct(d$yoy),").")
  tx(38,511,driver,8.8,ink,TRUE,fit=536)
  tx(38,525,paste0("² Direct federal health projects, ",period(cut,12)," vs. the preceding year. No separate project match for the Berlin Institute of Health. Charité is excluded from the five."),8.18,muted,fit=536)
  tx(38,537,"A zero means no matching starts in the catalogue. The annual columns cover institutional support, including special financing.",8.18,muted,fit=536)
  tx(38,562,"FRANCE    /    GOVERNMENT FUNDING",10,ink,TRUE)
  tx(574,562,"State payment appropriations, € millions",8.65,muted,FALSE,"right")
  box_at(38,573,536,18,ink)
  tx(44,582,"Institute and funding line",8.2,white,TRUE)
  tx(255,582,"Programme",8.2,white,TRUE)
  xf<-c(399,473,526,569)
  tx(xf,582,c(paste(f$lfi_year[1],"law"),paste(f$plf_year[1],"bill"),"Δ €M","Change"),8.2,white,TRUE,"right")
  labs<-c("Inserm  ·  Operating subsidy","National Cancer Institute  ·  Selected lines","Operating subsidy","Research transfer")
  for(i in 1:4){
    z<-f[i,];yy<-591+(i-1)*17;y<-yy+8.5;tot<-i<=2
    if(tot||i==4)box_at(38,yy,536,17,if(tot)"#EAF1F5" else lt)
    tx(if(tot)44 else 61,y,labs[i],8.7,ink,tot,fit=202)
    tx(255,y,z$programme,8.6,muted)
    val<-c(millions(z$lfi_eur),millions(z$plf_eur),signed(z$delta_eur/1e6),pct(z$change_ratio))
    for(j in seq_along(val))tx(xf[j],y,val[j],8.8,if(j==2)navy else ink,tot,"right",fit=if(j==4)40 else 53)
  }
  ln(38,659,574,659,"#9DAAB2",.75)
  tx(38,673,paste0("Inserm’s ",f$lfi_year[1]," initial budget provides €",millions(h$invest$investment_eur[1]),"M for investment. That line includes capital spending beyond lab instruments."),8.82,ink,TRUE,fit=536)
  tx(38,687,paste0("The ",f$plf_year[1]," column shows the original budget proposal. The ",f$lfi_year[1]," column is the initial finance law. Neither shows actual cash received."),8.35,muted,fit=536)
  tx(38,699,"The lab panel measures awards to research units. A link to Inserm does not establish how much the institute itself received.",8.35,muted,fit=536)
  ln(38,712,574,712,light,.73)
  tx(38,725,"Keep grants, institutional budgets and investment plans separate. The figures can overlap and cover different periods.",8.8,ink,TRUE,fit=536)
  health_tail(ctx,1,"Sources    BMFTR 1.2.2 and Förderkatalog    /    French Budget Directorate, ANR DGDS and RNSR    /    Click section titles for source data.")
}

health_page_two<-function(ctx) {
  h<-ctx$health;a<-h$named;b<-h$eu;cut<-ctx$eu_end
  health_head(ctx,"European Health Research","INSTITUTE AWARDS AND NATIONAL R&D BUDGETS    /    € MILLIONS","FIGURE 10    /    PEERS")
  direction<-if(!is.finite(b$yoy[1]))"had no prior base" else if(abs(b$yoy[1])<.0005)"were flat" else
      paste(if(b$yoy[1]>0)"rose" else "fell",pct(abs(b$yoy[1]),1,FALSE))
  tx(38,107,paste0("Horizon Europe allocations rose at ",sum(a$delta_eur>0)," of ",nrow(a)," institutes. EU health R&D budgets ",direction," in ",b$year[1],"."),9.45,ink,TRUE,fit=536)
  tx(38,129,"HORIZON EUROPE    /    FUNDING BY INSTITUTE",10,ink,TRUE)
  tx(574,129,paste0(period(cut,12)," vs. ",period(shift(cut,-12),12)),8.7,muted,FALSE,"right")
  box_at(38,139,536,17,ink)
  tx(43,147.5,"Code",7.95,white,TRUE);tx(71,147.5,"Legal participant",8.1,white,TRUE)
  corners<-c(229,272,311,422,471,518,569)
  tx(corners,147.5,c("Prior","Latest","Y/Y","Δ €M","Projects¹","Health²","Top share"),8,white,TRUE,"right")
  tx(348,147.5,"Change",8,white,TRUE,"center")
  scale<-max(1,max(abs(a$delta_eur)))/28
  for(j in seq_len(nrow(a))){
    z<-a[j,];yy<-156+15.1*(j-1);y<-yy+7.55
    if(j%%2==0)box_at(38,yy,536,15.1,lt)
    tx(44,y,z$country,8.25,muted,TRUE);tx(71,y,z$institution,8.6,ink,fit=117)
    val<-c(millions(z$eur_prior,2),millions(z$eur,2),pct(z$yoy),signed(z$delta_eur/1e6,2),fmt(z$grants),
        millions(z$health_eur,2),pct(z$largest_share,1,FALSE))
    for(k in 1:7)tx(corners[k],y,val[k],8.55,if(k==2)navy else if(k%in%c(1,6,7))muted else ink,k==2,"right",
          fit=c(37,39,36,40,40,40,44)[k])
    delta<-z$delta_eur/scale
    box_at(348+min(delta,0),y-3.2,abs(delta),6.4,if(delta<0)"#B85444" else navy)
  }
  ln(348,156,348,397.6,"#96A8B3",.66);ln(38,397.6,574,397.6,"#95A1AB",.72)
  tx(38,411,"¹ Distinct projects signed during the latest 12 months.  ² The Health cluster is a subset. Top share is the largest participant allocation as a share of the latest value.",8.17,muted,fit=536)
  tx(38,423,"Each line uses one legal participant ID across all disciplines. Domestic sources below cover a different population. The figures do not capture total institute income.",8.17,muted,fit=536)
  tx(38,446,"GOVERNMENT R&D BUDGETS FOR HEALTH",10,ink,TRUE)
  tx(574,446,paste0("Eurostat    /    ",b$year[1]," vs. ",b$year[1]-1L),8.65,muted,FALSE,"right")
  for(k in 0:1){
    x<-38+k*273;z<-b[seq_len(14)+k*14,]
    box_at(x,457,263,16,ink)
    tx(x+5,465,"Country",8.05,white,TRUE)
    xn<-x+c(113,170,212,258)
    tx(xn,465,c(as.character(b$year[1]-1),as.character(b$year[1]),"Y/Y","% R&D"),8,white,TRUE,"right")
    for(j in 1:14) {
      q<-z[j,];yy<-473+(j-1)*15.1;y<-yy+7.55;tot<-q$name=="EU27"
      if(tot||j%%2==0)box_at(x,yy,263,15.1,if(tot)"#DFE9EF" else lt)
      tx(x+5,y,q$name,8.45,ink,tot,fit=61)
      vals<-c(millions(q$prior_eur),paste0(millions(q$eur),q$flag),pct(q$yoy),pct(q$health_share,1,FALSE))
      for(i in 1:4)tx(xn[i],y,vals[i],8.45,if(tot)ink else if(i==2)navy else if(i==3)ink else muted,
                tot||i==2,"right",fit=c(44,53,39,40)[i])
    }
    ln(x,684.4,x+263,684.4,"#95A1AB",.75)
  }
  tx(38,697,"Health covers government R&D allocations classified under the health objective (NABS 07), across all sectors. % R&D is health’s share of each total R&D budget.",8.25,muted,fit=536)
  tx(38,710,"Medical research funded through general university and other general knowledge budgets is outside this measure. Those series are separate in Excel.",8.25,muted,fit=536)
  tx(38,725,"p = provisional    /    e = estimated    /    b = break in series    /    d = different definition    /    EU27 uses Eurostat’s aggregate.",8.2,ink,TRUE,fit=536)
  health_tail(ctx,2,paste0("Sources    EC CORDIS, Horizon Europe by signature date    /    Eurostat GBARD    /    Common annual comparison for all 27 member states."))
}
institutes_page<-function(ctx,path) {
  h<-ctx$health
  links<-list(list(page=1,rect=c(38,118,574,139),to=foe_site),
      list(page=1,rect=c(38,206,572,259),to=anr_site),
      list(page=1,rect=c(38,262,574,279),to=h$grants$top_url[1]),
      list(page=1,rect=c(38,302,574,315),to="https://data.enseignementsup-recherche.gouv.fr/explore/dataset/fr-esr-structures-recherche-publiques-actives/information/"),
      list(page=1,rect=c(38,322,574,343),to=de_site),
      list(page=1,rect=c(38,552,574,573),to=h$fr_site$url),
      list(page=2,rect=c(38,119,574,138),to=access_urls[6]),list(page=2,rect=c(38,436,574,457),to=gb_site))
  grDevices::cairo_pdf(path,width=8.5,height=11,family=sans,bg=white)
  tryCatch({health_page_one(ctx);health_page_two(ctx)},finally=dev.off())
  pdf_links(path,links,paste0("Health institute funding - ",ctx$end),c("Germany and France","Institutes and EU27 health budgets"))
  invisible(path)
}
