# One automatically generated back-up page. No discretionary country selections or extra copy.
europe_page<-function(ctx,path) {
  e<-ctx$europe;m<-ctx$eu_end;b<-e$british
  g<-herd_info(e$countries);a<-e$countries |>arrange(desc(herd_eur),country)
  a<-bind_rows(a,tibble(name="EU27",country="EU",hes_eur_prior=sum(a$hes_eur_prior),hes_eur=sum(a$hes_eur),
    hes_yoy=ratio(hes_eur,hes_eur_prior),share=1,herd_share=1,delta_eur=hes_eur-hes_eur_prior,
    health_eur=sum(a$health_eur),health_yoy=ratio(health_eur,sum(a$health_eur_prior)),
    rec_eur=sum(a$rec_eur),rec_yoy=ratio(rec_eur,sum(a$rec_eur_prior))))
  mill<-function(x)fmt(x/1e6,1)
  wt<-function(x)if(x>0&&x<.0005)"<0.1%" else pct(x,1,FALSE)
  linklist<-list(list(page=1,rect=c(38,112,400,126),to=access_urls[6]),list(page=1,rect=c(38,520,574,531),to=access_urls[8]),
            list(page=1,rect=c(38,571,426,588),to=access_urls[7]))
  grDevices::cairo_pdf(path,width=8.5,height=11,family=sans,bg=white)
  tryCatch({
    grid.newpage();surface(612,792)
    tx(38,32,coverage_title,11.7,ink);tx(574,32,status_text(ctx),9.7,ink,TRUE,"right")
    tx(38,56,"European Academic Funding",22.5,red)
    tx(574,59,"FIGURE 10    /    COUNTRY DETAIL",8.8,muted,TRUE,"right")
    tx(38,80,paste0("12 months to ",mlab(m),"    /    Prior year to ",mlab(shift(m,-12))),9.55,ink,TRUE)
    tx(574,80,paste(sum(a$delta_eur[1:27]>0),"of 27 countries gained HES funding"),9.2,navy,TRUE,"right")
    ln(38,92,574,92,"#909CA4",.8)
    tx(38,103,paste0("The five largest higher education R&D markets account for ",pct(sum(head(a$herd_share,5)),1,FALSE),
        " of spending and ",pct(sum(head(a$share,5)),1,FALSE)," of Horizon education allocations."),9.2,ink,TRUE,fit=536)
    tx(38,119,"HORIZON EUROPE ALLOCATIONS BY RECIPIENT COUNTRY",9.6,ink,TRUE)
    tx(574,119,"€ millions unless indicated",8.7,muted,FALSE,"right")
    box_at(38,128,536,16,ink)
    tx(44,136,"EU27",8.25,white,TRUE)
    tx(135,136,paste0(g$year," R&D"),7.8,white,TRUE,"right")
    tx(263,136,"Education institutions (HES)",8.45,white,TRUE,"center")
    tx(439.5,136,"Health¹",8.35,white,TRUE,"center")
    tx(530,136,"Research orgs²",8.35,white,TRUE,"center")
    box_at(38,144,536,16,"#DFE9EF")
    tx(44,152,"Country",8.1,ink,TRUE)
    xp<-c(135,177,217,256,291,390,438,479,529,569)
    tx(xp,152,c("Weight","Prior","Latest","Y/Y","Share","Δ €M","Latest","Y/Y","Latest","Y/Y"),8.05,ink,TRUE,"right")
    tx(329,152,"Change",8.05,ink,TRUE,"center")
    unit<-max(abs(a$delta_eur),1)/26
    h<-12.65
    for(j in seq_len(nrow(a))) {
      q<-a[j,];y<-160+(j-1)*h;cy<-y+h/2;total<-j==28
      if(total||j%%2==0)box_at(38,y,536,h,if(total)"#DFE9EF" else "#F3F5F6")
      tx(44,cy,q$name,8.42,ink,total,fit=55)
      vals<-c(wt(q$herd_share),mill(q$hes_eur_prior),mill(q$hes_eur),pct(q$hes_yoy),wt(q$share),
              signed(q$delta_eur/1e6,1),mill(q$health_eur),pct(q$health_yoy),mill(q$rec_eur),pct(q$rec_yoy))
      for(k in seq_along(xp)) {
        colour<-if(total)ink else if(k==3)navy else if(k%in%c(1,2,5))muted else ink
        tx(xp[k],cy,vals[k],8.22,colour,total||k==3,"right",fit=c(33,38,37,36,32,34,42,38,43,37)[k])
      }
      delta<-q$delta_eur/unit
      box_at(328+min(0,delta),cy-3.05,abs(delta),6.1,if(delta>0)navy else "#B85545")
    }
    low<-160+28*h
    for(x in c(139.5,298,394.5,484))ln(x,144,x,low,"#CFD9E0",.56)
    ln(328,160,328,low,"#97A9B4",.6)
    ln(38,low,574,low,"#9DAAB2",.75)
    tx(38,526,paste0("Weight uses ",g$year," ",g$qualifier," Eurostat higher education R&D (€",fmt(g$total/1e9,1),"B across 27 countries). Share uses current EU27 Horizon HES funding."),8.2,muted,fit=536)
    tx(38,537,"¹ Health shows HES allocations to Horizon Europe Health projects.  ² Research organizations (REC) are separate from education (HES).",8.2,muted,fit=536)
    tx(38,548,paste0("Domestic government financed ",pct(g$gov_share,1,FALSE)," of EU27 higher education R&D in ",g$mix,", the latest complete funding split. Horizon totals exclude national grants."),8.2,muted,fit=536)
    tx(38,559,"Sources    Eurostat rd_e_gerdfund. EC CORDIS, net allocations by signature date to higher or secondary education and research organizations.",8.1,muted,italic=TRUE,fit=536)
    tx(38,581,"UK ACADEMIC-LED RESEARCH GRANTS",10.4,ink,TRUE)
    tx(574,581,"Whole commitments by project start",8.7,muted,FALSE,"right")
    box_at(38,594,536,17,ink)
    tx(44,602.5,"Finance code",8.1,white,TRUE)
    xuk<-c(184,242,287,347,395,442,506,569)
    tx(xuk,602.5,c("Prior £M","Latest £M","Y/Y","Prior starts","Starts","Y/Y","Mean £K","Median £K"),8.05,white,TRUE,"right")
    for(i in 1:3){
      j<-c(2,3,1)[i];q<-b[j,];y<-611+(i-1)*17;hl<-i==3
      if(i>1)box_at(38,y,536,17,if(hl)"#DFE9EF" else "#F3F5F6")
      tx(44,y+8.5,c("MR · Medical","BB · Biosciences","UK sample")[i],8.75,ink,hl)
      val<-c(mill(q$gbp_prior),mill(q$gbp),pct(q$gbp_yoy),fmt(q$starts_prior),fmt(q$starts),pct(q$starts_yoy),
             fmt(q$mean_gbp/1e3),fmt(q$median_gbp/1e3))
      tx(xuk,y+8.5,val,8.6,ink,hl,"right")
    }
    ln(38,662,574,662,"#9DAAB2",.7)
    tx(38,676,paste0("UKRI lists the funder as unavailable for ",fmt(b$missing_funder[1])," of ",fmt(b$starts[1])," starts. These account for £",mill(b$missing_funder_gbp[1]),"M, or ",pct(b$missing_funder_share[1],1,FALSE)," of the UK sample by value."),8.85,ink,TRUE,fit=536)
    tx(38,690,"MR and BB finance codes identify a medical and bioscience sample across funders. The lead institution may share the grant with partners.",8.35,muted,fit=536)
    tx(38,703,"Source    UKRI Gateway to Research, Open Government Licence v3.0. Research Grant and Research and Innovation categories, /1 references.",8.1,muted,italic=TRUE,fit=536)
    ln(38,719,574,719,"#9DAAB2",.75)
    tx(38,733,"The grant series measure commitments. Cash payments and orders can follow later. The annual R&D figures measure spending.",8.9,ink,TRUE,fit=536)
    tx(38,754,paste0("Archive dates    CORDIS  ",daylabel(e$releases$release[1]),"     /     UKRI  ",daylabel(e$releases$release[2]),"     /     Retrieved  ",daylabel(ctx$core_asof)),8.1,muted)
    tx(574,754,"1   /   1",8.35,ink,TRUE,"right")
    tx(38,766,"N.m. indicates a nonpositive prior base. Countries are ranked by annual R&D spending. Changes use unrounded amounts.",7.8,muted)
    popViewport()
  },finally=dev.off())
  pdf_links(path,linklist,paste0("European academic funding - ",ctx$end),c("EU27 and UK funding"))
  invisible(path)
}
