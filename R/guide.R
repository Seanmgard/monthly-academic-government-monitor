# One-page handout. Row counts refer to the supplied example.
write_quick_guide <- function(tables,path="Quick_start.pdf") {
  stopif(!identical(tables$sheet,names(data_names)),"Unexpected sheet order.")
  side<-38;end<-574;cw<-536
  dark<-"#103F58";forest<-"#116760";ash<-"#506171";fog<-"#EBF2F6"
  rule<-"#D0DDE4"
  grDevices::cairo_pdf(path,width=8.5,height=11,onefile=TRUE,family=sans,bg=white)
  tryCatch({
    grid.newpage();surface(612,792)
    box_at(side,28,4,11,red)
    tx(50,34,"MONTHLY ACADEMIC & GOVERNMENT MONITOR",9.15,dark,TRUE)
    tx(end,34,"QUICK START     /     RSTUDIO",8.6,ash,TRUE,"right")
    tx(side,68,"Refresh the monthly monitor",27.25,ink,TRUE)
    tx(side,94,"One run creates the main PDF, editable PowerPoint and seven-tab Excel data file.",11.6,ash,fit=cw)
    box_at(side,113,cw,34,dark)
    tx(50,130,"MONTHLY FILE",8.65,"#CBE5F2",TRUE)
    tx(156,130,"output/Current/Monitor_Data.xlsx",12.35,white,TRUE)
    step<-function(x,num,label){
      tx(x,171,num,10.35,red,TRUE);tx(x+22,171,label,12,ink,TRUE)
    }
    step(38,"01","Set up once")
    step(317,"02","Run each month")
    para(38,192,"Unzip the project. Open Monitor.Rproj in RStudio and click Source on install.R. Save NCBI_EMAIL in your user .Renviron and restart R. See README.md for Swedish API access.",253,10.15,13.2,5,ash)
    para(317,192,"After Treasury reports the month, close the data file and source refresh_month.R. The script checks the data, archives the prior run and replaces the file at the same path.",257,10.15,13.2,5,ash)
    ln(side,254,end,254,rule,.85)
    tx(side,276,"What each row represents",15.6,dark,TRUE)
    tx(end,276,"NOVEMBER 2026 EXAMPLE",8.55,ash,TRUE,"right")
    box_at(side,293,cw,23,fog)
    for(i in 1:3)tx(c(48,158,282)[i],304.5,c("SHEET","EXCEL TABLE","ROW DEFINITION")[i],8.1,ash,TRUE)
    tx(564,304.5,"ROWS",8.1,ash,TRUE,"right")
    details<-c("One PMID. Filter in_panel to TRUE for the note.",
      "One eligible award notice. Filter activity for S10.",
      "One NSF award. Obligations are cumulative.",
      "One contract action, including reductions.",
      "One month of cash outlays and source totals.",
      "One participant allocation or grant, in EUR or GBP.",
      "One funding measure for its reported period.")
    for(i in seq_along(details)){
      y<-331+(i-1)*30;col<-if(i>5)forest else dark
      tx(48,y,tables$sheet[i],10.35,col,TRUE,fit=104)
      tx(158,y,tables$table[i],9.5,ash,fit=116)
      tx(282,y,details[i],9.6,ink,fit=223)
      tx(564,y,format(tables$rows[i],trim=TRUE,big.mark=","),10.3,col,TRUE,"right")
      ln(side,y+15,end,y+15,rule,.65)
    }
    para(38,542,"European grants run two months behind the US data. In EU funding, filter national_headline to TRUE for each country’s main series. Compare like periods, currencies and funding measures.",cw,9.7,lead=12.8,n=2,color=ash)
    box_at(side,578,cw,77,"#E9F3F1")
    tx(50,595,"Edit the PDF and PowerPoint together",12.1,forest,TRUE)
    para(50,614,"In output/Current/Note, edit heading and text in Slide_text.csv. The first five entries control the opening slide. Source finish_note.R for a preview. Once checked, set Status = Reviewed in Front_page.md and source finish_note.R again. Keep your own Excel analysis in a separate workbook.",512,10.15,13.3,n=3,color=ink)
    tx(side,678,"Optional settings in refresh_month.R",11.6,dark,TRUE)
    tx(side,698,"data_only <- TRUE",10.05,dark,TRUE)
    tx(167,698,"Build the data workbook and skip the publication files.",10.05,ink)
    tx(side,716,"excel_months <- 12L",10.05,dark,TRUE)
    tx(167,716,"Limit monthly rows in Excel. The full history stays available in R.",10.05,ink)
    ln(side,739,end,739,rule,.85)
    tx(side,756,"To try the saved example offline, source run_monitor.R. It writes to example/Current/.",9.45,ash,fit=cw)
    popViewport()
  },finally=grDevices::dev.off())
  pdf_links(path,list(),"Monthly Academic and Government Monitor - Quick start","Refresh the monthly monitor")
  invisible(path)
}

