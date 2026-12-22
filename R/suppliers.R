norm_name<-function(x)clean(gsub("[^A-Z0-9]+"," ",toupper(iconv(x,"UTF-8","ASCII//TRANSLIT",sub=""))))
tag_suppliers<-function(vendors,map) {
  # Exact aliases or anchored name fragments at a word boundary, applied once per vendor.
  v<-unique(vendors);labels<-norm_name(v)
  matches<-map_chr(labels,function(n) {
    k<-which(n==map$norm | (map$Mode=="Prefix" & startsWith(paste0(n," "),paste0(map$norm," "))))
    if(length(k)==0)return("Unmapped")
    stopif(length(unique(map$Supplier[k]))>1,"Ambiguous vendor mapping: ",n)
    map$Supplier[k[1]]
  })
  tibble(vendor=v,supplier=matches)
}
supplier_map<-function(tab) {
  tab |> filter(Enabled=="Yes") |> mutate(Aliases=map(Aliases,terms_of)) |>
    unnest_longer(Aliases) |> mutate(norm=norm_name(Aliases))
}
