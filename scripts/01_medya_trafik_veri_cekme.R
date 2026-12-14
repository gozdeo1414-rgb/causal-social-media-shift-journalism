# Wikimedia Resmi REST API üzerinden Bağımsız Yayıncılık vs Geleneksel Haber Kuruluşları Trafiği
sunucu <- paste0("https://wikimedia", ".org/api/rest_v1/metrics/pageviews/per-article/en.wikipedia/all-access/user/")

sayfalar <- list(
  "Substack"                    = "Independent_Creator_Media",
  "Mastodon_(social_network)"   = "Independent_Creator_Media",
  "Medium_(website)"            = "Independent_Creator_Media",
  "Patreon"                     = "Independent_Creator_Media",
  "BBC_News"                    = "Legacy_News_Outlets",
  "The_Guardian"                = "Legacy_News_Outlets",
  "Reuters"                     = "Legacy_News_Outlets",
  "Associated_Press"            = "Legacy_News_Outlets"
)

veri_listesi <- lapply(names(sayfalar), function(sayfa) {
  Sys.sleep(0.5)
  tam_url <- paste0(sunucu, sayfa, "/monthly/2020010100/2025113000")
  
  ham_json <- paste(system2("curl", args = c("-s", "-A", "AcademicDataJournalismResearch/1.0 (https://github.com)", tam_url), stdout = TRUE), collapse = "")
  
  tarihler <- regmatches(ham_json, gregexpr('"timestamp":"[0-9]+"', ham_json))[[1]]
  tarihler <- gsub('"timestamp":"|"', "", tarihler)
  tarihler <- as.Date(paste0(substr(tarihler, 1, 4), "-", substr(tarihler, 5, 6), "-01"))
  
  goruntulenme <- regmatches(ham_json, gregexpr('"views":[0-9]+', ham_json))[[1]]
  goruntulenme <- as.numeric(gsub('"views":', "", goruntulenme))
  
  print(paste("Indirildi:", sayfa, "-", length(goruntulenme), "ay"))
  
  data.frame(
    sayfa = sayfa,
    grup = sayfalar[[sayfa]],
    tarih = tarihler,
    goruntulenme = goruntulenme,
    stringsAsFactors = FALSE
  )
})

panel_df <- do.call(rbind, veri_listesi)
write.csv(panel_df, "data/processed/medya_platform_panel.csv", row.names = FALSE)

print(dim(panel_df))
print(table(panel_df$sayfa))
 