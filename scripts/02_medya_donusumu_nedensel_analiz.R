# İngilizce tarih formatı
Sys.setlocale("LC_TIME", "C")

df <- read.csv("data/processed/medya_platform_panel.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)
df$log_views <- log(df$goruntulenme)

# Şok Tarihi: Twitter'ın Elon Musk tarafından satın alınıp algoritma/doğrulama yapısının değişmesi (Ekim 2022 sonu -> Kasım 2022 itibarıyla tam etki)
sok_tarihi <- as.Date("2022-11-01")

df$bagimsiz_medya <- ifelse(df$grup == "Independent_Creator_Media", 1, 0)
df$sok_sonrasi <- ifelse(df$tarih >= sok_tarihi, 1, 0)
df$did_etkisi <- df$bagimsiz_medya * df$sok_sonrasi

# 1. İKİ YÖNLÜ SABİT ETKİLİ LOG-DiD REGRESYONU
did_model <- lm(log_views ~ did_etkisi + factor(sayfa) + factor(tarih), data = df)
katsayi <- summary(did_model)$coefficients["did_etkisi", ]
yuzde_etki <- (exp(katsayi["Estimate"]) - 1) * 100

print("--- LOG-DiD NEDENSEL ETKİ SONUCU (Twitter/X Dönüşümü Sonrası Bağımsız Medya İlgisi) ---")
print(katsayi)
print(paste("Yuzdesel Net Etki (%):", round(yuzde_etki, 2)))

# 2. PLASEBO TESTİ (Sahte Şok Tarihi: Ekim 2021 - Sadece satın alma öncesi dönem)
df_plasebo <- subset(df, tarih < sok_tarihi)
df_plasebo$sahte_sonrasi <- ifelse(df_plasebo$tarih >= as.Date("2021-10-01"), 1, 0)
df_plasebo$plasebo_did <- df_plasebo$bagimsiz_medya * df_plasebo$sahte_sonrasi

plasebo_model <- lm(log_views ~ plasebo_did + factor(sayfa) + factor(tarih), data = df_plasebo)
print("--- PLASEBO TESTİ SONUCU (Ekim 2021 Sahte Tarih) ---")
print(summary(plasebo_model)$coefficients["plasebo_did", ])

# 3. ENDEKSLENMİŞ TRAFİK KARŞILAŞTIRMASI (2021 Ortalaması = 100 Bazlı)
baz_ort <- aggregate(goruntulenme ~ sayfa, data = subset(df, tarih >= as.Date("2021-01-01") & tarih <= as.Date("2021-12-01")), FUN = mean)
colnames(baz_ort)[2] <- "baz_2021"
df <- merge(df, baz_ort, by = "sayfa")
df$endeks <- (df$goruntulenme / df$baz_2021) * 100

# Mastodon'daki Kasım 2022 ani sıçraması aşırı yüksek olduğu için medyan/log veya kırpılmış ortalama yerine geometrik endeks kullanalım
grup_log <- aggregate(log_views ~ tarih + grup, data = df, FUN = mean)
# 2021 yılını 100'e sabitleyelim
baz_log <- aggregate(log_views ~ grup, data = subset(grup_log, tarih >= as.Date("2021-01-01") & tarih <= as.Date("2021-12-01")), FUN = mean)
colnames(baz_log)[2] <- "baz_l"
grup_log <- merge(grup_log, baz_log, by = "grup")
grup_log$geom_endeks <- exp(grup_log$log_views - grup_log$baz_l) * 100
grup_log <- grup_log[order(grup_log$tarih), ]

bagimsiz_g <- subset(grup_log, grup == "Independent_Creator_Media")
geleneksel_g <- subset(grup_log, grup == "Legacy_News_Outlets")

# --- GRAFİK 1: BAĞIMSIZ YAYINCILIK VS GELENEKSEL HABER KURULUŞLARI ---
png("visuals/01_media_ecosystem_shift_main.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

plot(bagimsiz_g$tarih, bagimsiz_g$geom_endeks, type = "n", ylim = c(50, 260), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(50, 250, by = 50), col = "#E6DFD9", lwd = 1)
abline(h = 100, col = "#8C827A", lty = 2, lwd = 1)
rect(sok_tarihi, 50, max(bagimsiz_g$tarih), 260, col = rgb(0.85, 0.2, 0.2, 0.05), border = NA)

lines(geleneksel_g$tarih, geleneksel_g$geom_endeks, col = "#4A6FE3", lwd = 2.8, lty = 2)
lines(bagimsiz_g$tarih, bagimsiz_g$geom_endeks, col = "#D33F49", lwd = 3.5, lty = 1)

axis.Date(1, at = seq(min(bagimsiz_g$tarih), max(bagimsiz_g$tarih), by = "6 months"), format = "%b %Y", col = "#8C827A", col.axis = "#333333", cex.axis = 0.9)
axis(2, at = seq(50, 250, by = 50), las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Geometric Attention Index (2021 Avg = 100)", side = 2, line = 3, col = "#333333", cex = 0.95)

abline(v = sok_tarihi, col = "#B22222", lty = 3, lwd = 2)
text(sok_tarihi, 235, labels = "  Twitter/X Takeover &\n  Verification Overhaul\n  (Oct–Nov 2022)", adj = 0, col = "#B22222", font = 2, cex = 0.88)

mtext("Independent Creator Platforms Surged After Twitter's 2022 Overhaul", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.22, col = "#1A1A1A")
mtext("Monthly English Wikipedia attention index: Creator/decentralized media vs. legacy news outlets", side = 3, line = 2.1, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Wikimedia REST API (562 platform-months, 2020–2025) | Two-Way Fixed Effects Log-DiD.", side = 1, line = 3.6, adj = 0, cex = 0.78, col = "#666666")

legend("topleft", legend = c("Independent & Creator Media (Substack, Mastodon, Medium, Patreon)", "Legacy News Outlets (BBC News, The Guardian, Reuters, AP)"),
       col = c("#D33F49", "#4A6FE3"), lty = c(1, 2), lwd = c(3.5, 2.8), bty = "n", cex = 0.88)
dev.off()

# --- GRAFİK 2: OLAY ÇALIŞMASI (EVENT STUDY - Çeyreklik Dinamik Etki) ---
df$ceyrek_farki <- floor(as.numeric(difftime(df$tarih, sok_tarihi, units = "days")) / 91.25)
df$ceyrek_faktor <- relevel(factor(df$ceyrek_farki), ref = "-1")

es_model <- lm(log_views ~ bagimsiz_medya:ceyrek_faktor + factor(sayfa) + factor(tarih), data = df)
katsayilar <- summary(es_model)$coefficients
es_satirlar <- katsayilar[grep("bagimsiz_medya:ceyrek_faktor", rownames(katsayilar)), ]

ceyrekler <- as.numeric(gsub("bagimsiz_medya:ceyrek_faktor", "", rownames(es_satirlar)))
sirali <- order(ceyrekler)
ceyrekler <- ceyrekler[sirali]
tahmin <- es_satirlar[sirali, "Estimate"]
hata <- es_satirlar[sirali, "Std. Error"]

png("visuals/02_media_event_study_quarters.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

y_min <- min(tahmin - 2*hata) - 0.1
y_max <- max(tahmin + 2*hata) + 0.15

plot(ceyrekler, tahmin, type = "n", ylim = c(y_min, y_max), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(-0.6, 1.4, by = 0.2), col = "#E6DFD9", lwd = 1)
abline(h = 0, col = "#333333", lwd = 1.2)

arrows(ceyrekler, tahmin - 1.96*hata, ceyrekler, tahmin + 1.96*hata, length = 0.04, angle = 90, code = 3, col = "#2A9D8F", lwd = 1.8)
lines(ceyrekler, tahmin, col = "#264653", lwd = 2.5)
points(ceyrekler, tahmin, pch = 19, col = "#264653", cex = 1.1)

abline(v = -0.5, col = "#B22222", lty = 3, lwd = 2)
text(-0.3, y_max - 0.08, labels = "Post-Takeover Era (Q0+)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

axis(1, at = seq(min(ceyrekler), max(ceyrekler), by = 2), col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Quarters Relative to Twitter/X Overhaul (Ref = Q-1 / Autumn 2022)", side = 1, line = 2.7, col = "#333333", cex = 0.95)
mtext("Log Pageview Difference vs. Legacy News", side = 2, line = 3, col = "#333333", cex = 0.95)

mtext("Event Study: Immediate Spike and Sustained Shift Toward Creator Platforms", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Quarterly Log-DiD coefficients with 95% confidence intervals (2020–2025)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Author's Event Study model using Wikimedia REST API monthly pageviews.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

# --- GRAFİK 3: PLATFORM BAZLI DEĞİŞİM KARŞILAŞTIRMASI ---
oncesi_ort <- aggregate(goruntulenme ~ sayfa + grup, data = subset(df, tarih < sok_tarihi), FUN = mean)
sonrasi_ort <- aggregate(goruntulenme ~ sayfa, data = subset(df, tarih >= sok_tarihi), FUN = mean)
karsilastirma <- merge(oncesi_ort, sonrasi_ort, by = "sayfa", suffixes = c("_oncesi", "_sonrasi"))
karsilastirma$yuzde_degisim <- ((karsilastirma$goruntulenme_sonrasi - karsilastirma$goruntulenme_oncesi) / karsilastirma$goruntulenme_oncesi) * 100
karsilastirma <- karsilastirma[order(karsilastirma$yuzde_degisim), ]
karsilastirma$temiz_ad <- gsub("_\\(social_network\\)|_\\(website\\)", "", karsilastirma$sayfa)
karsilastirma$temiz_ad <- gsub("_", " ", karsilastirma$temiz_ad)

png("visuals/03_platform_level_shift.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 10.5, 5.5, 3.0), family = "sans")

bar_renk <- ifelse(karsilastirma$grup == "Independent_Creator_Media", "#D33F49", "#4A6FE3")
bp <- barplot(karsilastirma$yuzde_degisim, names.arg = karsilastirma$temiz_ad, horiz = TRUE, las = 1,
              col = bar_renk, border = NA, xlim = c(-40, 140), axes = FALSE, cex.names = 0.9)

abline(v = seq(-40, 140, by = 20), col = "#E6DFD9", lwd = 1)
abline(v = 0, col = "#333333", lwd = 1.2)
axis(1, at = seq(-40, 140, by = 20), col = "#8C827A", cex.axis = 0.9)
mtext("Change in Average Monthly Pageviews: Post-Nov 2022 vs. Pre-Nov 2022 (%)", side = 1, line = 2.8, col = "#333333", cex = 0.92)

etiket_x <- ifelse(karsilastirma$yuzde_degisim >= 0, karsilastirma$yuzde_degisim + 2.5, karsilastirma$yuzde_degisim - 2.5)
etiket_adj <- ifelse(karsilastirma$yuzde_degisim >= 0, 0, 1)
text(etiket_x, bp, labels = paste0(ifelse(karsilastirma$yuzde_degisim > 0, "+", ""), round(karsilastirma$yuzde_degisim, 1), "%"), adj = etiket_adj, cex = 0.85, font = 2, col = "#333333")

mtext("Substack and Mastodon Surged While Traditional News Attention Held Steady", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.22, col = "#1A1A1A")
mtext("Percentage change in monthly views (Red: Independent creator platforms | Blue: Legacy news)", side = 3, line = 2.1, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Wikimedia REST API (2020–2025) | Comparing post-November 2022 average against pre-takeover baseline.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

print("6. Proje analiz ve 3 editoryel grafik basariyla olusturuldu!")
 