# ===================================================================
# PROJE: İKİNCİ EL ARAÇ FİYAT ANALİZİ
# ===================================================================

# 1. GEREKLİ KÜTÜPHANELER
library(readxl)
library(ggplot2)

# -------------------------------------------------------------------
# BÖLÜM 0: VERİ YÜKLEME VE TEMİZLEME
# -------------------------------------------------------------------
# DİKKAT: Bu kod çalışınca bir pencere açılır. "araba_pazarı.xlsx" dosyasını seçmelisin.
veri <- read_excel(file.choose())

# Fiyat ve Kilometre sütunlarındaki virgülleri temizleyip sayıya çevir
veri$Fiyat_TL <- as.numeric(gsub(",", "", veri$Fiyat_TL))
veri$Kilometre <- as.numeric(gsub(",", "", veri$Kilometre))

# Marka ismindeki gereksiz boşluk ve tireleri temizle
veri$Marka <- trimws(gsub("-", "", veri$Marka))

cat("--- Veri Setinin İlk 6 Satırı ---\n")
print(head(veri))


# -------------------------------------------------------------------
# BÖLÜM 1: FİYAT DAĞILIMI (Sunum Sayfa 4)
# -------------------------------------------------------------------
cat("\n--- BÖLÜM 1: FİYAT DAĞILIMI ANALİZİ ---\n")

# 1.1: Tanımlayıcı İstatistikler
cat("Fiyat Değişkeni için Tanımlayıcı İstatistikler:\n")
print(summary(veri$Fiyat_TL))
cat("Standart Sapma:", sd(veri$Fiyat_TL, na.rm = TRUE), "\n")

# 1.2: Grafik - Histogram
hist(veri$Fiyat_TL,
     main = "Grafik 1: Araç Fiyatlarının Dağılımı",
     xlab = "Fiyat (TL)",
     ylab = "Araç Sayısı (Frekans)",
     col = "steelblue",
     border = "white")

# 1.3: Normallik Testi - Shapiro-Wilks
cat("\nFiyat Değişkeninin Normallik Testi (Shapiro-Wilks):\n")
print(shapiro.test(veri$Fiyat_TL))


# -------------------------------------------------------------------
# BÖLÜM 2: HİPOTEZ 1 - VİTES TİPİ ve FİYAT (Sunum Sayfa 5-6)
# -------------------------------------------------------------------
cat("\n\n--- BÖLÜM 2: HİPOTEZ 1 (VİTES TİPİ) ANALİZİ ---\n")

# 2.1: Grafik - Kutu Grafiği (Box Plot)
ggplot(veri, aes(x = Vites, y = Fiyat_TL, fill = Vites)) +
  geom_boxplot() +
  labs(title = "Grafik 2: Vites Tipine Göre Fiyat Dağılımı",
       x = "Vites Tipi", y = "Fiyat (TL)") +
  theme_minimal() +
  scale_fill_manual(values = c("Otomatik" = "tomato", "Manuel" = "skyblue")) +
  theme(legend.position = "none")

# 2.2: T-Testi Varsayım Kontrolü
cat("\nT-Testi Normallik Varsayim Kontrolu:\n")
cat("Otomatik Grubu:\n")
print(shapiro.test(subset(veri, Vites == "Otomatik")$Fiyat_TL))
cat("Manuel Grubu:\n")
print(shapiro.test(subset(veri, Vites == "Manuel")$Fiyat_TL))

# 2.3: İstatistiksel Test - T-Testi
cat("\nHipotez 1 için T-Testi Sonucu:\n")
print(t.test(Fiyat_TL ~ Vites, data = veri))


# -------------------------------------------------------------------
# BÖLÜM 3: HİPOTEZ 2 - KİLOMETRE ve FİYAT (Sunum Sayfa 7-8)
# -------------------------------------------------------------------
cat("\n\n--- BÖLÜM 3: HİPOTEZ 2 (KİLOMETRE) ANALİZİ ---\n")

# 3.1: Grafik - Saçılım Grafiği (Scatter Plot)
ggplot(veri, aes(x = Kilometre, y = Fiyat_TL)) +
  geom_point(color = "firebrick", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "Grafik 3: Kilometre ve Fiyat İlişkisi",
       x = "Kilometre", y = "Fiyat (TL)") +
  theme_minimal()

# 3.2: İstatistiksel Test - Korelasyon Testi
cat("\nHipotez 2 için Korelasyon Testi Sonucu:\n")
print(cor.test(veri$Kilometre, veri$Fiyat_TL))


# -------------------------------------------------------------------
# BÖLÜM 4: HİPOTEZ 3 - MARKA ve FİYAT (Sunum Sayfa 9-10)
# -------------------------------------------------------------------
cat("\n\n--- BÖLÜM 4: HİPOTEZ 3 (MARKA) ANALİZİ ---\n")

# Analiz için en popüler 4 markayı seçiyoruz
populer_markalar_veri <- subset(veri, Marka %in% c("Renault", "Fiat", "Volkswagen", "Ford"))

# 4.1: Grafik - Kutu Grafiği
ggplot(populer_markalar_veri, aes(x = Marka, y = Fiyat_TL, fill = Marka)) +
  geom_boxplot() +
  labs(title = "Grafik 4: Popüler Markalara Göre Fiyat Dağılımı",
       x = "Marka", y = "Fiyat (TL)") +
  theme_minimal() +
  theme(legend.position = "none")

# 4.2: İstatistiksel Test - ANOVA
cat("\nHipotez 3 için ANOVA Testi Sonucu:\n")
anova_sonuc <- aov(Fiyat_TL ~ Marka, data = populer_markalar_veri)
print(summary(anova_sonuc))

# 4.3: Post-Hoc Test (Hangi markalar farklı?)
cat("\nANOVA Sonrası Fark Analizi (TukeyHSD):\n")
print(TukeyHSD(anova_sonuc))


# -------------------------------------------------------------------
# BÖLÜM 5: HİPOTEZ 4 - YAKIT TİPİ ve FİYAT (Sunum Sayfa 11-12)
# -------------------------------------------------------------------
cat("\n\n--- BÖLÜM 5: HİPOTEZ 4 (YAKIT TİPİ) ANALİZİ ---\n")

# NOT: Hibrit sayısı az olduğu için (1 tane) analizden çıkarıyoruz.
veri_yakit <- subset(veri, Yakit %in% c("Benzin", "Dizel"))

# 5.1: Grafik - Kutu Grafiği
ggplot(veri_yakit, aes(x = Yakit, y = Fiyat_TL, fill = Yakit)) +
  geom_boxplot() +
  labs(title = "Grafik 5: Yakıt Tipine Göre Fiyat Dağılımı",
       x = "Yakıt Tipi", y = "Fiyat (TL)") +
  theme_minimal() +
  scale_fill_manual(values = c("Benzin" = "orange", "Dizel" = "darkgreen")) +
  theme(legend.position = "none")

# 5.2: Normallik Testleri
cat("\nYakıt Analizi için Normallik Testleri:\n")
print(shapiro.test(subset(veri_yakit, Yakit == "Benzin")$Fiyat_TL))
print(shapiro.test(subset(veri_yakit, Yakit == "Dizel")$Fiyat_TL))

# 5.3: İstatistiksel Test - ANOVA (veya T-Testi)
cat("\nYakıt Tipine Göre Fiyat Farkı Testi (ANOVA Sonucu):\n")
anova_test_yakit <- aov(Fiyat_TL ~ Yakit, data = veri_yakit)
print(summary(anova_test_yakit))

cat("\nYORUM: Benzinli ve Dizel araçlar arasında istatistiksel olarak anlamlı bir fiyat farkı bulunmamıştır.\n")


# -------------------------------------------------------------------
# BÖLÜM 6: REGRESYON MODELİ (Sunum Sayfa 13)
# -------------------------------------------------------------------
cat("\n\n--- BÖLÜM 6: ÇOKLU DOĞRUSAL REGRESYON MODELİ ---\n")

# Marka değişkeni için referans kategoriyi 'Fiat' olarak ayarlıyoruz
populer_markalar_veri$Marka <- factor(populer_markalar_veri$Marka)
populer_markalar_veri$Marka <- relevel(populer_markalar_veri$Marka, ref = "Fiat")

# Modeli Kurma
reg_model <- lm(Fiyat_TL ~ Kilometre + Vites + Marka, data = populer_markalar_veri)
print(summary(reg_model))