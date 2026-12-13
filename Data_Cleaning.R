# -----------------------------------------------------------------------------
# --- UC DEGER TEMIZLIGI --- 
# -----------------------------------------------------------------------------

library(ggplot2)
library(readr)
library(dplyr)

LungCapData <- read_csv("LungCap.csv")
View(LungCapData)

# Verimdeki degiskenler birbiri ile kolere degiskenler, misal yas arttikca boy uzar
# sigara kullanimi boy iliskilidir.. gibi gibi, cinsiyet onemli bir belirleyici faktor keza.
# bu sebeple once litaraturu arastirmam ve ayri ayri uc deger temizligi yapmam gerekiyor.
# Misal boy 185 tek basina uc deger olmaz ancak 3 yasindaki bir cocuk icin oyledir.

# Uc deger temizligini birden fazla yontemle yapabilirim, baslica z score ve IQR ancak;
# degiskenlerim birbiri ile baglantili oldugu icin kovaryans matrisi icinde " Mahalanobis uzakl?????? " kullanacagim.

# -----------------------------------------------------------------------------
# --- UC DEGER ANALIZI ( MAHALANOBIS UZAKLIGI METHODU ) ---
# -----------------------------------------------------------------------------

# Sadece sayisal degiskenlerimi ayri bir matris/tablo olarak aliyorum.
sayisal_veriler <- LungCapData[, c("Akciger_Kapasitesi_cc", "Yas_yil", "Boy_cm")]

# Merkez ya da ortalama vektoru ve kovaryans matrisini hesapliyorum.
merkez <- colMeans(sayisal_veriler)
kovaryans <- cov(sayisal_veriler)

# Her gozlem icin Mahalanobis uzakliginin karesini (D^2) hesaplayip tabloya ekliyorum.
LungCapData$Mahalanobis_D2 <- mahalanobis(sayisal_veriler, center = merkez, cov = kovaryans)

# Ki-Kare (Chi-Square) dagilimina gore esik degerini belirliyorum. en uctan alacagim.
# veriye zarar vermek istemiyorum.
esik_99  <- qchisq(p = 0.990, df = 3) # %99 guven duzeyi (~11.34)
esik_999 <- qchisq(p = 0.999, df = 3) # %99.9 guven duzeyi (~16.27), yedek elimde dursun veri silmeyi sevmem.

# Silmeden once siniri asan supheli gozlemleri ekrana dokup incelemek istedim. 
supheli_99 <- LungCapData %>%
  mutate(Satir_No = row_number()) %>%
  filter(Mahalanobis_D2 > esik_99) %>%
  arrange(desc(Mahalanobis_D2))

print(supheli_99)

# Toplam verinin yuzde kaci bu sinirin disinda kaliyor kontrol edelim
cat("Esik (%99) disinda kalan gozlem orani: %", round((nrow(supheli_99) / nrow(LungCapData)) * 100, 2), "\n")

# Gozlerime inanamadim, uc deger yok gozukuyor. Grafiklere bakarak degiskenler arasi soonuc gorsem
# muhtemelen boyle demezdim. yine de kendim bir bakacagim uc deger var mi diye. 
summary(LungCapData) # Summary komutunda isler normal gozukuyor.
merkez # Mahalanobisin ortalamas?? mukemmel olan 3 degerine inanilmaz yakin cikmis.

# Yine de alfayi kucultup tekrar bakmak istiyorum, 99 cok genis bir tabak, daha dar tabaklara bakmakta fayda var.
esik_95  <- qchisq(p = 0.950, df = 3) # %95 araliginde bir tekrar bakmak isterim uc degerlerime. 

# Satirlariyla birlikte uc degerlerimi buldum, tek tek kontrol edecegim zaten kucuk bir veri.
# eger arastirmaya katma deger saglayabilecek degerler ise zarar vermem ama mantiksiz ise kesilebilir.
supheli_95 <- LungCapData %>%
  mutate(Satir_No = row_number()) %>%
  filter(Mahalanobis_D2 > esik_95) %>%
  arrange(desc(Mahalanobis_D2))

print(supheli_95)

cat("Esik (%95) disinda kalan gozlem orani: %", round((nrow(supheli_95) / nrow(LungCapData)) * 100, 2), "\n")
# verimin %3.3' kadari mahalanobis uzakligini alfa = 0.05  ki kare tablosunda p degerine gore sinadigimda uc deger.


# -----------------------------------------------------------------------------
# --- KIYAS INCELEMESI VE BEKLENTI UYGUNLUGU ILE SILIECEK VERILER  ---
# -----------------------------------------------------------------------------

# Oncelikle her yas grubun A.K ve Boy ortalamasini alacagim, uc degerler hesaba katilacagi icin trim yani
# duzeltilmis ortalama yontemi kullanacaktim ama n > 50 olanlar var, ardindan uyusmazlik olan verileri silecegim. 
# sayisal degiskenlerde uc deger yonetimim bu sekilde olacak. yas degiskeni hem merkeze alinmasi nispeten kolay
# olmasi sebebiyle hem de 16 farkli grup ile hassasa yakin sonuc verecegi icin bu ise uygun secildi.


# Her yas grubu icin  ortalama
yas_referans <- LungCapData %>%
  group_by(Yas_yil) %>%
  summarise(
    Grup_Sayisi  = n(),
    Ort_Kapasite = round(mean(Akciger_Kapasitesi_cc), 2),
    Ort_Boy      = round(mean(Boy_cm), 1),
    .groups = "drop"
  )

# supheli_95 tablosunu kendi yas grubunun ortalamalari ile birlestiriyorum
sinama_tablosu <- supheli_95 %>%
  left_join(yas_referans, by = "Yas_yil") %>%
  mutate(
    Kapasite_Sapma_Yuzde = round(((Akciger_Kapasitesi_cc - Ort_Kapasite) / Ort_Kapasite) * 100, 1),
    Boy_Sapma_Yuzde      = round(((Boy_cm - Ort_Boy) / Ort_Boy) * 100, 1)
  ) %>%
  select(
    Satir_No, Yas_yil, Cinsiyet, Sigara_Kullanimi,
    Boy_cm, Ort_Boy, Boy_Sapma_Yuzde,
    Akciger_Kapasitesi_cc, Ort_Kapasite, Kapasite_Sapma_Yuzde,
    Mahalanobis_D2
  )

print(sinama_tablosu, n = 24)
# ortalamadan sapmalara bir de g??zlem degeri sayisina bakarak inceleyecegim.


# -----------------------------------------------------------------------------
# --- YAS GRUPLARINA GORE ORNEKLEM GENISLIGI (FREKANS DAGILIMI) ---
# -----------------------------------------------------------------------------

yas_orneklem <- LungCapData %>%
  group_by(Yas_yil) %>%
  summarise(
    Orneklem_n    = n(),
    Yuzde_Pay     = round((n() / nrow(LungCapData)) * 100, 2),
    ort_Boy      = round(mean(Boy_cm), 1),
    ort_Kapasite = round(mean(Akciger_Kapasitesi_cc), 2),
    .groups = "drop"
  ) %>%
  arrange(Yas_yil)

print(yas_orneklem, n = 20)

# Tamamdir, kodda ya da methotlarimda hata yok. yuksek sapmali olanlari silecegim.
# bu incelemelerden elde ettigim karsilastirmalari tum veri setine yansitacagim.

# -----------------------------------------------------------------------------
# --- OLCEKLENEBILIR UC DEGER FILTRESI ---
# -----------------------------------------------------------------------------

# Tum veri seti uzerinde yas bazli referans ve sapma metriklerini hesapliyorum
analiz_tablosu <- LungCapData %>%
  mutate(Satir_No = row_number()) %>%
  group_by(Yas_yil) %>%
  mutate(
    Ort_Kapasite         = mean(Akciger_Kapasitesi_cc),
    Ort_Boy              = mean(Boy_cm),
    Kapasite_Sapma_Yuzde = ((Akciger_Kapasitesi_cc - Ort_Kapasite) / Ort_Kapasite) * 100,
    Boy_Sapma_Yuzde      = ((Boy_cm - Ort_Boy) / Ort_Boy) * 100
  ) %>%
  ungroup()


# 3'lu kural seti ile otomatik filtreleme
otomatik_uc_degerler <- analiz_tablosu %>%
  filter(
    Mahalanobis_D2 > esik_95 & (
      # Kural A: Boy makul sinirda (<= %15) iken kapasite >= %45 sapmissa
      (abs(Boy_Sapma_Yuzde) <= 15 & abs(Kapasite_Sapma_Yuzde) >= 45) |
        # Kural B: Boy ve kapasite ters yonde sapmis ve makas >= 35 puan ise
        (sign(Boy_Sapma_Yuzde) != sign(Kapasite_Sapma_Yuzde) & abs(Boy_Sapma_Yuzde - Kapasite_Sapma_Yuzde) >= 35) |
        # Kural C: Yas grubu boy ortalamasindan >= %18 sapan ekstrem boylar
        (abs(Boy_Sapma_Yuzde) >= 18)
    )
  )

# Yakalanan satir numaralarini cekiyorum
silinecek_satirlar <- otomatik_uc_degerler$Satir_No

cat("Otomatik yakalanan uc deger sayisi:", length(silinecek_satirlar), "\n")
cat("Yakalanan Satir Numaralari:", silinecek_satirlar, "\n")

# -----------------------------------------------------------------------------
# --- SILINECEK SATIRLARIN DETAYLI INCELEME TABLOSU ---
# -----------------------------------------------------------------------------

silinenler_tablosu <- otomatik_uc_degerler %>%
  mutate(
    # Satirin hangi kuraldan elendigini acikca etiketliyorum
    Silinme_Nedeni = case_when(
      abs(Boy_Sapma_Yuzde) <= 15 & abs(Kapasite_Sapma_Yuzde) >= 45 ~ "Kural A: Asiri Kapasite Sapmasi",
      sign(Boy_Sapma_Yuzde) != sign(Kapasite_Sapma_Yuzde) & abs(Boy_Sapma_Yuzde - Kapasite_Sapma_Yuzde) >= 35 ~ "Kural B: Ters Yonlu Makas",
      abs(Boy_Sapma_Yuzde) >= 18 ~ "Kural C: Ekstrem Boy-Yas",
      TRUE ~ "Coklu Kural"
    ),
    Kapasite_Sapma_Yuzde = round(Kapasite_Sapma_Yuzde, 1),
    Boy_Sapma_Yuzde      = round(Boy_Sapma_Yuzde, 1),
    Ort_Boy              = round(Ort_Boy, 1),
    Ort_Kapasite         = round(Ort_Kapasite, 2),
    Mahalanobis_D2       = round(Mahalanobis_D2, 2)
  ) %>%
  select(
    Satir_No, Silinme_Nedeni, Yas_yil, Cinsiyet, Sigara_Kullanimi,
    Boy_cm, Ort_Boy, Boy_Sapma_Yuzde,
    Akciger_Kapasitesi_cc, Ort_Kapasite, Kapasite_Sapma_Yuzde,
    Mahalanobis_D2
  ) %>%
  arrange(desc(Mahalanobis_D2))

# Tabloya bir bakalim.
View(silinenler_tablosu)

# Temizlenmis veri setini olusturuyorum.
LungCapData_Clean <- LungCapData %>%
  mutate(Satir_No = row_number()) %>%
  filter(!Satir_No %in% silinecek_satirlar) %>%
  select(-Satir_No, -Mahalanobis_D2)

# 714 verimiz kaldi, 11 uc deger asiri sapmalardan dolayi elendi. 
# silme islemini manuel sekilde tablodan gorerek yapabilirdim, ancak buyuk bir veriyle calissam boyle bir imkanim
# olmayacagi gibi alfa = 0.05 degil de 0,06 olsa gorebilecegim bazi degerleri gozden kacirmis olurdum.
# Literature bakarak filtreleme yapmama sebebim kendim veriden ogrenmek istememdi, bugun daha once hic arastirilmamis
# bir veriyle calisiyor olabilirdim, bu sebeple veriden cikarim yaparak ilerlemey tercih ettim ve kendi bulgularimla ilerledim.
cat("Baslangic:", nrow(LungCapData), "| Temizlenmis:", nrow(LungCapData_Clean), "\n")

# -----------------------------------------------------------------------------
# --- ENVIRONMENT TEMIZLIGI ---
# -----------------------------------------------------------------------------

rm(
  sayisal_veriler,
  merkez,
  kovaryans,
  esik_90,
  esik_95,
  esik_99,
  esik_999,
  supheli_95,
  supheli_99,
  yas_referans,
  yas_orneklem,
  sinama_tablosu,
  analiz_tablosu,
  otomatik_uc_degerler,
  silinecek_satirlar,
  silinenler_tablosu,
  LungCapData
)

# -----------------------------------------------------------------------------
# --- KATEGORIK DEGISKENLERDE UC DEGER TEMIZLIGI ---
# -----------------------------------------------------------------------------

# Aslinda burada temizlik yapabilecegim iki nokta var sadece, birincisi belli bir yas altinin sigara icebilecegini dusunmemem.
# ikincisi ise gercekten sigara iciyor mu yoksa yanlis mi etiketlendi onu incelemek.
# Her yas grubu icin sigara icen kisi sayisini hesapliyorum (0 olan yaslar dahil)

yas_sigara_ozet <- LungCapData_Clean %>%
  group_by(Yas_yil) %>%
  summarise(
    Icen_Sayisi = sum(Sigara_Kullanimi == "Evet"),
    .groups = "drop"
  )

# Sutun grafigi (Bar Chart) cizimi
ggplot(yas_sigara_ozet, aes(x = factor(Yas_yil), y = Icen_Sayisi)) +
  geom_col(fill = "red", width = 0.7) +
  geom_text(
    aes(label = Icen_Sayisi),
    vjust = -0.4,
    size = 3.8,
    fontface = "bold",
    color = "black"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Yas Gruplarina Gore Sigara Icen Kisi Sayisi",
    subtitle = "Temizlenmis Veri Seti (LungCapData_Clean)",
    x = "Yas (Yil)",
    y = "Sigara Icen Kisi Sayisi"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

# -----------------------------------------------------------------------------
# --- LOLIPOP GRAFIGI ILE GOZLEM-YAS-SIGARA KULLANIMI GORSELLESTIRMESI  ---
# -----------------------------------------------------------------------------
# Her yas grubu icin icen sayisi, toplam kisi ve icme yuzdesini hesapliyorum
yas_sigara_yuzde <- LungCapData_Clean %>%
  group_by(Yas_yil) %>%
  summarise(
    Toplam_n    = n(),
    Icen_Sayisi = sum(Sigara_Kullanimi == "Evet"),
    Icen_Yuzde  = round((Icen_Sayisi / Toplam_n) * 100, 1),
    .groups = "drop"
  )

# 3 Degiskenli Lollipop Grafigi (Renkler R yerlesik renk isimleriyle)
ggplot(yas_sigara_yuzde, aes(x = factor(Yas_yil), y = Icen_Yuzde)) +
  # Dikey cubuklar (yuzdeyi gosterir)
  geom_segment(
    aes(xend = factor(Yas_yil), y = 0, yend = Icen_Yuzde),
    color = "slategray",
    linewidth = 1
  ) +
  # Noktalar (3.degisken, buyukluk ve renk o yastaki toplam kisi sayisini gosterir)
  geom_point(aes(size = Toplam_n, color = Toplam_n)) +
  # Noktalarin uzerine yuzde ve kesir bilgisini yazdiriyoruz
  geom_text(
    aes(label = paste0("%", Icen_Yuzde, "\n(", Icen_Sayisi, "/", Toplam_n, ")")),
    vjust = -0.9,
    size = 3.1,
    fontface = "bold",
    color = "black"
  ) +
  scale_color_gradient(low = "steelblue", high = "firebrick", name = "Grup Kisi Sayisi (n)") +
  scale_size_continuous(range = c(3, 9), name = "Grup Kisi Sayisi (n)") +
  scale_y_continuous(
    limits = c(0, max(yas_sigara_yuzde$Icen_Yuzde) + 12),
    labels = function(x) paste0("%", x)
  ) +
  labs(
    title = "Yas Gruplarina Gore Sigara Icme Orani (%) ve Grup Buyuklugu",
    subtitle = "Nokta buyuklugu ve renk tonu o yastaki toplam gozlem sayisini (n) temsil eder",
    x = "Yas (Yil)",
    y = "Sigara Icme Orani (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )

# Veride 12 ya??tan kucuk olup sigara icen cocuklarin gercekten sigara ictigine inanmiyorum.
# Cikan yuzdelik sonuclar iktisadi beklentilerimi karsilamadigi gibi imkanli gelmiyor.
# ya?? artt??k??a sigara i??me oraninin arttigini gozlemliyorum. se??im yanliligi olmamasi
# ve veriye zarar vermek istememem sebebiyle sigara icenlere hic dokunmayacagim.

# Environment temizligi
rm(yas_sigara_ozet,yas_sigara_yuzde)
write.csv(LungCapData_Clean, "LungCap_Clean.csv", row.names = FALSE)
