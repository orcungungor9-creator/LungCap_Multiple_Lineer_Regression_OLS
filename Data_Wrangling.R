# -----------------------------------------------------------------------------
# --- FORMAT DEGISIKLIGI VE BOZULMA KONTROLLERI  ---
# -----------------------------------------------------------------------------

# Gerekli kutuphaneleri cagiriyorum.
library(dplyr)
library(readxl)
library(ggplot2)

# Veriyi programa aliyorum.
LungCap <- read_excel("LungCap.xls")
# Veriyi CSV formatinda calisma dizinine kaydediyorum
write.csv(LungCap, "LungCap.csv", row.names = FALSE)
# Ismini kisaltip programa csv halini aldim ki islemleri daha hizli halledeyim. 
df <- read.csv("LungCap.csv")

# Oncelikle degerleri karsilastirarak, csv donusturmede bozulma olmus mu onu kontrol edecegim.
# iki tablo ayni mi diye hassas sekilde karsilastiran komut "identical()" ogrendim.
if (identical(df, LungCap)) {
  print("Veri setinde bozulma yok.")
} else {
  print("Veri setleri ayni degil bozulma olmus.")
}
class(LungCap)
class(df)
# az once degiskenlerin turune baktim csvye gecerken yas degiskeni int formatina donusmus,
# ondan mi diye test edeyim hemen, ek olarak class esitligi de yapacaktim. 
df$Age..years. <- as.double(df$Age..years.)

if (identical(df, as.data.frame(LungCap))) {
  print("Veri setinde bozulma yok.")
} else {
  print("Veri setleri ayni degil bozulma olmus.")
}

# Tamam, sorunu bulamadik ama sorunun ne olmadigini bulduk. devam edelim. Yuvarlama hatasi
# olmus olabilir herhalde
all.equal(df, LungCap)

# Buradan sunu ogrendim ki bazen cevap gozumuzun onundedir.
names(df)
names(LungCap)


names(df) <- c(
  "Akciger_Kapasitesi",
  "Yas",
  "Boy",
  "Sigara",
  "Cinsiyet",
  "Sezaryen"
)

names(LungCap) <-  c(
  "Akciger_Kapasitesi",
  "Yas",
  "Boy",
  "Sigara",
  "Cinsiyet",
  "Sezaryen"
)

# Zafere ulastigimizi dusunuyorum.
if (identical(df, as.data.frame(LungCap))) {
  print("Veri setinde bozulma yok.")
} else {
  print("Veri setleri ayni degil bozulma olmus.")
}
# Bingo. 

# Format degisikligi sorunsuz oldu, simdi en kulfet kisma, veri temizlemeye geciyoruz.

rm(LungCap)
file.remove("LungCap.xls")





# -----------------------------------------------------------------------------
# --- VERI TEMIZLEME ---
# -----------------------------------------------------------------------------


summary(df)# Tanimlayici istatistiklerine bir goz gezdiriyorum, ardindan sektorun dinamikleri
# hakkinda biraz bilgi toplayacagim. 

# Kategorik degiskenlerde yazim tutarliligi var mi onu olceyim
table(df$Sigara, useNA = "ifany")    # Yazim farklari var mi, na mevcut mu? 
table(df$Cinsiyet, useNA = "ifany")  # (Na olmadigini biliyorum r gosteriyor.)
table(df$Sezaryen, useNA = "ifany")

df <- df %>%
  mutate(
    Sigara   = factor(trimws(tolower(Sigara)), levels = c("no", "yes")),        # Base lm komutunda, sorun cikmasin diye levelleri belirledim
    Cinsiyet = factor(trimws(tolower(Cinsiyet)), levels = c("female", "male")), # trimws karakterler arasinda bosluk varsa duzeltmeme yariyor.
    Sezaryen = factor(trimws(tolower(Sezaryen)), levels = c("no", "yes"))       # tolower tum harfleri kucuk harfe ceviriyor. 
  )

# eski dosyayi silip dosyayi kaydediyorum 
file.remove("LungCap.csv")
write.csv(df,"LungCap.csv", row.names = FALSE)

# Veriyi temizlemek ile veriye zarar vermek arasinda bir durumda kalmak istemiyorum,
# temizlemeye duplicate sutunlardan baslamak istiyorum 
# Sasirtici sekilde tekrarlayan veri olmadigini gordum, sorun yok devam. 
sum(duplicated(df))
View(duplicated(df))

# Simdi veride uc deger kontrolleri yapmak istiyorum, degiskenler arasi da yapacagim bu isi. 

# Ilk isim verilerin olcum duzeylerini degistirmek olacak, inc hesabi yapmaktansa cmden baslayacagim.
# Boy degiskenini inc biriminden santimetreye (cm) ceviriyoruz (1 inc = 2.54 cm)
df <- df %>%
  mutate(Boy = round(Boy * 2.54, 1))

# Simdi sutun isimlerini bir guncelleyelim
names(df) <- c(
  "Akciger_Kapasitesi_cc",
  "Yas",
  "Boy_cm",
  "Sigara_Kullanimi",
  "Cinsiyet",
  "Sezaryen_Dogdu"
)

# Simdi son bir kategorik degiskenleri turkcelestirelim. 
LungCap <- LungCap %>%
  mutate(
    Sigara_Kullanimi = case_when(
      trimws(tolower(Sigara_Kullanimi)) == "yes" ~ "Evet",
      trimws(tolower(Sigara_Kullanimi)) == "no"  ~ "Hay??r",
      TRUE ~ Sigara_Kullanimi
    ),
    Cinsiyet = case_when(
      trimws(tolower(Cinsiyet)) == "female" ~ "Kad??n",
      trimws(tolower(Cinsiyet)) == "male"   ~ "Erkek",
      TRUE ~ Cinsiyet
    ),
    Sezaryen_Dogdu = case_when(
      trimws(tolower(Sezaryen_Dogdu)) == "yes" ~ "Evet",
      trimws(tolower(Sezaryen_Dogdu)) == "no"  ~ "Hay??r",
      TRUE ~ Sezaryen_Dogdu
    )
  )

# Ex dosyayi siliyorum, ardindan yeniden kaydediyorum guncel halini.
# son bir uc deger temizligi kaldi.
file.remove("LungCap.csv")
write.csv(LungCap, "LungCap.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# Ilk olarak dosya formati ve tablo yapisini degistirip verimi guzelce temizlemeye hazirladim.
# Sonraki scriptte veri temizligi yaparak analize baslayacagim.
               