# -----------------------------------------------------------------------------
# --- VERI TEMIZLIGI --- 
# -----------------------------------------------------------------------------

library(ggplot2,dplyr,readr)

df <- read_csv("LungCap.csv")
View(df)

# Verimdeki degiskenler birbiri ile kolere degiskenler, misal yas arttikca boy uzar
# sigara kullanimi boy iliskilidir.. gibi gibi, cinsiyet onemli bir belirleyici faktor keza.
# bu sebeple once litaraturu arastirmam ve ayri ayri uc deger temizligi yapmam gerekiyor.
# Misal boy 185 tek basina uc deger olmaz ancak 3 yasindaki bir cocuk icin oyledir.

# Veri setindeki her yas ve cinsiyet icin mevcut min ve max boy degerlerini gor
df %>%
  group_by(Cinsiyet, Yas_yil) %>%
  summarise(
    Gozlem_Sayisi = n(),
    Min_Boy = min(Boy_cm),
    Max_Boy = max(Boy_cm),
    .groups = "drop"
  ) %>%
  print(n = 40)
