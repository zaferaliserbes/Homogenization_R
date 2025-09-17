############################################################
# 0. Kütüphaneler
############################################################
library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
library(climatol)

############################################################
# 1. Çalışma Dizini ve Dosya Yolları
############################################################
main_dir <- "C:/Users/Zafer/Desktop/makale/analiz/PP"
setwd(main_dir)
output_dir <- file.path(main_dir, "climatol_outputs")
if(!dir.exists(output_dir)) dir.create(output_dir)

############################################################
# 2. İstasyon Koordinat Verisi
############################################################
coord_data <- read_excel("Coordinate.xls", sheet = "Coord")

Coord_Okl <- coord_data %>%
  rename(X = longitude, Y = latitude, Z = height,
         Code = code, Name = station) %>%
  select(X, Y, Z, Code, Name) %>%
  as.data.frame()

# Çıktı (isteğe bağlı)
write_xlsx(Coord_Okl, "Coord_Okl_Formatted.xlsx")

############################################################
# 3. Yağış Verisi (Uzun → Geniş Formata)
############################################################
prep_data <- read_excel("veri-oklahoma.xlsx", sheet = "PP")

RR_Okl <- prep_data
RR_Okl_wide <- RR_Okl %>%
  mutate(Date = as.Date(paste(Year, Month, Day, sep = "-"))) %>%
  select(-Year, -Month, -Day) %>%
  pivot_longer(cols = -Date, names_to = "Station", values_to = "Value") %>%
  pivot_wider(names_from = "Date", values_from = "Value") %>%
  as.data.frame()

# İstasyon sırası (isteğe bağlı)
station_order <- c("Caddo","Canadian","Ellis","Muskogee","Love",
                   "Blaine","Garfield","Osage","McCurtain")
RR_Okl_wide <- RR_Okl_wide %>%
  slice(match(station_order, Station))

# Çıktı (isteğe bağlı)
write_xlsx(list("Orijinal" = RR_Okl, "Genis_Format" = RR_Okl_wide),
           "RR_Okl_Donusum.xlsx")

############################################################
# 4. Climatol için Girdi Dosyaları (.est ve .dat)
############################################################
write.table(Coord_Okl,
            file.path(output_dir, 'RR_1984-2024.est'),
            row.names = FALSE, col.names = FALSE, quote = FALSE)

RR_matrix <- RR_Okl %>%
  select(-Year, -Month, -Day) %>%
  as.matrix()

write(RR_matrix, file.path(output_dir, 'RR_1984-2024.dat'))

############################################################
# 5. Günlük → Aylık Veri Dönüşümü
############################################################
setwd(output_dir)
dd2m('RR', 1984, 2024, valm=1)

############################################################
# 6. Homojenlik Testi
############################################################
homogen('RR-m', 1984, 2024)

############################################################
# 7. İstatistiksel Analizler
############################################################
cat("\n=== Temel İstatistikler ===\n")
dahstat('RR-m', 1984, 2024)

cat("\n=== %40 Yüzdelik Analizi ===\n")
dahstat('RR-m', 1984, 2024, stat='q', prob=0.4)

cat("\n=== Trend Analizi ===\n")
trend_sonuclari <- dahstat('RR-m', 1984, 2024, stat='tnd')

cat("\n=== Homojenize Seriler ===\n")
seriler <- dahstat('RR-m', 1984, 2024, stat='series')

# Çıktı kaydet
write.csv(seriler, "RR-m_homojenize_seriler_1984-2024.csv", row.names = FALSE)
save(trend_sonuclari, file = "RR-m_trend_sonuclari.RData")

setwd(main_dir) # ana dizine dön

############################################################
# 8. Özet
############################################################
cat("\nİşlem tamamlandı ✅\n",
    "- Coord_Okl: istasyon koordinatları\n",
    "- RR_Okl: orijinal yağış verisi\n",
    "- RR_Okl_wide: geniş format\n",
    "- Climatol çıktıları: ", output_dir, "\n")
