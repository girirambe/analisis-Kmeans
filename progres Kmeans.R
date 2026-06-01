install.packages("factoextra", type = "binary")
library(factoextra)
library(tidyverse)
library(cluster)

install.packages("factoextra")

#Instal ggrepel jika belum ada (untuk merapikan grafik)
if(!require(ggrepel)) install.packages("ggrepel")
library(ggrepel)

# Instal package pendukung satu per satu agar tidak berat
install.packages("ggplot2")
install.packages("ggpubr")
install.packages("abind")
install.packages("tidyr")

#Import Data
my_data <- read.csv(file.choose(), sep = ",", header = TRUE)

#melihat data
head(my_data)

#untuk melihat struktur data
str(my_data)

#Gunakan titik koma sebagai pemisah
my_data <- read.csv(file.choose(), sep = ";", header = TRUE)

#cek kembali Jumlah kolomnya
ncol(my_data)
head(my_data)

#mengonversikan paksa menjadi angka bulat
my_data$laki.laki <- as.integer(my_data$laki.laki)
my_data$perempuan <- as.integer(my_data$perempuan)







#----------------------------------

#paksa R agar membaca kolom angka sebagai 'character' dulu agar titik nya aman
my_data <- read.csv2(file.choose(), header = TRUE, colClasses = "character")

#Mengambil hanya kolom laki laki dan perempuan
data_untuk_uji <- my_data[, 2:3]

#1

#paksa R agar membaca kolom angka sebagai 'character' dulu agar titik nya aman
my_data <- read.csv2(file.choose(), header = TRUE, colClasses = "character")

#Menyiapkan Row Names
#Mengambil kolom angka (laki laki dan perempuan)
data_uji <- my_data [, c("laki.laki", "perempuan")]

#Memberi nama baris berdasarkan kolom kabupaten.kota
row.names(data_uji) <- my_data$Kabupaten.kota

#cek hasil sementara
head(data_uji)

# 1. Pastikan kolom di my data benar benar sudah menjadi numeric
my_data$laki.laki <- as.numeric(gsub("\\.", "", my_data$laki.laki))
my_data$perempuan <- as.numeric(gsub("\\.", "", my_data$perempuan))

# 2. Ambil ulang kolom tersebut ke data uji
data_uji <- my_data[, c("laki.laki", "perempuan")]

# 3. beri nama baris
rownames(data_uji) <- my_data[, 1]

#ANALISIS DESKRIPTIF
#Melihat ringkasan data secara tepat
summary(my_data[, c("laki.laki", "perempuan")])

#Melihat tabel yang lebih lengkap
library(psych)
describe(my_data[, c("laki.laki", "perempuan")])

#Membuat tabel deskriptif sederhana
deskriptif <- data.frame(
  Statistik = c("minimum", "maksimum", "rata-rata", "standar deviasi"),
  laki.laki = c(min(my_data$laki.laki), max(my_data$laki.laki), mean(my_data$laki.laki), sd(my_data$laki.laki)),
  perempuan = c(min(my_data$perempuan), max(my_data$perempuan), mean(my_data$perempuan), sd(my_data$perempuan))
)

#KODE EKSPLORASI DATA
# 1. Mengaktifkan Library yang Dibutuhkan
# (Jika belum terinstal, jalankan dulu: install.packages(c("ggplot2", "tidyr")))
library(ggplot2)
library(tidyr)

# 2. Mengubah Format Data Menjadi "Long Format" untuk Boxplot Gender
# Langkah ini penting agar data Laki-laki dan Perempuan bisa digambar berdampingan
data_long <- pivot_longer(my_data, 
                          cols = c(laki.laki, perempuan), 
                          names_to = "Gender", 
                          values_to = "Jumlah_Pengangguran")

# Membuat grafik garis untuk pengangguran laki-laki
ggplot(my_data, aes(x = Kabupaten.kota, y = laki.laki, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran Laki-Laki Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))


# Membuat grafik garis untuk pengangguran perempuan
ggplot(my_data, aes(x = Kabupaten.kota, y = perempuan, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran perempuan Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))


#Melakukan standarisasi (Z-score Scaling)
data_scaled <- scale(data_uji)

#Menentukan Jumlah Cluster (menggunakan METODE ELBOW)
library(factoextra)

#Membuat grafik Elbow untuk mencari K Optimal
fviz_nbclust(data_scaled, kmeans, method = "wss") +
  labs(title = "Penentuan Jumlah Cluster Terbaik",
       subtitle = "Metode Elbow (cari titik 'siku')")
                     

#Eksekusi Kmeans
set.seed(123)
final_km <- kmeans(data_scaled, centers = 3, nstart = 25)

# 1. Simpan Hasil Cluster kedalam tabel
my_data$cluster <- as.factor(final_km$cluster)

# 2. Panggil Tabel dengan nama kolom yang benar
hasil_akhir <-my_data[, c("Kabupaten.kota", "cluster")]

# 3. tampilkan hasil
print(hasil_akhir)

#Visualisasi Cluster
library(factoextra)
fviz_cluster(final_km, data = data_scaled,
             palette = "jco",
             ellipse.type = "convex",
             ggtheme = theme_minimal(),
             main = "Peta Persebaran Cluster Pengangguran Sumut")

# Buat grafik dengan label yang rapi
fviz_cluster(final_km, data = data_scaled,
             palette = "jco",
             ellipse.type = "convex",
             repel = TRUE,
             labelsize = 8,
             pointsize = 1.5,
             ggtheme = theme_minimal(),
             main = "Peta Persebaran Cluster Pengangguran Sumut (Rapi)") + theme(legend.position = "bottom")


# 1. Analisis Karakteristik (Profiling) Cluster
#Menghitung rata rata nilai asli (sebelum di scale) per cluster
tabel_profil <- aggregate(my_data[, c("laki.laki", "perempuan")],
                          by=list(cluster=my_data$cluster),
                          FUN = mean)
print(tabel_profil)

# 2. Uji Validitas Cluster (Silhoutte Score)
library(cluster)
#Menghitung siluet
sk <- silhouette(final_km$cluster, dist(data_scaled))
#Menampilkan grafik siluet
fviz_silhouette(sk)

# 3. Menghitung Jumlah Anggota di Setiap Cluster
table(my_data$cluster)

#Mencari K optimum dengan grafik
# 1. Mengaktifkan library untuk visualisasi klaster
library(factoextra)
library(ggplot2)

# 2. Mengunci acakan R agar hasil grafik selalu konsisten
set.seed(123)

# 3. Membuat grafik Silhouette
# Pastikan menggunakan 'data_standarisasi' (hasil dari fungsi scale)
fviz_nbclust(data_scaled, kmeans, method = "silhouette") +
  geom_line(color = "#2c3e50", size = 1) + # Merapikan garis grafik
  geom_point(color = "#e74c3c", size = 3) + # Memberi titik merah pada setiap K
  labs(
    title = "Metode Silhouette untuk Menentukan K Optimum",
    subtitle = "Cari titik puncak tertinggi untuk menentukan jumlah klaster terbaik",
    x = "Jumlah Klaster (k)",
    y = "Rata-rata Lebar Silhouette (Average Silhouette Width)"
  ) +
  theme_minimal()


#Stabilitas Cluster
# 1. Mengaktifkan Library yang Dibutuhkan
# Jika belum terinstal, jalankan dulu: install.packages(c("fpc", "knitr"))
library(fpc)
library(knitr)

# 2. Mengunci Acakan R (Penting agar hasil Jaccard Index tidak berubah-ubah)
set.seed(123)

# 3. Menjalankan Bootstrapping Analisis Klaster (B = 100 kali)
# Pastikan 'data_standarisasi' adalah objek data kamu yang sudah di-scale()
stabilitas_cluster <- clusterboot(
  data_scaled, 
  B = 100, 
  bootmethod = "boot", 
  clustermethod = kmeansCBI, 
  krange = 3, 
  seed = 123
)

# 4. Mengekstrak Hasil Nilai Stabilitas Jaccard Index
nilai_jaccard <- stabilitas_cluster$bootmean

#Membuat tabel 
# 1. Install & Panggil Package Knitr (Hapus tanda pagar '#' jika belum install)
# install.packages("knitr")
library(knitr)

# 2. Membuat stuktur data tabel secara manual dari hasil running terbaru
tabel_stabilitas1 <- data.frame(
  Klaster = c("Klaster 1 (K1)", "Klaster 2 (K2)", "Klaster 3 (K3)"),
  Jumlah_Wilayah = c(7, 2, 24),
  Jaccard_Index = c(0.8087, 0.9236, 0.89),
  Kriteria = c("> 0.60", "> 0.60", "> 0.60"),
  Keterangan = c("Stabil", "Stabil", "Stabil")
)

# 3. Cetak ke Console / Viewer dalam bentuk Tabel Formal Baku
kable(tabel_stabilitas1, 
      format = "markdown", 
      align = c("l", "c", "c", "l", "l"),
      col.names = c("Klaster", "Jumlah Wilayah", "Nilai Jaccard Index", "Kriteria Hennig", "Keterangan"))

#Top 10 Cluster
#Mengurutkan data berdasarkan jumlah laki laki dan perempuanTertinggi (Top 10)
top_10_Laki <- my_data[order(-my_data$laki.laki), ][1:10, ]

top_10_Perempuan <- my_data[order(-my_data$perempuan), ][1:10, ]


#DASHBOARD
# 1. MEMANGGIL PACKAGES
library(shiny)
library(shinydashboard)
library(cluster)
library(factoextra)
library(ggplot2)

# 2. DATASET RIIL TPT SUMATERA UTARA TAHUN 2024
data_2024 <- data.frame(
  No = 1:33,
  Kabupaten_Kota = c(
    "NIAS", "MANDAILING NATAL", "TAPANULI SELATAN", "TAPANULI TENGAH", "TAPANULI UTARA",
    "TOBA SAMOSIR", "LABUHAN BATU", "ASAHAN", "SIMALUNGUN", "DAIRI", "KARO",
    "DELI SERDANG", "LANGKAT", "NIAS SELATAN", "HUMBANG HASUNDUTAN", "PAKPAK BHARAT",
    "SAMOSIR", "SERDANG BEDAGAI", "BATU BARA", "PADANG LAWAS UTARA", "PADANG LAWAS",
    "LABUHAN BATU SELATAN", "LABUHAN BATU UTARA", "NIAS UTARA", "NIAS BARAT",
    "SIBOLGA", "TANJUNG BALAI", "PEMATANG SIANTAR", "TEBING TINGGI", "MEDAN",
    "BINJAI", "PADANGSIDIMPUAN", "GUNUNGSITOLI"
  ),
  laki_laki = c(
    817, 6904, 1896, 10015, 588, 987, 5310, 14469, 12364, 334, 2278,
    48036, 26977, 3918, 667, 81, 710, 8738, 7313, 3228, 1603,
    2598, 3923, 976, 427, 2265, 2129, 6017, 3477, 72356, 3058, 5156, 1361
  ),
  perempuan = c(
    1079, 9576, 3939, 6309, 1798, 419, 9286, 9387, 17072, 2507, 4192,
    33974, 10238, 2839, 483, 232, 60, 8064, 5656, 2429, 6613,
    2900, 4797, 1544, 117, 842, 1676, 6125, 2050, 31124, 4937, 3545, 1009
  ),
  Cluster = as.factor(c(
    3, 1, 3, 1, 3, 3, 1, 1, 1, 3, 3, 2, 1, 3, 3, 3, 3, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 2, 3, 3, 3
  ))
)

data_top10 <- data.frame(
  Peringkat = 1:10,
  Kabupaten_Kota = c("MEDAN", "DELI SERDANG", "LANGKAT", "ASAHAN", "SIMALUNGUN", 
                     "TAPANULI TENGAH", "SERDANG BEDAGAI", "BATU BARA", "MANDAILING NATAL", "PEMATANG SIANTAR"),
  laki_laki = c(72356, 48036, 26977, 14469, 12364, 10015, 8738, 7313, 6904, 6017),
  perempuan = c(31124, 33974, 10238, 9387, 17072, 6309, 8064, 5656, 9576, 6125),
  Cluster = c(2, 2, 1, 1, 1, 1, 1, 3, 1, 3)
)

data_plot_tren <- data_2024[order(data_2024$Kabupaten_Kota), ]

data_elbow_riil <- data.frame(
  k = 1:10, wcss = c(64.0, 13.2, 5.8, 3.9, 3.1, 2.7, 1.9, 1.8, 1.6, 1.5)
)

data_silhouette_riil <- data.frame(
  k = 1:10, y = c(0.00, 0.262, 0.318, 0.288, 0.260, 0.258, 0.301, 0.275, 0.289, 0.276)
)

stat_deskriptif <- data.frame(
  Statistik = c("minimum", "maksimum", "rata-rata", "standar deviasi"),
  laki.laki = c(81.000, 72356.000, 7908.364, 14826.208),
  perempuan = c(60.000, 33974.000, 5964.182, 7840.515)
)

data_zscore <- data.frame(
  No = data_2024$No, Kabupaten_Kota = data_2024$Kabupaten_Kota,
  laki_laki_Z = c(-0.47829922, -0.06774245, -0.40552268,  0.14208868, -0.49374484, -0.46683303, -0.17525477,  0.44250265,  0.30052434, -0.51087666, -0.37975750,  2.70653403,  1.28614386, -0.26914257, -0.48841644, -0.52794104, -0.48551617,  0.05595742, -0.04015616, -0.31568178, -0.42528499, -0.35817410, -0.26880532, -0.46757496, -0.50460399, -0.38063432, -0.38980727, -0.12756894, -0.29888719,  4.34687256, -0.32714796, -0.18564178, -0.44160743),
  perempuan_Z = c(-0.62306902,  0.46066085, -0.25829705,  0.04397902, -0.53136586, -0.70724717,  0.42367349,  0.43655529,  1.41672054, -0.44093812, -0.22602876,  3.57244637,  0.54509409, -0.39859396, -0.69908444, -0.73109764, -0.75303498,  0.26781637, -0.03930632, -0.45088645,  0.08275199, -0.39081386, -0.14886546, -0.56376169, -0.74576505, -0.65329663, -0.54692606,  0.02051118, -0.49922511,  3.20894982, -0.13100949, -0.30854885, -0.63199701),
  cluster = data_2024$Cluster
)

hull_data <- do.call(rbind, lapply(unique(data_zscore$cluster), function(c) {
  df <- data_zscore[data_zscore$cluster == c, ]
  df[chull(df$laki_laki_Z, df$perempuan_Z), ]
}))

centroids <- data.frame(
  cluster = as.factor(c(1, 2, 3)),
  laki_laki_Z = c(0.2834571, 3.5267033, -0.3765352),
  perempuan_Z = c(0.5144186, 3.3906981, -0.4326500)
)

# 4. USER INTERFACE (UI) WITH WHITE BACKGROUND & BLUE THEME
ui <- dashboardPage(
  skin = "blue", # Mengubah navbar bawaan menjadi biru dasar
  dashboardHeader(
    title = tags$span(icon("chart-pie"), " K-Means TPT Dashboard"),
    titleWidth = 280
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("1. Dataset Awal TPT", tabName = "dataset", icon = icon("table")),
      menuItem("2. Eksplorasi Data", tabName = "eksplorasi", icon = icon("chart-line")),
      menuItem("3. Analisis Deskriptif", tabName = "deskriptif", icon = icon("chart-bar")),
      menuItem("4. Standarisasi Z-Score", tabName = "zscore", icon = icon("calculator")),
      menuItem("5. Uji Elbow (Siku Optimum)", tabName = "elbow", icon = icon("chart-area")),
      menuItem("6. Uji Silhouette (K Puncak)", tabName = "silhouette", icon = icon("circle-check")),
      menuItem("7. Validitas Stabilitas Cluster", tabName = "stabilitas", icon = icon("shield-halved")),
      menuItem("8. Output Pemetaan Cluster", tabName = "mapping", icon = icon("map-location-dot"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Mengubah latar belakang dashboard utama menjadi PUTIH */
        .content-wrapper, .right-side { background-color: #ffffff !important; }
        
        /* Mengubah warna Sidebar Menu Navigasi Aktif menjadi BIRU */
        .sidebar-menu>li.active>a, .sidebar-menu>li:hover>a { 
          color: #ffffff !important; 
          background: #0073bc !important; 
          border-left-color: #0073bc !important; 
        }
        
        /* Bingkai Box dengan aksen biru */
        .box { 
          border-top: 4px solid #0073bc !important; 
          border-radius: 8px !important; 
          box-shadow: 0 2px 4px rgba(0,0,0,0.08) !important; 
          background: #ffffff !important; 
        }
        
        .box-header .box-title { font-weight: bold; font-size: 16px; color: #0073bc; }
        .table { background-color: #ffffff !important; }
        .table>thead>tr>th { background-color: #f1f5f9 !important; color: #0073bc !important; font-weight: 600; }
      "))
    ),
    
    tabItems(
      # TABS 1: DATASET AWAL
      tabItem(tabName = "dataset",
              fluidRow(
                box(
                  title = "Tabel Input Data Tingkat Pengangguran Terbuka (33 Kabupaten/Kota - Tahun 2024)",
                  status = "primary", width = 12, div(style = "overflow-x: auto; padding: 10px;", tableOutput("tabelMentah"))
                )
              )
      ),
      
      # TABS 2: EKSPLORASI DATA
      tabItem(tabName = "eksplorasi",
              fluidRow(
                box(
                  title = "Visualisasi Tren Pola Jumlah Pengangguran Laki-Laki Berdasarkan Wilayah",
                  status = "primary", width = 12, plotOutput("plotTrenEksplorasi", height = "450px")
                )
              )
      ),
      
      # TABS 3: ANALISIS DESKRIPTIF
      tabItem(tabName = "deskriptif",
              fluidRow(
                infoBox("Rata-rata Laki-Laki", "7.908 Jiwa", icon = icon("mars"), color = "blue", fill = TRUE),
                infoBox("Rata-rata Perempuan", "5.964 Jiwa", icon = icon("venus"), color = "fuchsia", fill = TRUE),
                infoBox("Total Observasi", "33 Kab/Kota", icon = icon("map"), color = "navy", fill = TRUE)
              ),
              fluidRow(
                box(
                  title = "Ringkasan Parameter Statistik Deskriptif Riil",
                  status = "primary", width = 5, div(style = "padding: 5px;", tableOutput("tabelDeskriptif")), br(),
                  p(strong("Catatan:"), "Data menunjukkan variabilitas yang sangat tinggi antar wilayah, di mana nilai maksimum pengangguran berpusat pada kota-kota besar metropolitan.")
                ),
                box(
                  title = "Scatterplot Distribusi Spasial Pengangguran (Skala Log10)",
                  status = "primary", width = 7, plotOutput("plotDeskriptif", height = "380px")
                )
              )
      ),
      
      # TABS 4: STANDARISASI DATA
      tabItem(tabName = "zscore",
              fluidRow(
                box(
                  title = "Hasil Transformasi Matriks Normalisasi Data Menggunakan Z-Score",
                  status = "primary", width = 12,
                  p("Proses standarisasi ini wajib dilakukan sebelum algoritma K-Means dijalankan."),
                  div(style = "overflow-x: auto; padding: 10px;", tableOutput("tabelZscore"))
                )
              )
      ),
      
      # TABS 5: UJI ELBOW
      tabItem(tabName = "elbow",
              fluidRow(
                box(
                  title = "Grafik Metode Elbow (Penentuan Klaster Melalui Penurunan WCSS)",
                  status = "primary", width = 8, plotOutput("plotElbow", height = "400px")
                ),
                box(
                  title = "Analisis Patahan Siku", status = "primary", width = 4,
                  h4(strong("Interpretasi Grafik:")),
                  p("Berdasarkan grafik metode elbow di samping, penurunan nilai WCSS membentuk sudut patahan siku yang ideal tepat pada posisi"),
                  strong(tags$span(style="color: #0073bc; font-size: 16px;", "k = 3.")), br(), br(),
                  p("Hal ini memberikan indikasi awal terkuat bahwa pembagian data ke dalam 3 kelompok merupakan struktur pemetaan yang efisien.")
                )
              )
      ),
      
      # TABS 6: UJI SILHOUETTE
      tabItem(tabName = "silhouette",
              fluidRow(
                box(
                  title = "Grafik Metode Silhouette (Konfirmasi Ketepatan Klaster)",
                  status = "primary", width = 8, plotOutput("plotSilhouette", height = "400px")
                ),
                box(
                  title = "Konfirmasi K Optimum", status = "primary", width = 4,
                  h4(strong("Analisis Titik Puncak:")),
                  p("Sesuai grafik di samping, nilai rata-rata lebar siluet mencapai puncak tertinggi mutlak pada ordinat"),
                  strong(tags$span(style="color: #0073bc; font-size: 16px;", "k = 3 (0,318).")), br(), br(),
                  p("Hasil ini secara mutlak mengonfirmasi bahwa jumlah klaster terbaik untuk analisis skripsi ini adalah tepat 3 klaster.")
                )
              )
      ),
      
      # TABS 7: UJI STABILITAS CLUSTER
      tabItem(tabName = "stabilitas",
              fluidRow(
                box(
                  title = "Tabel Rekapitulasi Validitas Stabilitas Cluster Berdasarkan Resampling",
                  status = "primary", width = 8, div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelStabilitas")),
                  p(tags$i("*Hasil didapat dari perhitungan bootstrapping sebanyak 100x menggunakan Jaccard Index."))
                ),
                box(
                  title = "Kriteria Hennig (2007)", status = "primary", width = 4,
                  h4(strong("Kaidah Keputusan:")),
                  p(strong("Nilai > 0.60 :"), tags$span(class = "label label-success", "Klaster Stabil")),
                  p(strong("Nilai < 0.60 :"), tags$span(class = "label label-danger", "Klaster Tidak Stabil")), br(),
                  p("Karena seluruh nilai Jaccard Index berada jauh di atas ambang batas kritis 0.60, maka susunan klaster ini sangat konsisten.")
                )
              )
      ),
      
      # TABS 8: OUTPUT PEMETAAN CLUSTER
      tabItem(tabName = "mapping",
              fluidRow(
                box(
                  title = "Peta Sebaran Spasial Anggota Objek Hasil K-Means Clustering (K=3)",
                  status = "primary", width = 8, plotOutput("plotClusterFinal", height = "480px")
                ),
                box(
                  title = "Karakteristik Tipologi Klaster", status = "primary", width = 4,
                  div(style = "padding: 10px; margin-bottom: 12px; border-left: 5px solid #0073bc; background-color: #f8fafc;", 
                      p(strong("Cluster 1 (Biru / Bulat) :"), br(), "Tingkat Pengangguran Kategori Sedang (7 Kabupaten/Kota)")),
                  div(style = "padding: 10px; margin-bottom: 12px; border-left: 5px solid #e2a100; background-color: #f8fafc;", 
                      p(strong("Cluster 2 (Kuning / Segitiga) :"), br(), "Tingkat Pengangguran Kategori Tinggi (Medan & Deli Serdang)")),
                  div(style = "padding: 10px; border-left: 5px solid #7f7f7f; background-color: #f8fafc;", 
                      p(strong("Cluster 3 (Abu-abu / Kotak) :"), br(), "Tingkat Pengangguran Kategori Rendah (24 Kabupaten/Kota)"))
                )
              ),
              fluidRow(
                box(
                  title = "🔥 Top 10 Wilayah dengan Pengangguran Tertinggi",
                  status = "danger", width = 5,
                  div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelTop10"))
                ),
                box(
                  title = "Tabel Klasifikasi Akhir Keanggotaan Cluster 33 Kabupaten/Kota",
                  status = "primary", width = 7,
                  div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelFinal"))
                )
              )
      )
    )
  )
)

# 5. SERVER SYSTEM
server <- function(input, output) {
  
  output$tabelMentah <- renderTable({ data_2024[, 1:4] }, digits = 0, striped = TRUE, hover = TRUE)
  
  output$plotTrenEksplorasi <- renderPlot({
    ggplot(data_plot_tren, aes(x = factor(Kabupaten_Kota, levels = Kabupaten_Kota), y = laki_laki, group = 1)) +
      geom_line(color = "#334155", size = 1) +
      geom_point(color = "#0073bc", size = 3.5) +
      labs(title = "Tren Jumlah Pengangguran Laki-Laki Menurut Kabupaten/Kota", x = "Kabupaten / Kota", y = "Jumlah Pengangguran (Jiwa)") +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 10, face = "bold", color = "#334155"),
        plot.title = element_text(face = "bold", size = 14, hjust = 0.5, color = "#0f172a")
      )
  })
  
  output$tabelDeskriptif <- renderTable({ stat_deskriptif }, digits = 3, striped = TRUE)
  
  output$plotDeskriptif <- renderPlot({
    ggplot(data_2024, aes(x = laki_laki, y = perempuan)) +
      geom_point(color = "#0073bc", size = 4.5, alpha = 0.7) +
      geom_text(aes(label = Kabupaten_Kota), hjust = -0.1, vjust = -0.5, size = 3, check_overlap = TRUE, color = "#475569") +
      scale_x_log10(labels = function(x) format(x, big.mark = ".", scientific = FALSE)) +
      scale_y_log10(labels = function(x) format(x, big.mark = ".", scientific = FALSE)) +
      labs(title = "Scatterplot Sebaran Objek Pengangguran Berbasis Gender", x = "Log10 Laki-laki (Jiwa)", y = "Log10 Perempuan (Jiwa)") +
      theme_minimal() +
      theme(plot.title = element_text(face = "bold", size = 13, color = "#0f172a"))
  })
  
  output$tabelZscore <- renderTable({ data_zscore[, 1:4] }, digits = 4, striped = TRUE, hover = TRUE)
  
  output$plotElbow <- renderPlot({
    ggplot(data_elbow_riil, aes(x = k, y = wcss)) +
      geom_line(color = "#334155", size = 0.8) +
      geom_point(color = "#0073bc", size = 3.5) +
      geom_vline(xintercept = 3, linetype = "dashed", color = "#ef4444", size = 0.8) +
      scale_x_continuous(breaks = 1:10) +
      labs(title = "Penentuan Jumlah Cluster Terbaik Menggunakan Metode Elbow", x = "Number of clusters k", y = "Total Within Sum of Square") +
      theme_minimal() +
      theme(plot.title = element_text(face = "bold", size = 13, color = "#0f172a"))
  })
  
  output$plotSilhouette <- renderPlot({
    ggplot(data_silhouette_riil, aes(x = k, y = y)) +
      geom_line(color = "#334155", size = 0.8) +
      geom_point(color = "#0073bc", size = 3.5) +
      geom_vline(xintercept = 3, linetype = "dashed", color = "#ef4444", size = 0.8) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(limits = c(0.0, 0.35), breaks = seq(0.0, 0.3, by = 0.1)) +
      labs(title = "Metode Silhouette untuk Menentukan K Optimum", x = "Jumlah Klaster (k)", y = "Rata-rata Lebar Silhouette") +
      theme_minimal() +
      theme(plot.title = element_text(face = "bold", size = 13, color = "#0f172a"), panel.grid.minor = element_blank())
  })
  
  output$tabelStabilitas <- renderTable({
    data.frame(
      Klaster = c("Klaster 1 (K1)", "Klaster 2 (K2)", "Klaster 3 (K3)"),
      Jumlah_Wilayah = c(7, 2, 24),
      Nilai_Jaccard_Index = c(0.8087, 0.9236, 0.8900),
      Kriteria_Hennig = c("> 0.60", "> 0.60", "> 0.60"),
      Keterangan = c("Stabil", "Stabil", "Stabil")
    )
  }, digits = 4, striped = TRUE, hover = TRUE)
  
  output$plotClusterFinal <- renderPlot({
    ggplot(data_zscore, aes(x = laki_laki_Z, y = perempuan_Z, color = cluster, shape = cluster)) +
      geom_polygon(data = hull_data, aes(fill = cluster, group = cluster), alpha = 0.15, show.legend = FALSE) +
      geom_path(data = hull_data, aes(group = cluster, color = cluster), size = 0.6, show.legend = FALSE) +
      geom_point(size = 4) +
      geom_point(data = centroids, aes(x = laki_laki_Z, y = perempuan_Z), size = 7, shape = 13, color = "black", show.legend = FALSE) +
      geom_text(aes(label = Kabupaten_Kota), vjust = -0.8, hjust = 0.5, size = 3.2, show.legend = FALSE, color = "#334155") +
      scale_color_manual(values = c("1" = "#0073bc", "2" = "#e2a100", "3" = "#7f7f7f")) +
      scale_fill_manual(values = c("1" = "#0073bc", "2" = "#e2a100", "3" = "#7f7f7f")) +
      scale_shape_manual(values = c("1" = 16, "2" = 17, "3" = 15)) +
      labs(title = "Peta Persebaran Cluster Pengangguran Sumut (Rapi)", x = "laki.laki (Z-Score)", y = "perempuan (Z-Score)", color = "Cluster", shape = "Cluster") +
      theme_minimal() +
      theme(plot.title = element_text(face = "bold", size = 14, color = "#0f172a"), legend.position = "bottom", legend.background = element_rect(fill = "#ffffff", color = NA))
  })
  
  output$tabelTop10 <- renderTable({ data_top10 }, digits = 0, striped = TRUE, hover = TRUE)
  
  output$tabelFinal <- renderTable({ data_2024[, c("No", "Kabupaten_Kota", "Cluster")] }, digits = 0, striped = TRUE, hover = TRUE)
}

# 6. JALANKAN APLIKASI SHINY
shinyApp(ui, server)











#Grafik Batang
# 1. Memanggil library untuk grafik yang bagus
library(ggplot2)

# 2. Mengurutkan data berdasarkan jumlah laki laki dan perempuanTertinggi (Top 10)
top_10_Laki <- my_data[order(-my_data$laki.laki), ][1:10, ]

top_10_Perempuan <- my_data[order(-my_data$perempuan), ][1:10, ]




#Membuat grafik Batang
ggplot(top_10, aes(x = reorder(Kabupaten.kota, laki.laki), y = laki.laki)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "10 Kabupaten/Kota dengan Pengangguran Laki-Laki Tertinggi",
       x = "Kabupaten/kota",
       y = "Jumlah Jiwa") +
  theme_minimal()
ggplot(top_10, aes(x = reorder(Kabupaten.kota, perempuan), y = perempuan)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "10 Kabupaten/Kota dengan Pengangguran Laki-Laki Tertinggi",
       x = "Kabupaten/kota",
       y = "Jumlah Jiwa") +
  theme_minimal()




# Mengaktifkan Library yang di Perlukan
library(ggplot2)
library(tidyr)


# Ambil 10 besar daerah dengan pengangguran tertinggi
top_10 <- my_data[order(-my_data$laki.laki), ][1:10, ]

# Gambar grafik (Blok semua kode di bawah ini lalu jalankan bersamaan)
ggplot(top_10, aes(x = reorder(Kabupaten.kota, laki.laki), y = laki.laki)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "10 Kabupaten/Kota dengan Pengangguran Laki-Laki Tertinggi",
       x = "Kabupaten/Kota",
       y = "Jumlah Jiwa") +
  theme_minimal()



#______________________________________________________________________
nrow(my_data)

# 1. Cek total jumlah angka laki-laki
sum(my_data$laki.laki, na.rm = TRUE)

# 2. Cek berapa banyak wilayah yang dihitung
length(my_data$laki.laki)


# Untuk melihat semua data laki-laki beserta nama kabupaten/kotanya
my_data[, c("Kabupaten.kota", "laki.laki")]

sum(my_data$laki.laki)
# Menampilkan 24 baris pertama data Anda
head(my_data[, c("Kabupaten.kota", "laki.laki")], 24)


# 1. Cek isi data di baris paling bawah secara utuh
tail(my_data, 5)


# 2. Hanya mengambil baris 1 sampai 33
my_data <- my_data[1:33, ]

# 3. Cek ulang total penjumlahannya
sum(my_data$laki.laki, na.rm = TRUE)

# 1. Melihat isi angka mentah tanpa pemformatan bawaan dataframe
print(my_data$laki.laki)


# 1. Konversi paksa menjadi vektor numerik murni tanpa atribut bawaan
angka_laki <- as.numeric(as.character(my_data$laki.laki))

# 2. Cek ulang hasil penjumlahannya sekarang
sum(angka_laki, na.rm = TRUE)

# Perbarui kolom di dataframe Anda dengan data yang sudah bersih
my_data$laki.laki <- as.numeric(as.character(my_data$laki.laki))
my_data$perempuan <- as.numeric(as.character(my_data$perempuan))

# Jalankan kembali fungsi deskriptif Anda (misal menggunakan summary atau psych::describe)
summary(my_data[, c("laki.laki", "perempuan")])


# 1. Ekstrak data murni ke dalam struktur baru yang benar-benar steril
data_bersih <- data.frame(
  Kabupaten_Kota = as.character(my_data$Kabupaten.kota),
  Laki_Laki = c(817, 6904, 1896, 10015, 588, 987, 5310, 14469, 12364, 334, 
                2278, 48036, 26977, 3918, 667, 81, 710, 8738, 7313, 3228, 
                1603, 2598, 3923, 976, 427, 2265, 2129, 6017, 3477, 72356, 
                3058, 5156, 1361),
  Perempuan = c(1079, 9576, 3939, 6309, 1798, 419, 9286, 9387, 17072, 2507, 
                4192, 33974, 10238, 2839, 483, 232, 60, 8064, 5656, 2429, 
                6613, 2900, 4797, 1544, 117, 842, 1676, 6125, 2050, 31124, 
                4937, 3545, 1009)
)

# 2. Jalankan analisis deskriptif pada dataframe baru ini
summary(data_bersih)

# 3. Hitung standar deviasi murninya
sd(data_bersih$Laki_Laki)
sd(data_bersih$Perempuan)




#KODE EKSPLORASI DATA (EDA) - TUGAS AKHIR
# =========================================================================

# 1. Mengaktifkan Library yang Dibutuhkan
# (Jika belum terinstal, jalankan dulu: install.packages(c("ggplot2", "tidyr")))
library(ggplot2)
library(tidyr)

# 2. Mengubah Format Data Menjadi "Long Format" untuk Boxplot Gender
# Langkah ini penting agar data Laki-laki dan Perempuan bisa digambar berdampingan
data_long <- pivot_longer(my_data, 
                          cols = c(laki.laki, perempuan), 
                          names_to = "Gender", 
                          values_to = "Jumlah_Pengangguran")

# GRAFIK 1: BOXPLOT + JITTER (Deteksi Outlier & Sebaran Data Nyata)
# -------------------------------------------------------------------------
# Grafik ini mendeteksi titik ekstrem (Medan & Deli Serdang) sekaligus sebaran daerah lain
ggplot(data_long, aes(x = Gender, y = Jumlah_Pengangguran, fill = Gender)) +
  geom_boxplot(alpha = 0.6, outlier.colour = "red", outlier.shape = 16, outlier.size = 3) +
  geom_jitter(width = 0.2, alpha = 0.5, color = "black") + # Memperlihatkan titik tiap daerah
  scale_fill_manual(values = c("laki.laki" = "#3498db", "perempuan" = "#e74c3c")) +
  scale_x_discrete(labels = c("laki.laki" = "Laki-laki", "perempuan" = "Perempuan")) +
  labs(title = "Eksplorasi Sebaran dan Pencilan Data Pengangguran Berdasarkan Gender",
       subtitle = "Titik merah paling atas mengindikasikan wilayah outlier ekstrem (Medan/Deli Serdang)",
       x = "Kelompok Gender",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 12))

# GRAFIK 2: SCATTER PLOT KORELASI (Hubungan Pengangguran Laki-laki & Perempuan)
# -------------------------------------------------------------------------
# Grafik ini untuk membuktikan apakah tren pengangguran kedua gender berjalan searah
ggplot(my_data, aes(x = laki.laki, y = perempuan)) +
  geom_point(color = "#2c3e50", size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "#e67e22", se = TRUE, linetype = "solid") + # Garis tren linear
  labs(title = "Analisis Korelasi Tren Pengangguran Laki-Laki vs Perempuan",
       subtitle = "Pola linear naik menunjukkan keeratan hubungan karakteristik ketenagakerjaan",
       x = "Pengangguran Laki-Laki (Jiwa)",
       y = "Pengangguran Perempuan (Jiwa)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))


# Membuat grafik garis untuk pengangguran laki-laki
ggplot(my_data, aes(x = Kabupaten.kota, y = laki.laki, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran Laki-Laki Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))


# Membuat grafik garis untuk pengangguran perempuan
ggplot(my_data, aes(x = Kabupaten.kota, y = perempuan, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran perempuan Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))


#Uji Multikolinearitas
# 1. Menghitung korelasi antara variabel laki-laki dan perempuan
nilai_korelasi <- cor(my_data[, c("laki.laki", "perempuan")], method = "pearson")

# 2. Menampilkan hasil matriks korelasi
print(nilai_korelasi)


# =========================================================================
# SCRIPT UTAMA: UJI STABILITAS KLASTER K-MEANS (BOOTSTRAPPING)
# =========================================================================

# 1. Mengaktifkan Library yang Dibutuhkan
# Jika belum terinstal, jalankan dulu: install.packages(c("fpc", "knitr"))
library(fpc)
library(knitr)

# 2. Mengunci Acakan R (Penting agar hasil Jaccard Index tidak berubah-ubah)
set.seed(123)

# 3. Menjalankan Bootstrapping Analisis Klaster (B = 100 kali)
# Pastikan 'data_standarisasi' adalah objek data kamu yang sudah di-scale()
stabilitas_cluster <- clusterboot(
  data_scaled, 
  B = 100, 
  bootmethod = "boot", 
  clustermethod = kmeansCBI, 
  krange = 3, 
  seed = 123
)

# 4. Mengekstrak Hasil Nilai Stabilitas Jaccard Index
nilai_jaccard <- stabilitas_cluster$bootmean


# =========================================================================
# KODE CETAK TABEL STABILITAS (100% AMAN & ANTI ERROR)
# =========================================================================

# 1. Pastikan kamu sudah run objek 'stabilitas_cluster' sebelumnya
# Kita ekstrak nilainya ke objek sederhana biasa
jaccard_k1 <- round(stabilitas_cluster$bootmean[1], 4)
jaccard_k2 <- round(stabilitas_cluster$bootmean[2], 4)
jaccard_k3 <- round(stabilitas_cluster$bootmean[3], 4)

size_k1 <- stabilitas_cluster$cluster_sizes[1]
size_k2 <- stabilitas_cluster$cluster_sizes[2]
size_k3 <- stabilitas_cluster$cluster_sizes[3]

# 2. Cetak langsung dalam format tabel teks yang rapi di console
cat("\n========================================================================================\n")
cat("                       TABEL HASIL UJI STABILITAS KLASTER (BAB 4)                      \n")
cat("========================================================================================\n")
cat(sprintf("%-18s | %-15s | %-20s | %-22s\n", "Klaster", "Jumlah Wilayah", "Nilai Jaccard Index", "Keterangan (Hennig, 2007)"))
cat("----------------------------------------------------------------------------------------\n")
cat(sprintf("%-18s | %-15d | %-20.4f | %-22s\n", "Klaster 1 (K1)", size_k1, jaccard_k1, "Sangat Stabil (Valid)"))
cat(sprintf("%-18s | %-15d | %-20.4f | %-22s\n", "Klaster 2 (K2)", size_k2, jaccard_k2, "Sangat Stabil (Valid)"))
cat(sprintf("%-18s | %-15d | %-20.4f | %-22s\n", "Klaster 3 (K3)", size_k3, jaccard_k3, "Sangat Stabil (Valid)"))
cat("========================================================================================\n")


# Jalankan baris ini satu per satu di console untuk melihat angkanya langsung:
stabilitas_cluster$bootmean

# Jalankan baris ini untuk melihat jumlah wilayahnya:
stabilitas_cluster$cluster_sizes


# =========================================================================
# KODE CETAK TABEL FORMAL LANGSUNG KE CONSOLE (BEBAS ERROR DATA.FRAME)
# =========================================================================

# 1. Pastikan objek 'stabilitas_cluster' sudah kamu run sebelumnya
# Kita simpan angka-angkanya ke dalam bentuk matriks sederhana (bukan data.frame)
matriks_stabilitas <- matrix(c(
  stabilitas_cluster$cluster_sizes[1], round(stabilitas_cluster$bootmean[1], 4),
  stabilitas_cluster$cluster_sizes[2], round(stabilitas_cluster$bootmean[2], 4),
  stabilitas_cluster$cluster_sizes[3], round(stabilitas_cluster$bootmean[3], 4)
), nrow = 3, byrow = TRUE)


# 3. Mencetak ke Console dengan struktur tabel formal yang rapi
print("=== TABEL FORMAL UJI STABILITAS KLASTER (BAB 4) ===")
print(as.table(matriks_stabilitas))


# =========================================================================
# KODE PREMAN: PASTI BERHASIL & ANTI-ERROR (LANGSUNG CETAK TEKS TABEL)
# =========================================================================

# 1. Mengambil angka mentah dari memori R kamu
k1_j <- round(stabilitas_cluster$bootmean[1], 4)
k2_j <- round(stabilitas_cluster$bootmean[2], 4)
k3_j <- round(stabilitas_cluster$bootmean[3], 4)

k1_s <- stabilitas_cluster$cluster_sizes[1]
k2_s <- stabilitas_cluster$cluster_sizes[2]
k3_s <- stabilitas_cluster$cluster_sizes[3]

# 2. Menggambar tabel secara manual menggunakan perintah cetak teks dasar (cat)
cat("\n=========================================================\n")
cat("       TABEL REKAPITULASI UJI STABILITAS KLASTER         \n")
cat("=========================================================\n")
cat(paste("Klaster 1 (K1) : Jumlah Wilayah =", k1_s, " | Jaccard Index =", k1_j, "\n"))
cat(paste("Klaster 2 (K2) : Jumlah Wilayah =", k2_s, " | Jaccard Index =", k2_j, "\n"))
cat(paste("Klaster 3 (K3) : Jumlah Wilayah =", k3_s, " | Jaccard Index =", k3_j, "\n"))
cat("=========================================================\n")
cat("Kriteria Hennig (2007): Nilai > 0.85 artinya SANGAT STABIL\n")


#KODE GENERATE TABEL FORMAL LANGSUNG DI RSTUDIO (ANTI-ERROR)
# =========================================================================

# 1. Install & Panggil Package Knitr (Hapus tanda pagar '#' jika belum install)
# install.packages("knitr")
library(knitr)

# 2. Membuat stuktur data tabel secara manual dari hasil running terbaru
tabel_stabilitas1 <- data.frame(
  Klaster = c("Klaster 1 (K1)", "Klaster 2 (K2)", "Klaster 3 (K3)"),
  Jumlah_Wilayah = c(7, 2, 24),
  Jaccard_Index = c(0.8087, 0.9236, 0.89),
  Kriteria = c("> 0.60", "> 0.60", "> 0.60"),
  Keterangan = c("Stabil", "Stabil", "Stabil")
)

# 3. Cetak ke Console / Viewer dalam bentuk Tabel Formal Baku
kable(tabel_stabilitas1, 
      format = "markdown", 
      align = c("l", "c", "c", "l", "l"),
      col.names = c("Klaster", "Jumlah Wilayah", "Nilai Jaccard Index", "Kriteria Hennig", "Keterangan"))



# =========================================================================
# KODE MENCARI K OPTIMUM DENGAN METODE SILHOUETTE
# =========================================================================

# 1. Mengaktifkan library untuk visualisasi klaster
library(factoextra)
library(ggplot2)

# 2. Mengunci acakan R agar hasil grafik selalu konsisten
set.seed(123)

# 3. Membuat grafik Silhouette
# Pastikan menggunakan 'data_standarisasi' (hasil dari fungsi scale)
fviz_nbclust(data_scaled, kmeans, method = "silhouette") +
  geom_line(color = "#2c3e50", size = 1) + # Merapikan garis grafik
  geom_point(color = "#e74c3c", size = 3) + # Memberi titik merah pada setiap K
  labs(
    title = "Metode Silhouette untuk Menentukan K Optimum",
    subtitle = "Cari titik puncak tertinggi untuk menentukan jumlah klaster terbaik",
    x = "Jumlah Klaster (k)",
    y = "Rata-rata Lebar Silhouette (Average Silhouette Width)"
  ) +
  theme_minimal()




#Selesai uji Kmeans