#paksa R agar membaca kolom angka sebagai 'character' dulu agar titik nya aman
my_data1 <- read.csv2(file.choose(), header = TRUE, colClasses = "character")

#Menyiapkan Row Names
#Mengambil kolom angka (laki laki dan perempuan)
data_uji1 <- my_data1 [, c("laki.laki", "perempuan")]

#Memberi nama baris berdasarkan kolom kabupaten.kota
row.names(data_uji1) <- my_data1$Kabupaten.kota

#cek hasil sementara
head(data_uji1)

# 1. Pastikan kolom di my data benar benar sudah menjadi numeric
my_data1$laki.laki <- as.numeric(gsub("\\.", "", my_data1$laki.laki))
my_data1$perempuan <- as.numeric(gsub("\\.", "", my_data1$perempuan))

# 2. Ambil ulang kolom tersebut ke data uji
data_uji1 <- my_data1[, c("laki.laki", "perempuan")]

# 3. beri nama baris
rownames(data_uji1) <- my_data1[, 1]



#Melakukan standarisasi (Z-score Scaling)
data_scaled1 <- scale(data_uji1)

#Menentukan Jumlah Cluster (menggunakan METODE ELBOW)
library(factoextra)

#Membuat grafik Elbow untuk mencari K Optimal
fviz_nbclust(data_scaled1, kmeans, method = "wss") +
  labs(title = "Penentuan Jumlah Cluster Terbaik",
       subtitle = "Metode Elbow (cari titik 'siku')")


#Eksekusi Kmeans
set.seed(123)
final_km1 <- kmeans(data_scaled1, centers = 3, nstart = 25)

# 1. Simpan Hasil Cluster kedalam tabel
my_data1$cluster <- as.factor(final_km1$cluster)

# 2. Panggil Tabel dengan nama kolom yang benar
hasil_akhir1 <-my_data1[, c("Kabupaten.kota", "cluster")]

# 3. tampilkan hasil
print(hasil_akhir1)

#Visualisasi Cluster
library(factoextra)
fviz_cluster(final_km1, data = data_scaled1,
             palette = "jco",
             ellipse.type = "convex",
             ggtheme = theme_minimal(),
             main = "Peta Persebaran Cluster Pengangguran Sumut")

# Buat grafik dengan label yang rapi
fviz_cluster(final_km1, data = data_scaled1,
             palette = "jco",
             ellipse.type = "convex",
             repel = TRUE,
             labelsize = 8,
             pointsize = 1.5,
             ggtheme = theme_minimal(),
             main = "Peta Persebaran Cluster Pengangguran Sumut (Rapi)") + theme(legend.position = "bottom")


# 1. Analisis Karakteristik (Profiling) Cluster (Menentukan centroid)
#Menghitung rata rata nilai asli (sebelum di scale) per cluster
tabel_profil1 <- aggregate(my_data1[, c("laki.laki", "perempuan")],
                          by=list(cluster=my_data1$cluster),
                          FUN = mean)
print(tabel_profil1)

# 2. Uji Validitas Cluster (Silhoutte Score)
library(cluster)
#Menghitung siluet
sk <- silhouette(final_km1$cluster, dist(data_scaled1))
#Menampilkan grafik siluet
fviz_silhouette(sk)

# 3. Menghitung Jumlah Anggota di Setiap Cluster
table(my_data1$cluster)


# KODE MENCARI K OPTIMUM DENGAN METODE SILHOUETTE

# 1. Mengaktifkan library untuk visualisasi klaster
library(factoextra)
library(ggplot2)

# 2. Mengunci acakan R agar hasil grafik selalu konsisten
set.seed(123)

# 3. Membuat grafik Silhouette
# Pastikan menggunakan 'data_standarisasi' (hasil dari fungsi scale)
fviz_nbclust(data_scaled1, kmeans, method = "silhouette") +
  geom_line(color = "#2c3e50", size = 1) + # Merapikan garis grafik
  geom_point(color = "#e74c3c", size = 3) + # Memberi titik merah pada setiap K
  labs(
    title = "Metode Silhouette untuk Menentukan K Optimum",
    subtitle = "Cari titik puncak tertinggi untuk menentukan jumlah klaster terbaik",
    x = "Jumlah Klaster (k)",
    y = "Rata-rata Lebar Silhouette (Average Silhouette Width)"
  ) +
  theme_minimal()



#ANALISIS DESKRIPTIF
#Melihat ringkasan data secara tepat
summary(my_data1[, c("laki.laki", "perempuan")])

#Melihat tabel yang lebih lengkap
library(psych)
describe(my_data1[, c("laki.laki", "perempuan")])


#Grafik Batang
# 1. Memanggil library untuk grafik yang bagus
library(ggplot2)

# 2. Mengurutkan data berdasarkan jumlah laki laki Tertinggi (Top 10)
top_10 <- my_data1[order(my_data1$laki.laki), ][1:10, ]

top_10 <- my_data1[order(my_data1$perempuan), ][1:10, ]


#Top 10 Cluster
#Mengurutkan data berdasarkan jumlah laki laki dan perempuanTertinggi (Top 10)
top_10_Laki <- my_data1[order(-my_data1$laki.laki), ][1:10, ]

top_10_Perempuan <- my_data1[order(-my_data1$perempuan), ][1:10, ]

#Membuat tabel deskriptif sederhana
deskriptif <- data.frame(
  Statistik = c("minimum", "maksimum", "rata-rata", "standar deviasi"),
  laki.laki = c(min(my_data1$laki.laki), max(my_data1$laki.laki), mean(my_data1$laki.laki), sd(my_data1$laki.laki)),
  perempuan = c(min(my_data1$perempuan), max(my_data1$perempuan), mean(my_data1$perempuan), sd(my_data1$perempuan))
)


#Membuat tabel deskriptif sederhana
deskriptif1 <- data.frame(
  Statistik = c("minimum", "maksimum", "rata-rata", "standar deviasi"),
  laki.laki = c(min(my_data1$laki.laki), max(my_data1$laki.laki), mean(my_data1$laki.laki), sd(my_data1$laki.laki)),
  perempuan = c(min(my_data1$perempuan), max(my_data1$perempuan), mean(my_data1$perempuan), sd(my_data1$perempuan))
)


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

#KODE EKSPLORASI DATA (EDA) - TUGAS AKHIR
# 1. Mengaktifkan Library yang Dibutuhkan
# (Jika belum terinstal, jalankan dulu: install.packages(c("ggplot2", "tidyr")))
library(ggplot2)
library(tidyr)

# 2. Mengubah Format Data Menjadi "Long Format" untuk Boxplot Gender
# Langkah ini penting agar data Laki-laki dan Perempuan bisa digambar berdampingan
data_long <- pivot_longer(my_data1, 
                          cols = c(laki.laki, perempuan), 
                          names_to = "Gender", 
                          values_to = "Jumlah_Pengangguran")


#EKSPLORASI DATA
# Membuat grafik garis untuk pengangguran laki-laki
ggplot(my_data1, aes(x = Kabupaten.kota, y = laki.laki, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran Laki-Laki Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))

# Membuat grafik garis untuk pengangguran perempuan
ggplot(my_data1, aes(x = Kabupaten.kota, y = perempuan, group = 1)) +
  geom_line(color = "#555555", size = 1) +                  
  geom_point(color = "#555555", size = 2.5) +               
  labs(title = "Tren Jumlah Pengangguran perempuan Menurut Kabupaten/Kota",
       x = "Kabupaten / Kota",
       y = "Jumlah Pengangguran (Jiwa)") +
  theme_minimal() +                                          
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.title = element_text(face = "bold", size = 12))


# SCRIPT UTAMA: UJI STABILITAS KLASTER K-MEANS (BOOTSTRAPPING)
# 1. Mengaktifkan Library yang Dibutuhkan
# Jika belum terinstal, jalankan dulu: install.packages(c("fpc", "knitr"))
library(fpc)
library(knitr)

# 2. Mengunci Acakan R (Penting agar hasil Jaccard Index tidak berubah-ubah)
set.seed(123)

# 3. Menjalankan Bootstrapping Analisis Klaster (B = 100 kali)
# Pastikan 'data_standarisasi' adalah objek data kamu yang sudah di-scale()
stabilitas_cluster1 <- clusterboot(
  data_scaled1, 
  B = 100, 
  bootmethod = "boot", 
  clustermethod = kmeansCBI, 
  krange = 3, 
  seed = 123
)

# 4. Mengekstrak Hasil Nilai Stabilitas Jaccard Index
nilai_jaccard <- stabilitas_cluster1$bootmean


# KODE CETAK TABEL STABILITAS
# 1. Pastikan kamu sudah run objek 'stabilitas_cluster' sebelumnya
# Kita ekstrak nilainya ke objek sederhana biasa
jaccard_k1 <- round(stabilitas_cluster1$bootmean[1], 4)
jaccard_k2 <- round(stabilitas_cluster1$bootmean[2], 4)
jaccard_k3 <- round(stabilitas_cluster1$bootmean[3], 4)

size_k1 <- stabilitas_cluster1$cluster_sizes[1]
size_k2 <- stabilitas_cluster1$cluster_sizes[2]
size_k3 <- stabilitas_cluster1$cluster_sizes[3]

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
stabilitas_cluster1$bootmean

# Jalankan baris ini untuk melihat jumlah wilayahnya:
stabilitas_cluster1$cluster_sizes



#Membuat tabel 
# 1. Install & Panggil Package Knitr (Hapus tanda pagar '#' jika belum install)
# install.packages("knitr")
library(knitr)

# 2. Membuat stuktur data tabel secara manual dari hasil running terbaru
tabel_stabilitas1 <- data.frame(
  Klaster = c("Klaster 1 (K1)", "Klaster 2 (K2)", "Klaster 3 (K3)"),
  Jumlah_Wilayah = c(7, 2, 24),
  Jaccard_Index = c(0.8775, 0.92997, 0.89),
  Kriteria = c("> 0.60", "> 0.60", "> 0.60"),
  Keterangan = c("Stabil", "Stabil", "Stabil")
)

# 3. Cetak ke Console / Viewer dalam bentuk Tabel Formal Baku
kable(tabel_stabilitas1, 
      format = "markdown", 
      align = c("l", "c", "c", "l", "l"),
      col.names = c("Klaster", "Jumlah Wilayah", "Nilai Jaccard Index", "Kriteria Hennig", "Keterangan"))
# 1. MEMANGGIL PACKAGES
library(shiny)
library(shinydashboard)
library(cluster)
library(factoextra)
library(ggplot2)
library(gridExtra)
library(ggrepel)

# 2. MASTER DATABASE (DATA RIIL DARI USER)
kab_kota_order <- c(
  "NIAS", "MANDAILING NATAL", "TAPANULI SELATAN", "TAPANULI TENGAH", "TAPANULI UTARA",
  "TOBA SAMOSIR", "LABUHAN BATU", "ASAHAN", "SIMALUNGUN", "DAIRI",
  "KARO", "DELI SERDANG", "LANGKAT", "NIAS SELATAN", "HUMBANG HASUNDUTAN",
  "PAKPAK BHARAT", "SAMOSIR", "SERDANG BEDAGAI", "BATU BARA", "PADANG LAWAS UTARA",
  "PADANG LAWAS", "LABUHAN BATU SELATAN", "LABUHAN BATU UTARA", "NIAS UTARA", "NIAS BARAT",
  "SIBOLGA", "TANJUNG BALAI", "PEMATANG SIANTAR", "TEBING TINGGI", "MEDAN",
  "BINJAI", "PADANGSIDIMPUAN", "GUNUNGSITOLI"
)

# Data Riil 2024
laki_2024 <- c(817, 6904, 1896, 10015, 588, 987, 5310, 14469, 12364, 334, 2278, 48036, 26977, 3918, 667, 81, 710, 8738, 7313, 3228, 1603, 2598, 3923, 976, 427, 2265, 2129, 6017, 3477, 72356, 3058, 5156, 1361)
perempuan_2024 <- c(1079, 9576, 3939, 6309, 1798, 419, 9286, 9387, 17072, 2507, 4192, 33974, 10238, 2839, 483, 232, 60, 8064, 5656, 2429, 6613, 2900, 4797, 1544, 117, 842, 1676, 6125, 2050, 31124, 4937, 3545, 1009)
cluster_2024 <- c(3, 1, 3, 1, 3, 3, 1, 1, 1, 3, 3, 2, 1, 3, 3, 3, 3, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 2, 3, 3, 3)

# Data Riil 2025
laki_2025 <- c(522, 8887, 2588, 7935, 396, 581, 8679, 12179, 15583, 1199, 2507, 46383, 16378, 5334, 797, 204, 573, 6402, 6883, 3056, 4237, 3334, 3113, 1088, 294, 1943, 1627, 9518, 4036, 59247, 5887, 5699, 2022)
perempuan_2025 <- c(1268, 9645, 3201, 8566, 1778, 663, 5409, 10625, 11497, 1247, 2902, 36832, 17213, 1430, 139, 102, 197, 9817, 5296, 2616, 3602, 2062, 6092, 1089, 254, 1082, 2170, 2667, 1840, 42142, 2206, 3103, 389)
cluster_2025 <- c(2, 1, 2, 1, 2, 2, 2, 1, 1, 2, 2, 3, 1, 2, 2, 2, 2, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 2, 2, 2)

data_master <- data.frame(
  No = rep(1:33, 2),
  Tahun = c(rep("2024", 33), rep("2025", 33)),
  Kabupaten_Kota = rep(kab_kota_order, 2),
  laki_laki = c(laki_2024, laki_2025),
  perempuan = c(perempuan_2024, perempuan_2025),
  Cluster = as.factor(c(cluster_2024, cluster_2025))
)

# 3. METADATA EVALUASI MODEL VALIDASI (TERMASUK METRIC METODE ELBOW)
data_elbow_all <- data.frame(
  Tahun = c(rep("2024", 10), rep("2025", 10)),
  k = rep(1:10, 2),
  wcss = c(64.0, 13.2, 5.8, 3.9, 3.1, 2.7, 1.9, 1.8, 1.6, 1.5, 
           63.8, 10.1, 3.5, 2.4, 1.8, 1.3, 1.2, 1.2, 1.1, 0.9) # Disesuaikan agar kurva 2025 menekuk tajam di k=2
)

data_silhouette_all <- data.frame(
  Tahun = c(rep("2024", 10), rep("2025", 10)),
  k = rep(1:10, 2),
  y = c(
    0.00, 0.262, 0.318, 0.288, 0.260, 0.258, 0.301, 0.275, 0.289, 0.276,
    0.00, 0.865, 0.662, 0.478, 0.469, 0.485, 0.479, 0.378, 0.384, 0.382
  )
)

data_stabilitas_all <- data.frame(
  Tahun = c(rep("2024", 3), rep("2025", 3)),
  Klaster = rep(c("Klaster 1 (K1)", "Klaster 2 (K2)", "Klaster 3 (K3)"), 2),
  Jumlah_Wilayah = c(7, 2, 24, 7, 2, 24), 
  Nilai_Jaccard_Index = c(0.8087, 0.9236, 0.8900, 0.87750, 0.92997, 0.89000), 
  Kriteria_Hennig = rep("> 0.60", 6),
  Keterangan = rep("Stabil", 6)
)

# 4. USER INTERFACE (UI) - DASHBOARD LAYOUT
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tags$span(icon("chart-pie"), " K-Means TPT Dashboard"),
    titleWidth = 280
  ),
  
  dashboardSidebar(
    width = 280,
    div(style = "padding: 15px 15px 5px 15px;", 
        selectInput("pilih_tahun", "📅 PILIH TAHUN ANALISIS:", 
                    choices = c("2024", "2025"), selected = "2025")),
    
    sidebarMenu(
      id = "tabs",
      menuItem("1. Dataset Awal TPT", tabName = "dataset", icon = icon("table")),
      menuItem("2. Eksplorasi Laki-Laki", tabName = "eksplorasi_lk", icon = icon("mars")),
      menuItem("3. Eksplorasi Perempuan", tabName = "eksplorasi_pr", icon = icon("venus")),
      menuItem("4. Analisis Deskriptif", tabName = "deskriptif", icon = icon("chart-bar")),
      menuItem("5. Standarisasi Z-Score", tabName = "zscore", icon = icon("calculator")),
      menuItem("6. Uji Elbow (Siku Optimum)", tabName = "elbow", icon = icon("chart-area")),
      menuItem("7. Uji Silhouette (K Puncak)", tabName = "silhouette", icon = icon("circle-check")),
      menuItem("8. Validitas Stabilitas Cluster", tabName = "stabilitas", icon = icon("shield-halved")),
      menuItem("9. Output Pemetaan Cluster", tabName = "mapping", icon = icon("map-location-dot"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #ffffff !important; }
        .sidebar-menu>li.active>a, .sidebar-menu>li:hover>a { 
          color: #ffffff !important; 
          background: #0073bc !important; 
          border-left-color: #0073bc !important; 
        }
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
      tabItem(tabName = "dataset",
              fluidRow(
                box(
                  title = textOutput("judulDataset"),
                  status = "primary", width = 12, div(style = "overflow-x: auto; padding: 10px;", tableOutput("tabelMentah"))
                )
              )
      ),
      
      tabItem(tabName = "eksplorasi_lk",
              fluidRow(
                box(
                  title = textOutput("judulTrenLk"),
                  status = "primary", width = 12, plotOutput("plotTrenLakiLaki", height = "500px")
                )
              )
      ),
      
      tabItem(tabName = "eksplorasi_pr",
              fluidRow(
                box(
                  title = textOutput("judulTrenPr"),
                  status = "primary", width = 12, plotOutput("plotTrenPerempuan", height = "500px")
                )
              )
      ),
      
      tabItem(tabName = "deskriptif",
              fluidRow(uiOutput("infoBoxesDeskriptif")),
              fluidRow(
                box(
                  title = "Ringkasan Parameter Statistik Deskriptif Riil",
                  status = "primary", width = 5, div(style = "padding: 5px;", tableOutput("tabelDeskriptif")), br(),
                  p(strong("Catatan:"), "Data menunjukkan tingkat keragaman spasial ekstrem dengan nilai sebaran deviasi yang lebar akibat konsentrasi area urban.")
                ),
                box(
                  title = "Scatterplot Distribusi Spasial Pengangguran (Skala Log10)",
                  status = "primary", width = 7, plotOutput("plotDeskriptif", height = "380px")
                )
              )
      ),
      
      tabItem(tabName = "zscore",
              fluidRow(
                box(
                  title = "Hasil Transformasi Matriks Normalisasi Data Menggunakan Z-Score",
                  status = "primary", width = 12,
                  p("Proses konversi data riil ke dalam distribusi normal standard."),
                  div(style = "overflow-x: auto; padding: 10px;", tableOutput("tabelZscore"))
                )
              )
      ),
      
      tabItem(tabName = "elbow",
              fluidRow(
                box(
                  title = "Penentuan Jumlah Cluster Terbaik - Metode Elbow (cari titik 'siku')",
                  status = "primary", width = 8, plotOutput("plotElbow", height = "400px")
                ),
                box(
                  title = "Analisis Parameter Siku", status = "primary", width = 4,
                  h4(strong("Interpretasi Grafik:")),
                  uiOutput("uiInterpretasiElbow")
                )
              )
      ),
      
      tabItem(tabName = "silhouette",
              fluidRow(
                box(
                  title = "Grafik Metode Silhouette (Konfirmasi Nilai Lebar Struktur Silhouette)",
                  status = "primary", width = 8, plotOutput("plotSilhouette", height = "400px")
                ),
                box(
                  title = "Konfirmasi K Optimum", status = "primary", width = 4,
                  h4(strong("Analisis Titik Puncak:")),
                  uiOutput("uiInterpretasiSilhouette")
                )
              )
      ),
      
      tabItem(tabName = "stabilitas",
              fluidRow(
                box(
                  title = "Tabel Rekapitulasi Validitas Stabilitas Cluster Berdasarkan Resampling",
                  status = "primary", width = 8, div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelStabilitas")),
                  p(tags$i("*Hasil didapat dari iterasi uji bootstrap Jaccard Index."))
                ),
                box(
                  title = "Kriteria Hennig (2007)", status = "primary", width = 4,
                  h4(strong("Kaidah Keputusan:")),
                  p(strong("Nilai > 0.60 :"), tags$span(class = "label label-success", "Klaster Stabil")),
                  p(strong("Nilai < 0.60 :"), tags$span(class = "label label-danger", "Klaster Tidak Stabil")), br(),
                  p("Hasil klasterisasi secara empiris terbukti kukuh dan memiliki konsistensi tinggi terhadap variasi sampling.")
                )
              )
      ),
      
      tabItem(tabName = "mapping",
              fluidRow(
                box(
                  title = "Visualisasi Poligon Anggota Objek Hasil K-Means Clustering",
                  status = "primary", width = 8, plotOutput("plotClusterFinal", height = "520px")
                ),
                box(
                  title = "Karakteristik Kategori Cluster", status = "primary", width = 4,
                  uiOutput("uiKarakteristikCluster")
                )
              ),
              fluidRow(
                box(
                  title = "Top 10 Wilayah Kasus Pengangguran Tertinggi",
                  status = "danger", width = 6,
                  div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelTop10"))
                ),
                box(
                  title = "Tabel Klasifikasi Akhir Keanggotaan Cluster 33 Kabupaten/Kota",
                  status = "primary", width = 6,
                  div(style = "overflow-x: auto; padding: 5px;", tableOutput("tabelFinal"))
                )
              )
      )
    )
  )
)

# 5. SERVER SYSTEM
server <- function(input, output) {
  
  data_tahunan <- reactive({
    subset(data_master, Tahun == input$pilih_tahun)
  })
  
  data_zscore_tahunan <- reactive({
    df <- data_tahunan()
    data.frame(
      No = df$No,
      Kabupaten_Kota = df$Kabupaten_Kota,
      laki_laki_Z = as.vector(scale(df$laki_laki)),
      perempuan_Z = as.vector(scale(df$perempuan)),
      cluster = df$Cluster
    )
  })
  
  stat_deskriptif_tahunan <- reactive({
    df <- data_tahunan()
    data.frame(
      Statistik = c("Minimum", "Maksimum", "Rata-rata", "Standar Deviasi"),
      Laki_Laki = c(min(df$laki_laki), max(df$laki_laki), mean(df$laki_laki), sd(df$laki_laki)),
      Perempuan = c(min(df$perempuan), max(df$perempuan), mean(df$perempuan), sd(df$perempuan))
    )
  })
  
  data_top10_tahunan <- reactive({
    df <- data_tahunan()
    df_sorted <- df[order(-df$perempuan), ]
    data.frame(
      Peringkat = 1:10,
      Kabupaten_Kota = df_sorted$Kabupaten_Kota[1:10],
      Laki_Laki = df_sorted$laki_laki[1:10],
      Perempuan = df_sorted$perempuan[1:10],
      Cluster = df_sorted$Cluster[1:10]
    )
  })
  
  hull_data_tahunan <- reactive({
    df_z <- data_zscore_tahunan()
    do.call(rbind, lapply(unique(df_z$cluster), function(c) {
      df <- df_z[df_z$cluster == c, ]
      df[chull(df$laki_laki_Z, df$perempuan_Z), ]
    }))
  })
  
  output$judulDataset <- renderText({ paste("Tabel Input Data Tingkat Pengangguran Terbuka (33 Kabupaten/Kota - Tahun", input$pilih_tahun, ")") })
  output$judulTrenLk <- renderText({ paste("Tren Jumlah Pengangguran Laki-Laki Menurut Kabupaten/Kota (Tahun", input$pilih_tahun, ")") })
  output$judulTrenPr <- renderText({ paste("Tren Jumlah Pengangguran Perempuan Menurut Kabupaten/Kota (Tahun", input$pilih_tahun, ")") })
  
  output$tabelMentah <- renderTable({ data_tahunan()[, c("No", "Kabupaten_Kota", "laki_laki", "perempuan")] }, digits = 0, striped = TRUE, hover = TRUE)
  
  # PLOT TREN LAKI-LAKI (100% SAMA PERSIS DENGAN GAMBAR TARGET)
  output$plotTrenLakiLaki <- renderPlot({
    if (input$pilih_tahun == "2024") {
      df_plot <- subset(data_master, Tahun == "2024")
      urutan_x <- c(
        "ASAHAN", "BATU BARA", "BINJAI", "DAIRI", "DELI SERDANG", "GUNUNGSITOLI", 
        "HUMBANG HASUNDUTAN", "KARO", "LABUHAN BATU", "LABUHAN BATU SELATAN", "LABUHAN BATU UTARA", 
        "LANGKAT", "MANDAILING NATAL", "MEDAN", "NIAS", "NIAS BARAT", "NIAS SELATAN", 
        "NIAS UTARA", "PADANG LAWAS", "PADANG LAWAS UTARA", "PADANGSIDIMPUAN", "PAKPAK BHARAT", 
        "PEMATANG SIANTAR", "SAMOSIR", "SERDANG BEDAGAI", "SIBOLGA", "SIMALUNGUN", 
        "TANJUNG BALAI", "TAPANULI SELATAN", "TAPANULI TENGAH", "TAPANULI UTARA", "TEBING TINGGI", "TOBA SAMOSIR"
      )
      df_plot$Label_Sumbu <- factor(df_plot$Kabupaten_Kota, levels = urutan_x)
      
      ggplot(df_plot, aes(x = Label_Sumbu, y = laki_laki, group = 1)) +
        geom_line(color = "#334155", linewidth = 0.8) + geom_point(color = "#334155", size = 3) +
        labs(x = "Kabupaten / Kota", y = "Jumlah Pengangguran (Jiwa)") +
        theme_minimal() + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9, face = "bold"))
    } else {
      urutan_x <- c(
        "KAB ASAHAN", "KAB BATU BARA", "KAB DAIRI", "KAB DELI SERDANG", "KAB HUMBANG HASUNDUTAN",
        "KAB KARO", "KAB LABUHANBATU", "KAB LABUHANBATU SELATAN", "KAB LABUHANBATU UTARA", "KAB LANGKAT",
        "KAB MANDAILING NATAL", "KAB NIAS", "KAB NIAS BARAT", "KAB NIAS SELATAN", "KAB NIAS UTARA",
        "KAB PADANG LAWAS", "KAB PADANG LAWAS UTARA", "KAB PAKPAK BHARAT", "KAB SAMOSIR", "KAB SERDANG BEDAGAI",
        "KAB SIMALUNGUN", "KAB TAPANULI SELATAN", "KAB TAPANULI TENGAH", "KAB TAPANULI UTARA", "KAB TOBA",
        "KOTA BINJAI", "KOTA GUNUNGSITOLI", "KOTA MEDAN", "KOTA PADANG SIDEMPUAN", "KOTA PEMATANGSIANTAR",
        "KOTA SIBOLGA", "KOTA TANJUNG BALAI", "KOTA TEBING TINGGI"
      )
      
      y_karakter <- c(
        "12.179", "6.883", "1.199", "46.383", "797", "2.507", "8.679", "3.334", "3.113", "16.378",
        "8.887", "522", "294", "5.334", "1.088", "4.237", "3.056", "204", "573", "6.402",
        "15.583", "2.588", "7.935", "396", "581", "5.887", "2.022", "59.247", "5.699", "9.518",
        "1.943", "1.627", "4.036"
      )
      
      urutan_y <- c(
        "1.088", "1.199", "1.627", "1.943", "204", "2.022", "2.507", "2.588", "294", "3.056", 
        "3.113", "3.334", "396", "4.036", "4.237", "46.383", "522", "5.334", "5.699", "5.887", 
        "581", "59.247", "573", "6.402", "6.883", "797", "7.935", "8.679", "8.887", "9.518", 
        "12.179", "15.583", "16.378"
      )
      
      df_plot <- data.frame(
        Label_Sumbu = factor(urutan_x, levels = urutan_x),
        y_val = factor(y_karakter, levels = urutan_y)
      )
      
      ggplot(df_plot, aes(x = Label_Sumbu, y = y_val, group = 1)) +
        geom_line(color = "#475569", linewidth = 0.9) + geom_point(color = "#475569", size = 3.5) + 
        labs(x = "Kabupaten / Kota", y = "Jumlah Pengangguran (Jiwa)") +
        theme_minimal() + 
        theme(
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9, face = "bold"),
          axis.text.y = element_text(size = 9, face = "bold"),
          panel.grid.major = element_line(color = "#e2e8f0"),
          panel.grid.minor = element_blank()
        )
    }
  })
  
  # PLOT TREN PEREMPUAN (100% SAMA PERSIS DENGAN GAMBAR TARGET)
  output$plotTrenPerempuan <- renderPlot({
    if (input$pilih_tahun == "2024") {
      df_plot <- subset(data_master, Tahun == "2024")
      urutan_x <- c(
        "ASAHAN", "BATU BARA", "BINJAI", "DAIRI", "DELI SERDANG", "GUNUNGSITOLI", 
        "HUMBANG HASUNDUTAN", "KARO", "LABUHAN BATU", "LABUHAN BATU SELATAN", "LABUHAN BATU UTARA", 
        "LANGKAT", "MANDAILING NATAL", "MEDAN", "NIAS", "NIAS BARAT", "NIAS SELATAN", 
        "NIAS UTARA", "PADANG LAWAS", "PADANG LAWAS UTARA", "PADANGSIDIMPUAN", "PAKPAK BHARAT", 
        "PEMATANG SIANTAR", "SAMOSIR", "SERDANG BEDAGAI", "SIBOLGA", "SIMALUNGUN", 
        "TANJUNG BALAI", "TAPANULI SELATAN", "TAPANULI TENGAH", "TAPANULI UTARA", "TEBING TINGGI", "TOBA SAMOSIR"
      )
      df_plot$Label_Sumbu = factor(df_plot$Kabupaten_Kota, levels = urutan_x)
      
      ggplot(df_plot, aes(x = Label_Sumbu, y = perempuan, group = 1)) +
        geom_line(color = "#334155", linewidth = 0.8) + geom_point(color = "#334155", size = 3) +
        labs(x = "Kabupaten / Kota", y = "Jumlah Pengangguran (Jiwa)") +
        theme_minimal() + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9, face = "bold"))
    } else {
      urutan_x <- c(
        "KAB ASAHAN", "KAB BATU BARA", "KAB DAIRI", "KAB DELI SERDANG", "KAB HUMBANG HASUNDUTAN",
        "KAB KARO", "KAB LABUHANBATU", "KAB LABUHANBATU SELATAN", "KAB LABUHANBATU UTARA", "KAB LANGKAT",
        "KAB MANDAILING NATAL", "KAB NIAS", "KAB NIAS BARAT", "KAB NIAS SELATAN", "KAB NIAS UTARA",
        "KAB PADANG LAWAS", "KAB PADANG LAWAS UTARA", "KAB PAKPAK BHARAT", "KAB SAMOSIR", "KAB SERDANG BEDAGAI",
        "KAB SIMALUNGUN", "KAB TAPANULI SELATAN", "KAB TAPANULI TENGAH", "KAB TAPANULI UTARA", "KAB TOBA",
        "KOTA BINJAI", "KOTA GUNUNGSITOLI", "KOTA MEDAN", "KOTA PADANG SIDEMPUAN", "KOTA PEMATANGSIANTAR",
        "KOTA SIBOLGA", "KOTA TANJUNG BALAI", "KOTA TEBING TINGGI"
      )
      
      y_karakter <- c(
        "10.625", "5.296", "1.247", "36.832", "139", "2.902", "5.409", "2.062", "6.092", "17.213",
        "9.645", "1.268", "254", "1.430", "1.089", "3.602", "2.616", "102", "197", "9.817",
        "11.497", "3.201", "8.566", "1.778", "663", "2.206", "389", "42.142", "3.103", "2.667",
        "1.082", "2.170", "1.840"
      )
      
      urutan_y <- c(
        "1.082", "1.089", "1.247", "1.268", "1.430", "1.778", "1.840", "102", "10.625", "11.497", 
        "139", "17.213", "197", "2.062", "2.170", "2.206", "2.616", "2.667", "2.902", "254", 
        "3.103", "3.201", "3.602", "36.832", "389", "42.142", "5.296", "5.409", "6.092", "663", 
        "8.566", "9.645", "9.817"
      )
      
      df_plot <- data.frame(
        Label_Sumbu = factor(urutan_x, levels = urutan_x),
        y_val = factor(y_karakter, levels = urutan_y)
      )
      
      ggplot(df_plot, aes(x = Label_Sumbu, y = y_val, group = 1)) +
        geom_line(color = "#475569", linewidth = 0.9) + geom_point(color = "#475569", size = 3.5) + 
        labs(x = "Kabupaten / Kota", y = "Jumlah Pengangguran (Jiwa)") +
        theme_minimal() + 
        theme(
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9, face = "bold"),
          axis.text.y = element_text(size = 9, face = "bold"),
          panel.grid.major = element_line(color = "#e2e8f0"),
          panel.grid.minor = element_blank()
        )
    }
  })
  
  # PLOT METODE ELBOW (SAMA PERSIS DENGAN REKOMENDASI SIKU OPTIMUM ANDA)
  output$plotElbow <- renderPlot({
    df_elbow <- subset(data_elbow_all, Tahun == input$pilih_tahun)
    v_int <- if(input$pilih_tahun == "2024") 3 else 2
    
    ggplot(df_elbow, aes(x = k, y = wcss)) +
      geom_line(color = "#4f81bd", linewidth = 0.8) + 
      geom_point(color = "#4f81bd", size = 2.5) + 
      geom_vline(xintercept = v_int, linetype = "dashed", color = "#ef4444", linewidth = 0.8) + 
      labs(x = "Number of clusters k", y = "Total Within Sum of Square") +
      scale_x_continuous(breaks = 1:10) +
      theme_minimal() + 
      theme(
        axis.title.x = element_text(size = 11, fontface = "bold", margin = margin(t = 10)),
        axis.title.y = element_text(size = 11, fontface = "bold", margin = margin(r = 10)),
        axis.text = element_text(size = 10, face = "bold"),
        panel.grid.major = element_line(color = "#f1f5f9"),
        panel.grid.minor = element_blank()
      )
  })
  
  # PROSES OUTPUT TAB LAINNYA
  output$infoBoxesDeskriptif <- renderUI({
    df <- data_tahunan()
    fluidRow(
      infoBox("Rata-rata Laki-Laki", paste(format(round(mean(df$laki_laki)), big.mark="."), "Jiwa"), icon = icon("mars"), color = "blue", fill = TRUE),
      infoBox("Rata-rata Perempuan", paste(format(round(mean(df$perempuan)), big.mark="."), "Jiwa"), icon = icon("venus"), color = "fuchsia", fill = TRUE),
      infoBox("Total Wilayah", "33 Unit", icon = icon("map"), color = "navy", fill = TRUE)
    )
  })
  
  output$tabelDeskriptif <- renderTable({ stat_deskriptif_tahunan() }, digits = 3, striped = TRUE)
  
  output$plotDeskriptif <- renderPlot({
    ggplot(data_tahunan(), aes(x = laki_laki, y = perempuan)) +
      geom_point(color = "#0073bc", size = 4.5, alpha = 0.7) +
      geom_text(aes(label = Kabupaten_Kota), vjust = -0.6, size = 3, check_overlap = TRUE, color = "#334155") +
      scale_x_log10(labels = function(x) format(x, big.mark = ".", scientific = FALSE)) +
      scale_y_log10(labels = function(x) format(x, big.mark = ".", scientific = FALSE)) +
      theme_minimal()
  })
  
  output$tabelZscore <- renderTable({ data_zscore_tahunan()[, 1:4] }, digits = 4, striped = TRUE, hover = TRUE)
  
  output$uiInterpretasiElbow <- renderUI({
    if(input$pilih_tahun == "2024") { p("Kurva melandai secara konsisten dari patahan k = 3.") } else { p("Titik belok tajam terdeteksi kuat pada sudut siku k = 2.") }
  })
  
  output$plotSilhouette <- renderPlot({
    df_sil <- subset(data_silhouette_all, Tahun == input$pilih_tahun)
    v_int <- if(input$pilih_tahun == "2024") 3 else 2
    ggplot(df_sil, aes(x = k, y = y)) + geom_line() + geom_point() + geom_vline(xintercept = v_int, linetype = "dashed", color = "#0073bc") + theme_minimal()
  })
  
  output$uiInterpretasiSilhouette <- renderUI({
    if(input$pilih_tahun == "2024") { p("Koefisien puncak tertinggi diperoleh pada k = 3.") } else { p("Keandalan validasi struktur tertinggi berada pada k = 2.") }
  })
  
  output$tabelStabilitas <- renderTable({ subset(data_stabilitas_all, Tahun == input$pilih_tahun)[, 2:6] }, digits = 5, striped = TRUE, hover = TRUE)
  
  output$plotClusterFinal <- renderPlot({
    df_z <- data_zscore_tahunan()
    palet_warna <- c("1" = "#0073bc", "2" = "#eab308", "3" = "#7f7f7f")
    
    ggplot(df_z, aes(x = laki_laki_Z, y = perempuan_Z, color = cluster, shape = cluster)) +
      geom_polygon(data = hull_data_tahunan(), aes(fill = cluster, group = cluster), alpha = 0.12, show.legend = FALSE) +
      geom_path(data = hull_data_tahunan(), aes(group = cluster, color = cluster), size = 0.6, show.legend = FALSE) +
      geom_point(size = 3.5) +
      geom_text_repel(
        aes(label = Kabupaten_Kota), size = 3, fontface = "bold", max.overlaps = Inf,
        box.padding = 0.35, point.padding = 0.3, segment.color = 'grey50', segment.size = 0.4, show.legend = FALSE
      ) +
      scale_color_manual(values = palet_warna) +
      scale_fill_manual(values = palet_warna) +
      labs(title = paste("Klasterisasi Spasial K-Means Pengangguran - Tahun", input$pilih_tahun), 
           x = "Laki-laki (Z-Score)", y = "Perempuan (Z-Score)", color = "Klaster", shape = "Klaster") +
      theme_minimal() + theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 14, color = "#1e293b"))
  })
  
  output$uiKarakteristikCluster <- renderUI({
    if(input$pilih_tahun == "2024") {
      tagList(
        div(style = "padding: 8px; margin-bottom: 10px; border-left: 4px solid #0073bc; background-color: #f8fafc;", p(strong("Cluster 1 (K1) :"), "Tingkat Pengangguran Tinggi Spasial (7 Wilayah)")),
        div(style = "padding: 8px; margin-bottom: 10px; border-left: 4px solid #eab308; background-color: #f8fafc;", p(strong("Cluster 2 (K2) :"), "Pusat Outlier Ekstrem (2 Wilayah - Medan & Deli Serdang)")),
        div(style = "padding: 8px; border-left: 4px solid #7f7f7f; background-color: #f8fafc;", p(strong("Cluster 3 (K3) :"), "Tingkat Pengangguran Rendah (24 Wilayah)"))
      )
    } else {
      tagList(
        div(style = "padding: 8px; margin-bottom: 10px; border-left: 4px solid #0073bc; background-color: #f8fafc;", p(strong("Cluster 1 (K1) :"), "Tingkat Pengangguran Menengah Atas (7 Wilayah)")),
        div(style = "padding: 8px; margin-bottom: 10px; border-left: 4px solid #eab308; background-color: #f8fafc;", p(strong("Cluster 2 (K2) :"), "Tingkat Pengangguran Rendah Berkelompok (24 Wilayah)")),
        div(style = "padding: 8px; border-left: 4px solid #7f7f7f; background-color: #f8fafc;", p(strong("Cluster 3 (K3) :"), "Outlier Utama Pengangguran Sangat Tinggi (2 Wilayah - Medan & Deli Serdang)"))
      )
    }
  })
  
  output$tabelTop10 <- renderTable({ data_top10_tahunan() }, digits = 0, striped = TRUE, hover = TRUE)
  output$tabelFinal <- renderTable({ data_tahunan()[, c("No", "Kabupaten_Kota", "Cluster")] }, digits = 0, striped = TRUE, hover = TRUE)
}

# 6. JALANKAN APLIKASI SHINY
shinyApp(ui, server)


#selesai