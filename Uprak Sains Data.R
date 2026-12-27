# =================================================
# 1. DATA COLLECTION DAN EDA
# ==================================================

# Membaca dataset
data <- read.csv("D:/Tugas smt 5/PRAK SAINS DATA/Mall_Customers.csv")

# Karakteristik
print(data)
head(data)
dim(data)
str(data)
summary(data)

# Memeriksa missing value dan duplikasi
colSums(is.na(data))
sum(duplicated(data))

# Visualisasi distribusi usia
hist(data$Age,
     main = "Distribusi Usia Pelanggan",
     xlab = "Usia",
     col = "skyblue")

# Visualisasi distribusi pendapatan tahunan
hist(data$Annual.Income..k..,
     main = "Distribusi Pendapatan Tahunan",
     xlab = "Annual Income (k$)",
     col = "lightgreen")

# Matriks korelasi
data_numerik <- data[, sapply(data, is.numeric)]
korelasi <- cor(data_numerik)
print(korelasi)

# ==========================================
# 2. PREPROCESSING DAN FEATURE SELECTION
# =========================================

# Memilih variabel untuk clustering
fitur <- data[, c("Age",
                  "Annual.Income..k..",
                  "Spending.Score..1.100.")]

# Memeriksa fitur
head(fitur)
str(fitur)

# Standardisasi menggunakan Z-Score
data_standarisasi <- scale(fitur)

# ==========================================
# 3. PENERAPAN CLUSTERING
# ==========================================

# Menghitung jarak Euclidean
jarak_euclidean <- dist(data_standarisasi, method = "euclidean")

head(as.matrix(jarak_euclidean))

# Menentukan jumlah cluster dengan Elbow
set.seed(123)
wss <- numeric(5)

for (k in 2:6) {model_kmeans <- kmeans(data_standarisasi, centers = k, nstart = 25)
  wss[k - 1] <- model_kmeans$tot.withinss}

# Visualisasi Elbow
# Menyimpan grafik Elbow
png("elbow_method.png",
    width = 1000,
    height = 700,
    res = 120)

plot(2:6, wss,
     type = "b",
     pch = 19,
     xlab = "Jumlah Cluster (k)",
     ylab = "Within-Cluster Sum of Squares",
     main = "Elbow Method")
dev.off()

# Membentuk model K-Means akhir
set.seed(123)

model_final <- kmeans(data_standarisasi,
                      centers = 4,
                      nstart = 25)

# Menambahkan label cluster
data_cluster <- data
data_cluster$Cluster <- model_final$cluster

# Menampilkan hasil clustering
head(data_cluster)

# Menghitung jumlah anggota setiap cluster
jumlah_cluster <- table(data_cluster$Cluster)
print(jumlah_cluster)

# Menampilkan pusat cluster
print(model_final$centers)

# ==========================================
# 4. VISUALISASI DAN EKSPOR HASIL
# ==========================================

# Scatter plot hasil clustering
# Menyimpan scatter plot clustering
png("hasil_clustering.png",
    width = 1000,
    height = 700,
    res = 120)

plot(data_cluster$Annual.Income..k..,
     data_cluster$Spending.Score..1.100.,
     col = data_cluster$Cluster,
     pch = 19,
     xlab = "Annual Income (k$)",
     ylab = "Spending Score (1-100)",
     main = "Hasil Clustering K-Means (k = 4)")

legend("topright",
       legend = paste("Cluster", 1:4),
       col = 1:4,
       pch = 19)

dev.off()

# Menghitung profil setiap cluster
profil_cluster <- aggregate(
  data_cluster[, c("Age",
                   "Annual.Income..k..",
                   "Spending.Score..1.100.")],
  by = list(Cluster = data_cluster$Cluster),
  FUN = mean
)

# Menampilkan profil cluster
print(profil_cluster)

# Mengubah profil menjadi matriks
profil_matrix <- as.matrix(profil_cluster[, -1])
rownames(profil_matrix) <- paste("Cluster", profil_cluster$Cluster)

# Visualisasi profil cluster
png("mall_customer_profil.png",
    width = 1000,
    height = 700,
    res = 120)

barplot(t(profil_matrix),
        beside = TRUE,
        col = c("skyblue", "lightgreen",
                "salmon", "orange"),
        names.arg = rownames(profil_matrix),
        main = "Profil Rata-rata Setiap Cluster",
        ylab = "Nilai Rata-rata",
        legend.text = colnames(profil_matrix),
        args.legend = list(x = "topright", cex = 0.7))

dev.off()

# Menyimpan tabel profil cluster
write.csv(profil_cluster,
          "profil_cluster.csv",
          row.names = FALSE)

# Menyimpan hasil clustering ke CSV
write.csv(data_cluster,
          "mall_customer_clustered.csv",
          row.names = FALSE)

