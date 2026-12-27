#UPRAK SAINS DATA
#Nama: Alief Munawar
#NIM: F1A224003
#Kelas: A

# 0. PERSIAPAN
set.seed(123)
options(stringsAsFactors = FALSE, scipen = 999)

packages <- c("ggplot2", "rpart")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
suppressPackageStartupMessages({
  library(ggplot2)
  library(rpart)
})

out_dir <- "output_paket_C"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# Fungsi bantuan
section <- function(x) {
  cat("\n\n", paste(rep("=", 70), collapse = ""), "\n", x, "\n",
      paste(rep("=", 70), collapse = ""), "\n", sep = "")
}
show_structure <- function(data, nama) {
  cat("\n---", nama, "---\n")
  cat("Dimensi:", nrow(data), "baris x", ncol(data), "kolom\n")
  cat("Nama variabel:\n"); print(names(data))
  cat("Struktur:\n"); str(data)
  cat("Ringkasan statistik:\n"); print(summary(data))
}
mode_value <- function(x) {
  z <- x[!is.na(x) & x != ""]
  if (length(z) == 0) return(NA)
  names(which.max(table(z)))
}

# 1. DATA COLLECTION DAN EDA
section("1. DATA COLLECTION DAN EXPLORATORY DATA ANALYSIS")

url_profil <- "https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/profil_belajar_siswa.csv"
url_nilai  <- "https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/nilai_siswa.csv"
url_ads    <- "https://raw.githubusercontent.com/YBIFoundation/Dataset/main/Advertising.csv"

profil_raw <- read.csv(url_profil, na.strings = c("", "NA", "NULL"), check.names = FALSE)
nilai_raw  <- read.csv(url_nilai, na.strings = c("", "NA", "NULL"), check.names = FALSE)
ads_raw    <- read.csv(url_ads, na.strings = c("", "NA", "NULL"), check.names = FALSE)

show_structure(profil_raw, "PROFIL BELAJAR SISWA")
show_structure(nilai_raw, "NILAI SISWA")
show_structure(ads_raw, "ADVERTISING")

cat("\nFrekuensi variabel kategorik profil:\n")
for (v in names(profil_raw)[sapply(profil_raw, function(x) is.character(x) || is.factor(x))]) {
  cat("\nVariabel:", v, "\n"); print(table(profil_raw[[v]], useNA = "ifany"))
}
cat("\nStatistik deskriptif variabel numerik profil:\n")
print(summary(profil_raw[sapply(profil_raw, is.numeric)]))

cat("\nFrekuensi variabel kategorik nilai siswa:\n")
for (v in names(nilai_raw)[sapply(nilai_raw, function(x) is.character(x) || is.factor(x))]) {
  cat("\nVariabel:", v, "\n"); print(head(sort(table(nilai_raw[[v]], useNA = "ifany"), decreasing = TRUE), 20))
}
cat("\nStatistik deskriptif numerik nilai siswa:\n")
print(summary(nilai_raw[sapply(nilai_raw, is.numeric)]))

# 2. DATA CLEANING DAN FEATURE ENGINEERING
section("2. DATA CLEANING DAN FEATURE ENGINEERING")

# Salin data agar sumber mentah tetap utuh
profil <- profil_raw
nilai <- nilai_raw
ads <- ads_raw

# Rapikan nama dan teks karakter
clean_text <- function(x) {
  if (is.character(x)) {
    x <- trimws(x)
    x[x == ""] <- NA
  }
  x
}
profil[] <- lapply(profil, clean_text)
nilai[]  <- lapply(nilai, clean_text)
ads[]    <- lapply(ads, clean_text)

# Konversi kolom numerik profil dan nilai berdasarkan nama kolom
num_profil <- intersect(c("Kehadiran_Persen", "Jam_Belajar_Per_Minggu",
                          "Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1"), names(profil))
for (v in num_profil) profil[[v]] <- suppressWarnings(as.numeric(profil[[v]]))
num_nilai <- intersect(c("Semester", "Nilai_Tugas", "Nilai_UTS", "Nilai_UAS", "Nilai_Akhir"), names(nilai))
for (v in num_nilai) nilai[[v]] <- suppressWarnings(as.numeric(nilai[[v]]))
num_ads <- intersect(c("TV", "Radio", "Newspaper", "Sales", "ID"), names(ads))
for (v in num_ads) ads[[v]] <- suppressWarnings(as.numeric(ads[[v]]))

# Pemeriksaan kualitas data sebelum penanganan
quality_report <- function(data, nama) {
  cat("\nKualitas data -", nama, "\n")
  cat("Missing value per kolom:\n"); print(colSums(is.na(data)))
  cat("Jumlah baris duplikat:", sum(duplicated(data)), "\n")
}
quality_report(profil, "Profil")
quality_report(nilai, "Nilai")
quality_report(ads, "Advertising")

# Hapus duplikasi baris identik
profil <- unique(profil)
nilai <- unique(nilai)
ads <- unique(ads)

# Nilai di luar rentang logis diubah menjadi NA, kemudian diimputasi
if ("Kehadiran_Persen" %in% names(profil)) {
  profil$Kehadiran_Persen[profil$Kehadiran_Persen < 0 | profil$Kehadiran_Persen > 100] <- NA
}
if ("Jam_Belajar_Per_Minggu" %in% names(profil)) {
  profil$Jam_Belajar_Per_Minggu[profil$Jam_Belajar_Per_Minggu < 0 | profil$Jam_Belajar_Per_Minggu > 168] <- NA
}
for (v in intersect(c("Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1"), names(profil))) {
  profil[[v]][profil[[v]] < 0 | profil[[v]] > 100] <- NA
}
for (v in intersect(c("Nilai_Tugas", "Nilai_UTS", "Nilai_UAS", "Nilai_Akhir"), names(nilai))) {
  nilai[[v]][nilai[[v]] < 0 | nilai[[v]] > 100] <- NA
}
for (v in intersect(c("TV", "Radio", "Newspaper", "Sales"), names(ads))) {
  ads[[v]][ads[[v]] < 0] <- NA
}

# Imputasi numerik dengan median; kategorik dengan modus.
impute_data <- function(data) {
  for (v in names(data)) {
    if (anyNA(data[[v]])) {
      if (is.numeric(data[[v]])) {
        med <- median(data[[v]], na.rm = TRUE)
        if (!is.finite(med)) med <- 0
        data[[v]][is.na(data[[v]])] <- med
      } else {
        if (is.factor(data[[v]])) data[[v]] <- as.character(data[[v]])
        mv <- mode_value(data[[v]])
        if (is.na(mv)) mv <- "Tidak diketahui"
        data[[v]][is.na(data[[v]])] <- mv
      }
    }
  }
  data
}
profil <- impute_data(profil)
nilai <- impute_data(nilai)
ads <- impute_data(ads)

# Fitur baru minimal dua: kelompok jam belajar dan kategori kehadiran
if ("Jam_Belajar_Per_Minggu" %in% names(profil)) {
  profil$Kelompok_Jam_Belajar <- cut(
    profil$Jam_Belajar_Per_Minggu,
    breaks = c(-Inf, 5, 10, Inf),
    labels = c("Rendah", "Sedang", "Tinggi"), right = TRUE
  )
}
if ("Kehadiran_Persen" %in% names(profil)) {
  profil$Kategori_Kehadiran <- cut(
    profil$Kehadiran_Persen,
    breaks = c(-Inf, 75, 85, Inf),
    labels = c("Rendah", "Sedang", "Tinggi"), right = TRUE
  )
}

# Agregasi nilai Semester 1 per NIS agar dapat digabung tanpa kebocoran
# informasi Semester 2 ke model klasifikasi.
if (all(c("NIS", "Semester") %in% names(nilai))) {
  nilai_smt1 <- nilai[nilai$Semester == 1, , drop = FALSE]
  grade_vars <- intersect(c("Nilai_Tugas", "Nilai_UTS", "Nilai_UAS", "Nilai_Akhir"), names(nilai_smt1))
  if (length(grade_vars) > 0) {
    grade_smt1 <- aggregate(nilai_smt1[grade_vars],
                            by = list(NIS = nilai_smt1$NIS),
                            FUN = function(x) mean(x, na.rm = TRUE))
    names(grade_smt1)[-1] <- paste0("Agregat_Smt1_", names(grade_smt1)[-1])
    profil <- merge(profil, grade_smt1, by = "NIS", all.x = TRUE, sort = FALSE)
  }
}

# Bersihkan kembali hasil penggabungan dan ekspor data hasil cleaning
profil <- impute_data(profil)
write.csv(profil, file.path(out_dir, "student_integrated.csv"), row.names = FALSE)
write.csv(profil_raw, file.path(out_dir, "profil_raw_copy.csv"), row.names = FALSE)
write.csv(nilai, file.path(out_dir, "nilai_cleaned.csv"), row.names = FALSE)
write.csv(ads, file.path(out_dir, "advertising_cleaned.csv"), row.names = FALSE)

cat("\nDimensi setelah cleaning dan integrasi:\n"); print(dim(profil))
cat("Missing value setelah cleaning:\n"); print(colSums(is.na(profil)))

# 3. SUPERVISED LEARNING: KLASIFIKASI DAN REGRESI -------------------
section("3. SUPERVISED LEARNING: KLASIFIKASI DAN REGRESI")

# 3A. Klasifikasi Status_Smt2 menggunakan decision tree
if (!"Status_Smt2" %in% names(profil)) stop("Kolom Status_Smt2 tidak ditemukan pada dataset profil.")
profil$Status_Smt2 <- factor(profil$Status_Smt2)

# Stratified split 80:20
stratified_split <- function(y, prop = 0.8) {
  train_idx <- unlist(lapply(split(seq_along(y), y), function(idx) {
    n <- max(1, floor(length(idx) * prop))
    sample(idx, n)
  }))
  sort(unique(train_idx))
}
idx_train <- stratified_split(profil$Status_Smt2, 0.8)
train_cls <- profil[idx_train, , drop = FALSE]
test_cls  <- profil[-idx_train, , drop = FALSE]

# Identitas NIS tidak dipakai sebagai prediktor
predictors <- setdiff(names(profil), c("NIS", "Status_Smt2"))
# Kolom dengan satu nilai unik tidak informatif untuk pemodelan
predictors <- predictors[sapply(profil[predictors], function(x) length(unique(x)) > 1)]
form_cls <- reformulate(predictors, response = "Status_Smt2")
model_klasifikasi <- rpart(form_cls, data = train_cls, method = "class",
                           control = rpart.control(cp = 0.01, minsplit = 10))

pred_cls <- predict(model_klasifikasi, newdata = test_cls, type = "class")
actual <- factor(test_cls$Status_Smt2, levels = levels(profil$Status_Smt2))
pred_cls <- factor(pred_cls, levels = levels(profil$Status_Smt2))
cm <- table(Aktual = actual, Prediksi = pred_cls)
cat("\nConfusion matrix klasifikasi:\n"); print(cm)

accuracy <- sum(diag(cm)) / sum(cm)
positive_class <- if ("Perlu Pendampingan" %in% levels(actual)) "Perlu Pendampingan" else levels(actual)[2]
tp <- if (positive_class %in% rownames(cm) && positive_class %in% colnames(cm)) cm[positive_class, positive_class] else 0
fp <- if (positive_class %in% colnames(cm)) sum(cm[, positive_class]) - tp else 0
fn <- if (positive_class %in% rownames(cm)) sum(cm[positive_class, ]) - tp else 0
precision <- if ((tp + fp) == 0) 0 else tp / (tp + fp)
recall <- if ((tp + fn) == 0) 0 else tp / (tp + fn)
f1 <- if ((precision + recall) == 0) 0 else 2 * precision * recall / (precision + recall)
classification_metrics <- data.frame(
  Accuracy = accuracy, Precision = precision, Recall = recall, F1_Score = f1,
  Kelas_Positif = positive_class
)
cat("\nMetrik klasifikasi (kelas positif:", positive_class, "):\n")
print(classification_metrics)
classification_predictions <- data.frame(
  NIS = if ("NIS" %in% names(test_cls)) test_cls$NIS else seq_len(nrow(test_cls)),
  Aktual = actual, Prediksi = pred_cls,
  Benar = actual == pred_cls
)
write.csv(classification_predictions,
          file.path(out_dir, "classification_predictions.csv"), row.names = FALSE)
write.csv(classification_metrics,
          file.path(out_dir, "classification_metrics.csv"), row.names = FALSE)

# Visualisasi confusion matrix
cm_df <- as.data.frame(cm)
p_cm <- ggplot(cm_df, aes(x = Prediksi, y = Aktual, fill = Freq)) +
  geom_tile(color = "white") + geom_text(aes(label = Freq), size = 5) +
  scale_fill_gradient(low = "#DCEAF7", high = "#174A7E") +
  labs(title = "Confusion Matrix - Decision Tree", x = "Prediksi", y = "Aktual") +
  theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "confusion_matrix.png"), p_cm, width = 7, height = 5, dpi = 300)

# 3B. Regresi linear Advertising dengan target Sales
if (!all(c("Sales", "TV", "Radio", "Newspaper") %in% names(ads))) {
  stop("Kolom TV, Radio, Newspaper, atau Sales tidak ditemukan pada Advertising.")
}
set.seed(123)
idx_ads <- sample(seq_len(nrow(ads)), size = floor(0.8 * nrow(ads)))
train_ads <- ads[idx_ads, , drop = FALSE]
test_ads <- ads[-idx_ads, , drop = FALSE]
model_regresi <- lm(Sales ~ TV + Radio + Newspaper, data = train_ads)
pred_sales <- predict(model_regresi, newdata = test_ads)
mae <- mean(abs(test_ads$Sales - pred_sales))
rmse <- sqrt(mean((test_ads$Sales - pred_sales)^2))
r_squared <- 1 - sum((test_ads$Sales - pred_sales)^2) /
  sum((test_ads$Sales - mean(test_ads$Sales))^2)
regression_metrics <- data.frame(MAE = mae, RMSE = rmse, R_Squared = r_squared)
cat("\nRingkasan model regresi:\n"); print(summary(model_regresi))
cat("\nMetrik regresi pada data testing:\n"); print(regression_metrics)
write.csv(regression_metrics, file.path(out_dir, "regression_metrics.csv"), row.names = FALSE)
regression_predictions <- data.frame(Aktual = test_ads$Sales, Prediksi = as.numeric(pred_sales))
write.csv(regression_predictions, file.path(out_dir, "regression_predictions.csv"), row.names = FALSE)

p_reg <- ggplot(regression_predictions, aes(x = Aktual, y = Prediksi)) +
  geom_point(color = "#176B87", size = 2.5, alpha = 0.8) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  labs(title = "Regresi Advertising: Aktual vs Prediksi Sales",
       x = "Sales Aktual", y = "Sales Prediksi") +
  theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "regression_actual_vs_predicted.png"), p_reg,
       width = 7, height = 5, dpi = 300)

# 4. UNSUPERVISED LEARNING: CLUSTERING
section("4. UNSUPERVISED LEARNING: CLUSTERING SISWA")

# Target Status_Smt2 dan identitas NIS tidak digunakan dalam clustering.
cluster_vars <- intersect(c("Kehadiran_Persen", "Jam_Belajar_Per_Minggu",
                            "Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1",
                            "Agregat_Smt1_Nilai_Tugas", "Agregat_Smt1_Nilai_UTS",
                            "Agregat_Smt1_Nilai_UAS", "Agregat_Smt1_Nilai_Akhir"), names(profil))
if (length(cluster_vars) < 2) stop("Variabel numerik untuk clustering kurang dari dua.")
cluster_data <- profil[cluster_vars]
cluster_data[] <- lapply(cluster_data, function(x) as.numeric(as.character(x)))
for (v in names(cluster_data)) {
  cluster_data[[v]][is.na(cluster_data[[v]])] <- median(cluster_data[[v]], na.rm = TRUE)
}
cluster_scaled <- scale(cluster_data)
set.seed(123)
# Dua cluster untuk membedakan dua kelompok profil siswa
km <- kmeans(cluster_scaled, centers = 2, nstart = 25)
student_clustered <- profil
student_clustered$Cluster <- factor(km$cluster)
write.csv(student_clustered, file.path(out_dir, "student_clustered.csv"), row.names = FALSE)
cat("\nJumlah anggota setiap cluster:\n"); print(table(student_clustered$Cluster))
cat("\nRata-rata variabel numerik per cluster:\n")
print(aggregate(cluster_data, by = list(Cluster = student_clustered$Cluster), FUN = mean))

# Visualisasi cluster menggunakan dua komponen utama (PCA) jika tersedia
pca <- prcomp(cluster_scaled, center = FALSE, scale. = FALSE)
pca_df <- data.frame(PC1 = pca$x[, 1], PC2 = pca$x[, 2],
                     Cluster = student_clustered$Cluster)
p_cluster <- ggplot(pca_df, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(size = 2.5, alpha = 0.8) +
  labs(title = "Hasil Clustering Profil Belajar Siswa (K-Means)",
       x = "Komponen Utama 1", y = "Komponen Utama 2") +
  theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "student_clustering.png"), p_cluster,
       width = 7, height = 5, dpi = 300)

# 5. VALIDASI EKSEKUSI DAN EKSPOR
section("5. VALIDASI EKSEKUSI DAN EKSPOR")

required_files <- c(
  "student_integrated.csv", "nilai_cleaned.csv", "advertising_cleaned.csv",
  "student_clustered.csv", "classification_predictions.csv",
  "regression_metrics.csv", "confusion_matrix.png",
  "regression_actual_vs_predicted.png", "student_clustering.png"
)
validation <- data.frame(
  Nama_File = required_files,
  Berhasil_Dibuat = file.exists(file.path(out_dir, required_files))
)
print(validation)
cat("\nSeluruh artefak disimpan pada folder:", normalizePath(out_dir), "\n")
cat("\nPipeline Paket C selesai dijalankan.\n")
