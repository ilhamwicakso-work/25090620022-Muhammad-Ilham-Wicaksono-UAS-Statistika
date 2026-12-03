# =====================================================================
# Tugas Akhir (UAS) Statistika
# Hubungan Suhu Udara Lingkungan (AT) dengan Daya Listrik Keluaran (PE)
# Combined Cycle Power Plant — Analisis Korelasi dan Regresi Linier Sederhana
#
# Penulis : Muhammad Ilham Wicaksono (25090620022)
# Dataset : UCI Machine Learning Repository — Combined Cycle Power Plant
#           https://archive.ics.uci.edu/dataset/294/combined+cycle+power+plant
# Cara menjalankan: set working directory ke folder project ini
#   (berisi folder data/), lalu jalankan seluruh skrip (Ctrl+Shift+Enter
#   di RStudio) atau dari terminal:  Rscript analisis_CCPP.R
# =====================================================================

# =====================================
# 1. Load Required Packages
# =====================================
# readxl dipakai untuk membaca berkas .xlsx asli dari UCI.
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
library(readxl)

alpha <- 0.05                      # taraf signifikansi
dir.create("output", showWarnings = FALSE)

# =====================================
# 2. Import Dataset
# =====================================
file_data <- "data/Folds5x2_pp.xlsx"
if (!file.exists(file_data)) stop("Berkas data tidak ditemukan. Set working directory ke folder project.")

# Sheet1 berisi seluruh 9.568 observasi; Sheet2–5 adalah data yang sama dengan urutan acak lain.
ccpp <- as.data.frame(read_excel(file_data, sheet = 1))

# =====================================
# 3. Data Exploration
# =====================================
cat("\n===== 3. EKSPLORASI DATA =====\n")
cat("Dimensi data (baris, kolom):", dim(ccpp), "\n")
str(ccpp)
cat("\nJumlah data kosong per variabel:\n"); print(colSums(is.na(ccpp)))
n_dup <- sum(duplicated(ccpp))
cat("Jumlah baris duplikat (identik di kelima variabel):", n_dup, "\n")

# Pencilan dengan aturan 1,5 x IQR (aturan yang sama dengan boxplot)
hitung_pencilan <- function(x) {
  q <- quantile(x, c(0.25, 0.75)); iqr <- q[2] - q[1]
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}
cat("Jumlah pencilan (aturan 1,5 IQR): AT =", hitung_pencilan(ccpp$AT),
    "| PE =", hitung_pencilan(ccpp$PE), "\n")
cat("Rentang AT (°C):", range(ccpp$AT), "| Rentang PE (MW):", range(ccpp$PE), "\n")

# =====================================
# 4. Data Cleaning
# =====================================
cat("\n===== 4. PEMBERSIHAN DATA =====\n")
# Baris yang identik pada kelima variabel dianggap pencatatan ganda dan dihapus
# agar satu kondisi operasi tidak terhitung dua kali.
data <- ccpp[!duplicated(ccpp), c("AT", "PE")]
cat("Observasi sebelum pembersihan:", nrow(ccpp), "\n")
cat("Observasi setelah duplikat dihapus:", nrow(data), "\n")
# Pencilan TIDAK dihapus: seluruh nilai berada pada rentang fisik yang wajar
# (suhu udara dan daya keluaran pembangkit pada beban penuh).

# =====================================
# 5. Descriptive Statistics
# =====================================
cat("\n===== 5. STATISTIK DESKRIPTIF =====\n")
deskriptif <- function(x) {
  c(n = length(x), Mean = mean(x), Median = median(x), SD = sd(x),
    Varians = var(x), Min = min(x), Q1 = unname(quantile(x, 0.25)),
    Q3 = unname(quantile(x, 0.75)), Max = max(x),
    Skewness = mean((x - mean(x))^3) / sd(x)^3)
}
tabel_deskriptif <- rbind(`AT (°C)` = deskriptif(data$AT), `PE (MW)` = deskriptif(data$PE))
print(round(tabel_deskriptif, 3))
write.csv(round(tabel_deskriptif, 2), "output/Tabel1_deskriptif.csv")

# =====================================
# 6. Normality Testing
# =====================================
cat("\n===== 6. UJI NORMALITAS =====\n")
# shapiro.test() di R hanya menerima 3 <= n <= 5000, sehingga diuji pada
# subsampel acak 5.000 observasi (seed tetap agar hasil dapat diulang).
set.seed(2025)
idx <- sample(nrow(data), 5000)
sw_AT <- shapiro.test(data$AT[idx])
sw_PE <- shapiro.test(data$PE[idx])
print(sw_AT); print(sw_PE)
cat("Keputusan normalitas AT:", ifelse(sw_AT$p.value <= alpha, "Tolak H0 (tidak normal)", "Gagal tolak H0 (normal)"), "\n")
cat("Keputusan normalitas PE:", ifelse(sw_PE$p.value <= alpha, "Tolak H0 (tidak normal)", "Gagal tolak H0 (normal)"), "\n")

# =====================================
# 7. Hypothesis Testing
# =====================================
cat("\n===== 7. UJI HIPOTESIS =====\n")
# H0: rho = 0 (tidak ada korelasi AT–PE)  vs  H1: rho != 0
# Uji utama: korelasi Spearman (non-parametrik) karena asumsi normalitas
# tidak terpenuhi; korelasi Pearson dilaporkan sebagai pembanding dan
# dasar ukuran kekuatan hubungan linier.
uji_spearman <- cor.test(data$AT, data$PE, method = "spearman", exact = FALSE)
uji_pearson  <- cor.test(data$AT, data$PE, method = "pearson")
print(uji_spearman); print(uji_pearson)

# Regresi linier sederhana: PE = b0 + b1*AT
# H0: beta1 = 0  vs  H1: beta1 != 0
model <- lm(PE ~ AT, data = data)
print(summary(model))
cat("Selang kepercayaan 95% koefisien:\n"); print(confint(model, level = 0.95))

# Diagnostik residual (normalitas residual pada subsampel yang sama)
sw_res <- shapiro.test(residuals(model)[idx])
print(sw_res)

# Prediksi daya keluaran pada suhu tertentu (di dalam rentang data)
suhu_baru <- data.frame(AT = c(15, 25, 30))
prediksi  <- predict(model, newdata = suhu_baru, interval = "confidence")
cat("Prediksi rata-rata PE (MW) beserta SK 95%:\n"); print(cbind(suhu_baru, round(prediksi, 2)))

# Analisis sensitivitas: korelasi pada data asli (duplikat tidak dihapus)
cat("\nSensitivitas — data asli tanpa penghapusan duplikat (n =", nrow(ccpp), "):\n")
cat("  Pearson r  =", round(cor(ccpp$AT, ccpp$PE), 4), "\n")
cat("  Spearman rho =", round(cor(ccpp$AT, ccpp$PE, method = "spearman"), 4), "\n")

# =====================================
# 8. Data Visualization
# =====================================
# Ukuran gambar disesuaikan dengan lebar satu kolom paper (~8,2 cm), huruf 8 pt.
simpan_png <- function(file, tinggi_in) png(file, width = 3.3, height = tinggi_in, units = "in", res = 300, pointsize = 8)

# Gambar 1: histogram dan Q-Q plot (dasar penilaian normalitas)
simpan_png("output/Gambar1_normalitas.png", 3.2)
par(mfrow = c(2, 2), mar = c(3.2, 3.2, 1.6, 0.6), mgp = c(2, 0.6, 0), cex = 1, cex.main = 1)
hist(data$AT, breaks = 30, col = "steelblue", border = "white",
     main = "(a) Histogram AT", xlab = "Suhu udara AT (°C)", ylab = "Frekuensi")
hist(data$PE, breaks = 30, col = "darkorange", border = "white",
     main = "(b) Histogram PE", xlab = "Daya keluaran PE (MW)", ylab = "Frekuensi")
qqnorm(data$AT, pch = 20, cex = 0.25, col = "steelblue", main = "(c) Q-Q plot AT",
       xlab = "Kuantil teoretis", ylab = "Kuantil sampel"); qqline(data$AT, lwd = 1.5)
qqnorm(data$PE, pch = 20, cex = 0.25, col = "darkorange", main = "(d) Q-Q plot PE",
       xlab = "Kuantil teoretis", ylab = "Kuantil sampel"); qqline(data$PE, lwd = 1.5)
invisible(dev.off())

# Gambar 2: scatter plot AT vs PE dengan garis regresi
simpan_png("output/Gambar2_scatter_regresi.png", 2.5)
par(mar = c(3.2, 3.2, 0.6, 0.6), mgp = c(2, 0.6, 0))
plot(data$AT, data$PE, pch = 20, cex = 0.25, col = rgb(0.27, 0.51, 0.71, 0.35),
     xlab = "Suhu udara lingkungan AT (°C)", ylab = "Daya listrik keluaran PE (MW)")
abline(model, col = "firebrick", lwd = 2)
legend("topright", bty = "n", lwd = 2, col = "firebrick",
       legend = sprintf("PE = %.2f - %.4f AT", coef(model)[1], abs(coef(model)[2])))
invisible(dev.off())

# Gambar 3: diagnostik residual regresi
simpan_png("output/Gambar3_residual.png", 1.75)
par(mfrow = c(1, 2), mar = c(3.2, 3.2, 1.6, 0.6), mgp = c(2, 0.6, 0), cex = 1, cex.main = 1)
plot(fitted(model), residuals(model), pch = 20, cex = 0.25, col = rgb(0.3, 0.3, 0.3, 0.4),
     main = "(a) Residual vs prediksi", xlab = "Nilai prediksi PE (MW)", ylab = "Residual (MW)")
abline(h = 0, col = "firebrick", lwd = 1.5)
qqnorm(residuals(model), pch = 20, cex = 0.25, main = "(b) Q-Q plot residual",
       xlab = "Kuantil teoretis", ylab = "Kuantil sampel"); qqline(residuals(model), col = "firebrick", lwd = 1.5)
invisible(dev.off())
cat("\nGambar tersimpan di folder output/.\n")

# =====================================
# 9. Final Statistical Summary
# =====================================
cat("\n===== 9. RINGKASAN HASIL =====\n")
s <- summary(model)
ringkasan <- data.frame(
  Uji = c("Shapiro-Wilk AT", "Shapiro-Wilk PE", "Spearman AT-PE", "Pearson AT-PE",
          "Regresi: slope AT", "Shapiro-Wilk residual"),
  Statistik = c(sprintf("W = %.4f", sw_AT$statistic), sprintf("W = %.4f", sw_PE$statistic),
                sprintf("rho = %.4f", uji_spearman$estimate),
                sprintf("r = %.4f; t = %.2f; df = %d", uji_pearson$estimate, uji_pearson$statistic, uji_pearson$parameter),
                sprintf("b1 = %.4f; t = %.2f; df = %d", coef(model)[2], s$coefficients[2, 3], s$df[2]),
                sprintf("W = %.4f", sw_res$statistic)),
  p = c(sw_AT$p.value, sw_PE$p.value, uji_spearman$p.value, uji_pearson$p.value,
        s$coefficients[2, 4], sw_res$p.value)
)
ringkasan$Keputusan <- ifelse(ringkasan$p <= alpha, "Tolak H0", "Gagal tolak H0")
# p-value di bawah presisi mesin (~2.2e-16) dicetak sebagai "< 2.2e-16", sama seperti output cor.test()/lm()
ringkasan$p <- format.pval(ringkasan$p, digits = 4, eps = .Machine$double.eps)
print(ringkasan, row.names = FALSE)
write.csv(ringkasan, "output/Tabel2_ringkasan_uji.csv", row.names = FALSE)
cat(sprintf("R-squared = %.4f | Adjusted R-squared = %.4f | SE residual = %.3f MW\n",
            s$r.squared, s$adj.r.squared, s$sigma))
