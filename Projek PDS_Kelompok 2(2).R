# ==============================================================================
# 1. LIBRARY YANG DIBUTUHKAN
# ==============================================================================
library(readxl)
library(dplyr)
library(corrplot)
library(agricolae)

# ==============================================================================
# 2. MEMUAT DATA MENTAH
# ==============================================================================
raw_data <- read_excel("C:/Users/Hype GLK/OneDrive/Dokumen/Arsip Mata Kuliah Semester 3/Pengantar Data Sains/PROYEK/Raw Data of Invertase-producing bacteria.xlsx")
print(raw_data)

# ==============================================================================
# 3. PEMERIKSAAN KUALITAS DATA (MISSING VALUE, DUPLIKASI, TIPE DATA)
# ==============================================================================
colSums(is.na(raw_data))
sum(duplicated(raw_data))

dup_keys <- raw_data %>%
  count(PERLAKUAN, ULANGAN, WAKTU) %>%
  filter(n > 1)
print(dup_keys)

str(raw_data)
summary(raw_data)

# ==============================================================================
# 4. PEMBERSIHAN DAN TRANSFORMASI DATA
# ==============================================================================
clean_data <- raw_data %>%
  mutate(
    Environment = factor(
      PERLAKUAN,
      levels = c("A", "B", "C", "D"),
      labels = c(
        "Sumedang-Dry Fields",
        "Sumedang-Paddy Field",
        "Bandung-Dry Fields",
        "Bandung-Paddy Field"
      )
    ),
    Replication = factor(ULANGAN),
    Storage_Time = factor(
      WAKTU,
      levels = c(1, 2, 3),
      labels = c("M0", "M2", "M4"),
      ordered = TRUE
    )
  ) %>%
  rename(
    GL = GM0,
    SC = SM0,
    FR = FM0,
    BI = BM0,
    AI = AM0
  ) %>%
  select(
    Environment, Replication, Storage_Time,
    GL, SC, FR, BI, AI,
    PERLAKUAN, ULANGAN, WAKTU
  )

stopifnot(sum(is.na(clean_data)) == 0)
write.csv(clean_data, "cleaned_cilembu_data.csv", row.names = FALSE)
print(clean_data)

# ==============================================================================
# 5. STATISTIK DESKRIPTIF & OUTLIER
# ==============================================================================
vars_respon <- c("GL", "SC", "FR", "BI", "AI")

# A. Keseluruhan (n = 36)
desc_overall <- lapply(vars_respon, function(v) {
  x <- clean_data[[v]]
  data.frame(
    Variabel = v,
    n = length(x),
    Mean = mean(x),
    SD = sd(x),
    Median = median(x),
    IQR = IQR(x),
    Min = min(x),
    Max = max(x)
  )
}) %>% bind_rows()
print(desc_overall)

# Cek nilai outlier (1.5 * IQR) per variabel respons
cat("CEK OUTLIER (1.5 x IQR) \n")
print(boxplot.stats(clean_data$GL)$out)
print(boxplot.stats(clean_data$SC)$out)
print(boxplot.stats(clean_data$FR)$out)
print(boxplot.stats(clean_data$BI)$out)
print(boxplot.stats(clean_data$AI)$out)

# B. Berdasarkan waktu penyimpanan (M0, M2, M4)
desc_by_time <- clean_data %>%
  group_by(Storage_Time) %>%
  summarise(
    n = n(),
    across(
      all_of(vars_respon),
      list(mean = mean, sd = sd, median = median),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )
print(desc_by_time)

# C. Berdasarkan lingkungan penanaman
desc_by_env <- clean_data %>%
  group_by(Environment) %>%
  summarise(
    n = n(),
    across(
      all_of(vars_respon),
      list(mean = mean, sd = sd, median = median),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )
print(desc_by_env)

# D. Berdasarkan kombinasi waktu x lingkungan (n = 3 per sel)
desc_by_cell <- clean_data %>%
  group_by(Storage_Time, Environment) %>%
  summarise(
    n = n(),
    across(
      all_of(vars_respon),
      list(mean = mean, sd = sd),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )
print(desc_by_cell)

# ==============================================================================
# 6. VISUALISASI GL, SC, FR, BI, DAN AI
# ==============================================================================
# A. Boxplot Sebaran per Waktu Penyimpanan (M0, M2, M4)
boxplot(GL ~ Storage_Time, data = clean_data,
        main = "Sebaran Kadar Glukosa (GL) per Waktu Penyimpanan",
        xlab = "Waktu Penyimpanan",
        ylab = "Glukosa (GL)",
        col  = c("pink1", "green", "blue2"))

boxplot(SC ~ Storage_Time, data = clean_data,
        main = "Sebaran Kadar Sukrosa (SC) per Waktu Penyimpanan",
        xlab = "Waktu Penyimpanan",
        ylab = "Sukrosa (SC)",
        col  = c("pink1", "green", "blue2"))

boxplot(FR ~ Storage_Time, data = clean_data,
        main = "Sebaran Kadar Fruktosa (FR) per Waktu Penyimpanan",
        xlab = "Waktu Penyimpanan",
        ylab = "Fruktosa (FR)",
        col  = c("pink1", "green", "blue2"))

boxplot(BI ~ Storage_Time, data = clean_data,
        main = "Sebaran Jumlah Bakteri (BI) per Waktu Penyimpanan",
        xlab = "Waktu Penyimpanan",
        ylab = "Jumlah Bakteri (BI)",
        col  = c("pink1", "green", "blue2"))

boxplot(AI ~ Storage_Time, data = clean_data,
        main = "Sebaran Aktivitas Bakteri (AI) per Waktu Penyimpanan",
        xlab = "Waktu Penyimpanan",
        ylab = "Aktivitas Bakteri (AI)",
        col  = c("pink1", "green", "blue"))


# ==============================================================================
# 7. MATRIKS KORELASI & UJI SIGNIFIKANSI (GL, SC, FR, BI, AI)
# ==============================================================================
mat_kor <- cor(clean_data[, c("GL", "SC", "FR", "BI", "AI")])
round(mat_kor, 2)

corrplot(mat_kor,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         tl.col = "black",
         number.cex = 0.9,
         col = colorRampPalette(c("blue", "white", "red"))(200))

# Uji signifikansi korelasi Pearson pada pasangan kunci
cor.test(clean_data$GL, clean_data$FR)
cor.test(clean_data$GL, clean_data$BI)
cor.test(clean_data$FR, clean_data$BI)
cor.test(clean_data$BI, clean_data$AI)
cor.test(clean_data$SC, clean_data$FR)

# ==============================================================================
# 8. UJI ANOVA & NILAI F-TABEL (alpha = 0.05)
# ==============================================================================
data_uji <- clean_data %>%
  mutate(Storage_Time = factor(as.character(Storage_Time), levels = c("M0", "M2", "M4")))

alpha <- 0.05
df_env  <- nlevels(data_uji$Environment) - 1
df_time <- nlevels(data_uji$Storage_Time) - 1
df_int  <- df_env * df_time
df_galat <- 22

Ftabel_env  <- qf(1 - alpha, df_env, df_galat)
Ftabel_time <- qf(1 - alpha, df_time, df_galat)
Ftabel_int  <- qf(1 - alpha, df_int, df_galat)
Ftabel_env
Ftabel_time
Ftabel_int

# 1. ANOVA Glukosa (GL)
model_GL <- aov(GL ~ Environment * Storage_Time + Replication, data = data_uji)
summary(model_GL)

# 2. ANOVA Sukrosa (SC)
model_SC <- aov(SC ~ Environment * Storage_Time + Replication, data = data_uji)
summary(model_SC)

# 3. ANOVA Fruktosa (FR)
model_FR <- aov(FR ~ Environment * Storage_Time + Replication, data = data_uji)
summary(model_FR)

# 4. ANOVA Jumlah Bakteri (BI)
model_BI <- aov(BI ~ Environment * Storage_Time + Replication, data = data_uji)
summary(model_BI)

# 5. ANOVA Aktivitas Bakteri (AI)
model_AI <- aov(AI ~ Environment * Storage_Time + Replication, data = data_uji)
summary(model_AI)

# ==============================================================================
# 9. UJI ASUMSI ANOVA (SHAPIRO-WILK, Q-Q PLOT, RESIDUAL VS FITTED & BARTLETT)
# ==============================================================================
# 1. Asumsi Glukosa (GL)
residuals_GL <- residuals(model_GL)
shap_GL <- shapiro.test(residuals_GL)
shap_GL

qqnorm(residuals_GL, main = "Normal Q-Q Plot Residual Glukosa (GL)")
qqline(residuals_GL)
plot(model_GL, which = 1, main = "Residuals vs Fitted Glukosa (GL)")

bartlett_GL_env <- bartlett.test(GL ~ Environment, data = data_uji)
bartlett_GL_env
bartlett_GL_time <- bartlett.test(GL ~ Storage_Time, data = data_uji)
bartlett_GL_time
bartlett_GL_int <- bartlett.test(GL ~ interaction(Environment, Storage_Time), data = data_uji)
bartlett_GL_int

# 2. Asumsi Sukrosa (SC)
residuals_SC <- residuals(model_SC)
shap_SC <- shapiro.test(residuals_SC)
shap_SC

qqnorm(residuals_SC, main = "Normal Q-Q Plot Residual Sukrosa (SC)")
qqline(residuals_SC)
plot(model_SC, which = 1, main = "Residuals vs Fitted Sukrosa (SC)")

bartlett_SC_env <- bartlett.test(SC ~ Environment, data = data_uji)
bartlett_SC_env
bartlett_SC_time <- bartlett.test(SC ~ Storage_Time, data = data_uji)
bartlett_SC_time
bartlett_SC_int <- bartlett.test(SC ~ interaction(Environment, Storage_Time), data = data_uji)
bartlett_SC_int

# 3. Asumsi Fruktosa (FR)
residuals_FR <- residuals(model_FR)
shap_FR <- shapiro.test(residuals_FR)
shap_FR

qqnorm(residuals_FR, main = "Normal Q-Q Plot Residual Fruktosa (FR)")
qqline(residuals_FR)
plot(model_FR, which = 1, main = "Residuals vs Fitted Fruktosa (FR)")

bartlett_FR_env <- bartlett.test(FR ~ Environment, data = data_uji)
bartlett_FR_env
bartlett_FR_time <- bartlett.test(FR ~ Storage_Time, data = data_uji)
bartlett_FR_time
bartlett_FR_int <- bartlett.test(FR ~ interaction(Environment, Storage_Time), data = data_uji)
bartlett_FR_int

# 4. Asumsi Jumlah Bakteri (BI)
residuals_BI <- residuals(model_BI)
shap_BI <- shapiro.test(residuals_BI)
shap_BI

qqnorm(residuals_BI, main = "Normal Q-Q Plot Residual Jumlah Bakteri (BI)")
qqline(residuals_BI)
plot(model_BI, which = 1, main = "Residuals vs Fitted Jumlah Bakteri (BI)")

bartlett_BI_env <- bartlett.test(BI ~ Environment, data = data_uji)
bartlett_BI_env
bartlett_BI_time <- bartlett.test(BI ~ Storage_Time, data = data_uji)
bartlett_BI_time
bartlett_BI_int <- bartlett.test(BI ~ interaction(Environment, Storage_Time), data = data_uji)
bartlett_BI_int

# 5. Asumsi Aktivitas Bakteri (AI)
residuals_AI <- residuals(model_AI)
shap_AI <- shapiro.test(residuals_AI)
shap_AI

qqnorm(residuals_AI, main = "Normal Q-Q Plot Residual Aktivitas Bakteri (AI)")
qqline(residuals_AI)
plot(model_AI, which = 1, main = "Residuals vs Fitted Aktivitas Bakteri (AI)")

bartlett_AI_env <- bartlett.test(AI ~ Environment, data = data_uji)
bartlett_AI_env
bartlett_AI_time <- bartlett.test(AI ~ Storage_Time, data = data_uji)
bartlett_AI_time
bartlett_AI_int <- bartlett.test(AI ~ interaction(Environment, Storage_Time), data = data_uji)
bartlett_AI_int

# ==============================================================================
# 10. UJI DUNCAN (DMRT, alpha = 0.05) FAKTOR UTAMA & INTERAKSI
# ==============================================================================
# 1. Duncan untuk Glukosa (GL)
duncan_GL_env <- duncan.test(model_GL, "Environment", group = TRUE)
print(duncan_GL_env)
duncan_GL_env$groups

duncan_GL_time <- duncan.test(model_GL, "Storage_Time", group = TRUE)
print(duncan_GL_time)
duncan_GL_time$groups

duncan_GL_int <- duncan.test(model_GL, c("Environment", "Storage_Time"), group = TRUE)
print(duncan_GL_int)
duncan_GL_int$groups

# 2. Duncan untuk Sukrosa (SC)
duncan_SC_env <- duncan.test(model_SC, "Environment", group = TRUE)
print(duncan_SC_env)
duncan_SC_env$groups

duncan_SC_time <- duncan.test(model_SC, "Storage_Time", group = TRUE)
print(duncan_SC_time)
duncan_SC_time$groups

duncan_SC_int <- duncan.test(model_SC, c("Environment", "Storage_Time"), group = TRUE)
print(duncan_SC_int)
duncan_SC_int$groups

# 3. Duncan untuk Fruktosa (FR)
duncan_FR_env <- duncan.test(model_FR, "Environment", group = TRUE)
print(duncan_FR_env)
duncan_FR_env$groups

duncan_FR_time <- duncan.test(model_FR, "Storage_Time", group = TRUE)
print(duncan_FR_time)
duncan_FR_time$groups

duncan_FR_int <- duncan.test(model_FR, c("Environment", "Storage_Time"), group = TRUE)
print(duncan_FR_int)
duncan_FR_int$groups

# 4. Duncan untuk Jumlah Bakteri (BI)
duncan_BI_env <- duncan.test(model_BI, "Environment", group = TRUE)
print(duncan_BI_env)
duncan_BI_env$groups

duncan_BI_time <- duncan.test(model_BI, "Storage_Time", group = TRUE)
print(duncan_BI_time)
duncan_BI_time$groups

duncan_BI_int <- duncan.test(model_BI, c("Environment", "Storage_Time"), group = TRUE)
print(duncan_BI_int)
duncan_BI_int$groups

# 5. Duncan untuk Aktivitas Bakteri (AI)
duncan_AI_env <- duncan.test(model_AI, "Environment", group = TRUE)
print(duncan_AI_env)
duncan_AI_env$groups

duncan_AI_time <- duncan.test(model_AI, "Storage_Time", group = TRUE)
print(duncan_AI_time)
duncan_AI_time$groups

duncan_AI_int <- duncan.test(model_AI, c("Environment", "Storage_Time"), group = TRUE)
print(duncan_AI_int)
duncan_AI_int$groups
