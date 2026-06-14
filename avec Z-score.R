# =========================
# 1. Chargement du dataset
# =========================

df <- read.table("C:/Users/Hp/OneDrive/Documents/Projet clustering/R15.txt",
                 header = FALSE,
                 sep = "",
                 strip.white = TRUE)

df <- as.data.frame(df)

# Suppression éventuelle des labels
if (ncol(df) > 2) {
  df <- df[, -ncol(df)]
}

# Conversion en numérique
df[] <- lapply(df, function(x) as.numeric(as.character(x)))
df <- na.omit(df)

print(dim(df))
print(head(df))

# =========================
# 2. Normalisation Z-score
# =========================

df_z <- as.data.frame(scale(df))   # ⚠️ Normalisation Z-score
print(head(df_z))

# =========================
# 3. Visualisation
# =========================

plot(df_z, main="Dataset (Z-score)", col="blue", pch=20)

# =========================
# 4. Distance (UNE FOIS)
# =========================

dist_mat <- as.matrix(dist(df_z))

# =========================
# 5. Fonction Tau SAFE
# =========================

tau_fast_safe <- function(dist_mat, labels) {
  
  same_cluster <- outer(labels, labels, "==")
  upper <- upper.tri(dist_mat)
  
  intra <- dist_mat[same_cluster & upper]
  inter <- dist_mat[!same_cluster & upper]
  
  # 🔥 Échantillonnage pour éviter explosion mémoire
  max_sample <- 3000
  
  if (length(intra) > max_sample) {
    intra <- sample(intra, max_sample)
  }
  
  if (length(inter) > max_sample) {
    inter <- sample(inter, max_sample)
  }
  
  concordant <- 0
  discordant <- 0
  
  # Comparaison sans créer de grosse matrice
  for (d_intra in intra) {
    concordant <- concordant + sum(d_intra < inter)
    discordant <- discordant + sum(d_intra > inter)
  }
  
  if ((concordant + discordant) == 0) return(0)
  
  tau <- (concordant - discordant) / (concordant + discordant)
  
  return(tau)
}

# =========================
# 6. K-means + Tau
# =========================

kmax <- 30
set.seed(123)

tau_values <- sapply(2:kmax, function(k) {
  cl <- kmeans(df_z, centers = k, nstart = 10)$cluster
  tau_fast_safe(dist_mat, cl)
})

print(tau_values)

tau_max <- max(tau_values)
k_opt <- which.max(tau_values) + 1

cat("Tau max =", tau_max, "\n")
cat("k optimal =", k_opt, "\n")

# =========================
# 7. Graphique
# =========================

k_values <- 2:kmax

plot(k_values, tau_values, type="b",
     xlab="k",
     ylab="Indice de Tau",
     main="Tau Index (Z-score Normalization)",
     col="blue", pch=19,
     xaxt="n")

axis(1, at = k_values)
abline(v = k_opt, lty=2)

title(sub="Tau Index avec normalisation Z-score")
