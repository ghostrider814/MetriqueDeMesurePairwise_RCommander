 df <- read.table("C:/Users/Omarp/Desktop/cours 2 eme semestre/cours apprentissage non supervisé/projet sur les métriques de clustering/R15.txt",
                                  header = FALSE,
                                  sep = "",           # ← détecte espaces/tabs
                                  strip.white = TRUE)
                 
                 df <- as.data.frame(df)
                 
                 if (ncol(df) > 2) {
                   df <- df[, -ncol(df)]
                 }
                 
                 df[] <- lapply(df, function(x) as.numeric(as.character(x)))
                 
                 df <- na.omit(df)
                 
                 print(dim(df))
                 print(head(df))
                 
                 # =========================
                 # 2. Visualisation
                 # =========================
                 
                 plot(df, main="Dataset", col="blue", pch=20)
                 
                 # =========================
                 # 3. Distance (UNE FOIS)
                 # =========================
                 
                 dist_mat <- as.matrix(dist(df))
                 
                 # =========================
                 # 4. Fonction PB (rapide)
                 # =========================
                 
                 point_biserial_fast <- function(dist_mat, labels) {
                   
                   same_cluster <- outer(labels, labels, "==")
                   upper <- upper.tri(dist_mat)
                   
                   intra <- dist_mat[same_cluster & upper]
                   inter <- dist_mat[!same_cluster & upper]
                   
                   m1 <- mean(intra)
                   m0 <- mean(inter)
                   
                   return(m0 - m1)
                 }
                 
                 # =========================
                 # 5. Données BRUTES
                 # =========================
                 
                 kmax <- 20
                 
                 pb_values <- sapply(2:kmax, function(k) {
                   cl <- kmeans(df, centers = k, nstart = 10)$cluster
                   point_biserial_fast(dist_mat, cl)
                 })
                 
                 print(pb_values)
                 
                 pb_max <- max(pb_values)
                 k_opt <- which.max(pb_values) + 1
                 
                 cat("PB max =", pb_max, "\n")
                 cat("k optimal =", k_opt, "\n")
                 
                 
                 # graphe
                 k_values <- 2:kmax
                 
                 plot(k_values, pb_values, type="b",
                      xlab="k",
                      ylab="Point-Biserial",
                      main="Raw Data",
                      col="blue", pch=19,
                      xaxt="n")
                 
                 axis(1, at = k_values)
                 
                 k_opt <- which.max(pb_values) + 1
                 abline(v = k_opt, lty=2)
                 
                 title(sub="Point-Biserial Index")
                 
                 # =========================
                 # 6. MIN-MAX
                 # =========================
                 
                 df_minmax <- as.data.frame(scale(df,
                                                  center = apply(df, 2, min),
                                                  scale = apply(df, 2, max) - apply(df, 2, min)))
                 
                 dist_mat_mm <- as.matrix(dist(df_minmax))
                 
                 pb_values_mm <- sapply(2:kmax, function(k) {
                   cl <- kmeans(df_minmax, centers = k, nstart = 10)$cluster
                   point_biserial_fast(dist_mat_mm, cl)
                 })
                 
                 print(pb_values_mm)
                 pb_max_mm <- max(pb_values_mm)
                 k_opt_mm <- which.max(pb_values_mm) + 1
                 
                 cat("PB max (Min-Max) =", pb_max_mm, "\n")
                 cat("k optimal (Min-Max) =", k_opt_mm, "\n")
                 
                 
                 plot(k_values, pb_values_mm, type="b",
                      xlab="k",
                      ylab="Point-Biserial",
                      main="Min-Max Normalization",
                      col="blue", pch=19,
                      xaxt="n")
                 
                 axis(1, at = k_values)
                 
                 k_opt_mm <- which.max(pb_values_mm) + 1
                 abline(v = k_opt_mm, lty=2)
                 
                 # =========================
                 # 7. Z-SCORE
                 # =========================
                 
                 df_z <- as.data.frame(scale(df))
                 
                 dist_mat_z <- as.matrix(dist(df_z))
                 
                 pb_values_z <- sapply(2:kmax, function(k) {
                   cl <- kmeans(df_z, centers = k, nstart = 10)$cluster
                   point_biserial_fast(dist_mat_z, cl)
                 })
                 
                 print(pb_values_z)
                 pb_max_z <- max(pb_values_z)
                 k_opt_z <- which.max(pb_values_z) + 1
                 
                 cat("PB max (Z-score) =", pb_max_z, "\n")
                 cat("k optimal (Z-score) =", k_opt_z, "\n")
                 
                 plot(k_values, pb_values_z, type="b",
                      xlab="k",
                      ylab="Point-Biserial",
                      main="Z-score Normalization",
                      col="blue", pch=19,
                      xaxt="n")
                 
                 axis(1, at = k_values)
                 
                 k_opt_z <- which.max(pb_values_z) + 1
                 abline(v = k_opt_z, lty=2)