rm(list = ls())
library(cluster)
library(flexclust)
library(factoextra)
library(tidyverse)
library(Kmedians)


mat_scaled <- readRDS("mat_scaled_eh24.rds")
bd_prep    <- readRDS("bd_prep_eh24.rds")

bd <- as.data.frame(mat_scaled)  


# K-Means
fviz_nbclust(bd, kmeans, method = "silhouette", k.max = 6, nstart = 25) +
  labs(title = "K-Means: Silhouette — EH24 Bolivia")

fviz_nbclust(bd, kmeans, method = "wss", k.max = 6, nstart = 25) +
  labs(title = "K-Means: WSS (Elbow) — EH24 Bolivia")




kcenter <- 3
set.seed(123)


m1 <- kmeans(bd, centers = kcenter, nstart = 50, iter.max = 100)
m2 <- pam(bd, k = kcenter, metric = "euclidean")
m3 <- Kmedians(bd, kcenter)



dd  <- dist(bd)
m1c <- m1$cluster
m2c <- m2$clustering
m3c <- m3$bestresult$cluster

s1 <- silhouette(m1c, dd)
s2 <- silhouette(m2c, dd)
s3 <- silhouette(m3c, dd)

cat("\n--- Silueta promedio ---\n")
cat("K-Means  (media):   ", round(mean(s1[,3]), 4), "\n")
cat("PAM      (medoide): ", round(mean(s2[,3]), 4), "\n")
cat("Kmedians (mediana): ", round(mean(s3[,3]), 4), "\n")


cat("\n--- Tamanio de clusters (k=3) ---\n")
cat("K-Means: ",  m1$size, "\n")
cat("PAM:     ",  as.vector(table(m2c)), "\n")
cat("Kmedians:",  as.vector(table(m3c)), "\n")





# Distancia Manhattan sobre datos ya escalados
dde <- dist(bd, method = "manhattan")

hc1 <- hclust(dde, method = "single")
hc2 <- hclust(dde, method = "complete")
hc3 <- hclust(dde, method = "average")
hc4 <- hclust(dde, method = "centroid")
hc5 <- hclust(dde, method = "ward.D")

# Dendrogramas 
plot(hc1, hang = -0.1, main = "Single",   labels = FALSE, cex = 0.3)
plot(hc2, hang = -0.1, main = "Complete", labels = FALSE, cex = 0.3)
plot(hc3, hang = -0.1, main = "Average",  labels = FALSE, cex = 0.3)
plot(hc4, hang = -0.1, main = "Centroid", labels = FALSE, cex = 0.3)
plot(hc5, hang = -0.1, main = "Ward.D",   labels = FALSE, cex = 0.3)

k <- 3
k_hc1 <- cutree(hc1, k)
k_hc2 <- cutree(hc2, k)
k_hc3 <- cutree(hc3, k)
k_hc4 <- cutree(hc4, k)
k_hc5 <- cutree(hc5, k)

cat("Single:   "); print(table(k_hc1))
cat("Complete: "); print(table(k_hc2))
cat("Average:  "); print(table(k_hc3))
cat("Centroid: "); print(table(k_hc4))
cat("Ward.D:   "); print(table(k_hc5))


sil_hc1 <- silhouette(k_hc1, dde)
sil_hc2 <- silhouette(k_hc2, dde)
sil_hc3 <- silhouette(k_hc3, dde)
sil_hc4 <- silhouette(k_hc4, dde)
sil_hc5 <- silhouette(k_hc5, dde)

cat("\n--- Silueta promedio metodos jerarquicos (k=3) ---\n")
cat("Single:   ", round(mean(sil_hc1[,3]), 4), "\n")
cat("Complete: ", round(mean(sil_hc2[,3]), 4), "\n")
cat("Average:  ", round(mean(sil_hc3[,3]), 4), "\n")
cat("Centroid: ", round(mean(sil_hc4[,3]), 4), "\n")
cat("Ward.D:   ", round(mean(sil_hc5[,3]), 4), "\n")


fviz_nbclust(bd, hcut, method = "silhouette", k.max = 6,
             hc_method = "ward.D") +
  labs(title = "Jerarquico Ward.D: Silhouette optimo de k")

fviz_nbclust(bd, hcut, method = "silhouette", k.max = 6,
             hc_method = "complete") +
  labs(title = "Jerarquico Complete: Silhouette optimo de k")


fviz_dend(hc5, k = 3,
          cex        = 0.3,
          rect       = TRUE,
          rect_fill  = TRUE,
          palette    = c("red", "blue", "green"),
          main       = "Dendrograma Ward.D (k=3) — EH24 Bolivia")


bd_clusters <- bd_prep %>%
  mutate(
    cl_kmeans   = m1$cluster,
    cl_pam      = m2$clustering,
    cl_kmedians = m3$bestresult$cluster,
    cl_ward     = k_hc5
  )

# K-Means y PAM

print(table(KMeans = bd_clusters$cl_kmeans, PAM = bd_clusters$cl_pam))


print(table(KMeans = bd_clusters$cl_kmeans, Ward = bd_clusters$cl_ward))

saveRDS(bd_clusters, "bd_clusters_eh24.rds")


