rm(list = ls())
library(tidyverse)
library(factoextra)
library(cluster)

bd_clusters   <- readRDS("bd_clusters_eh24.rds")
mat_scaled    <- readRDS("mat_scaled_eh24.rds")
pca_resultado <- readRDS("pca_eh24_fase2.rds")


bd_clusters <- bd_clusters %>%
  mutate(cluster = factor(cl_ward,
                          levels = c(1, 2, 3),
                          labels = c("Cluster 1", "Cluster 2", "Cluster 3")))

cat("=== DISTRIBUCION FINAL (Ward.D, k=3) ===\n")
print(table(bd_clusters$cluster))
print(round(prop.table(table(bd_clusters$cluster)), 3))



cat("\n=== PERFIL DE CLUSTERS EN ESCALA ORIGINAL ===\n")

perfil <- bd_clusters %>%
  group_by(cluster) %>%
  summarise(
    n                = n(),
    # Dimension A - Estructura
    aestudio_jefe    = round(mean(aestudio_jefe), 1),
    totper           = round(mean(totper), 1),
    pct_propia_pag   = round(mean(tenencia_vivienda == "Propia pagada") * 100, 1),
    pct_alquiler     = round(mean(tenencia_vivienda == "Alquiler/Anticretico") * 100, 1),
    pct_cedida       = round(mean(tenencia_v2 == "Cedida/Prestada/Otra") * 100, 1),
    pct_credito      = round(mean(tenencia_vivienda == "Propia en credito") * 100, 1),
    # Dimension B - Financiero
    yhog_mediana     = round(median(yhog), 0),
    yhog_media       = round(mean(yhog), 0),
    fies_score       = round(mean(fies_score), 2),
    pct_fies_alto    = round(mean(fies_score >= 4) * 100, 1),  
    # Dimension C - Conectividad
    pct_internet     = round(mean(acceso_internet) * 100, 1),
    indice_tech      = round(mean(indice_tech), 2),
    .groups = "drop"
  )

print(as.data.frame(perfil))



cat("\n=== PERFIL DESCRIPTIVO (variables no usadas en clustering) ===\n")

perfil_desc <- bd_clusters %>%
  group_by(cluster) %>%
  summarise(
    edad_media       = round(mean(edad_jefe), 1),
    pct_mujer        = round(mean(sexo_jefe == "Mujer") * 100, 1),
    yhogpc_mediana   = round(median(yhogpc), 0),
    .groups = "drop"
  )
print(as.data.frame(perfil_desc))

# Nivel educativo 
cat("\n--- Nivel educativo del jefe por cluster ---\n")
tabla_nived <- bd_clusters %>%
  count(cluster, niv_ed_g_jefe) %>%
  group_by(cluster) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  ungroup()
print(as.data.frame(tabla_nived))

# Gasto en alimentos 
perfil_gasto <- bd_clusters %>%
  filter(!is.na(gasto_alimentos)) %>%
  group_by(cluster) %>%
  summarise(
    n_con_gasto          = n(),
    gasto_alim_mediana   = round(median(gasto_alimentos), 0),
    ratio_alim_mediana   = round(median(ratio_alimentos_ingreso, na.rm = TRUE), 3),
    .groups = "drop"
  )

print(as.data.frame(perfil_gasto))


scores_pca <- as.data.frame(pca_resultado$x[, 1:2])
scores_pca$cluster <- bd_clusters$cluster

ggplot(scores_pca, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.25, size = 0.7) +
  stat_ellipse(level = 0.68, linewidth = 1.2) +
  scale_color_manual(values = c("#E41A1C", "#377EB8", "#4DAF4A")) +
  labs(
    title = "Clusters Ward.D (k=3) en espacio PCA — EH24 Bolivia 2024",
    x     = "PC1 — Capital y Conectividad (26.6%)",
    y     = "PC2 — Tenencia de Vivienda (14.0%)",
    color = "Cluster"
  ) +
  theme_minimal(base_size = 13)


# Ingreso
bd_clusters %>%
  ggplot(aes(x = cluster, y = yhog, fill = cluster)) +
  geom_boxplot(outlier.alpha = 0.1) +
  scale_y_log10(labels = scales::comma) +
  scale_fill_manual(values = c("red", "blue", "green")) +
  labs(title = "Ingreso del hogar por cluster (escala log)",
       x = NULL, y = "Ingreso mensual Bs (log)") +
  theme_minimal() + theme(legend.position = "none")

# FIES score
bd_clusters %>%
  ggplot(aes(x = cluster, y = fies_score, fill = cluster)) +
  geom_boxplot(outlier.alpha = 0.1) +
  scale_fill_manual(values = c("red", "blue", "green")) +
  labs(title = "Inseguridad alimentaria (FIES) por cluster",
       x = NULL, y = "Score FIES (0-8)") +
  theme_minimal() + theme(legend.position = "none")

# Anos de estudio
bd_clusters %>%
  ggplot(aes(x = cluster, y = aestudio_jefe, fill = cluster)) +
  geom_boxplot(outlier.alpha = 0.1) +
  scale_fill_manual(values = c("red", "blue", "green")) +
  labs(title = "Anos de estudio del jefe por cluster",
       x = NULL, y = "Anos de estudio") +
  theme_minimal() + theme(legend.position = "none")



saveRDS(bd_clusters, "bd_final_con_cluster_ward.rds")

