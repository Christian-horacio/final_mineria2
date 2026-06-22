library(tidyverse)
library(factoextra)
library(FactoMineR)
library(corrplot)

dataset_final <- readRDS("dataset_jefe_hogar_EH24_final.rds")


bd_prep <- dataset_final %>%
  mutate(
    yhog_log = log1p(yhog),
     tenencia_v2 = case_when(
      tenencia_vivienda == "Propia pagada"       ~ "Propia pagada",
      tenencia_vivienda == "Propia en credito"   ~ "Propia en credito",
      tenencia_vivienda == "Alquiler/Anticretico"~ "Alquiler/Anticretico",
      tenencia_vivienda %in% c("Cedida/Prestada", "Otra") ~ "Cedida/Prestada/Otra",
      TRUE ~ NA_character_
    ),
    

    ten_alquiler   = if_else(tenencia_v2 == "Alquiler/Anticretico", 1, 0),
    ten_credito    = if_else(tenencia_v2 == "Propia en credito",    1, 0),
    ten_cedida     = if_else(tenencia_v2 == "Cedida/Prestada/Otra", 1, 0)
  )

print(table(bd_prep$tenencia_v2))



vars_cluster <- c(
  "aestudio_jefe", "totper", "yhog_log", "fies_score",
  "acceso_internet", "indice_tech",
  "ten_alquiler", "ten_credito", "ten_cedida"
)

bd_pca <- bd_prep %>%
  select(folio, all_of(vars_cluster))



mat_scaled <- bd_pca %>%
  select(-folio) %>%
  scale()

pca_resultado <- prcomp(mat_scaled, center = FALSE, scale. = FALSE)


summary(pca_resultado)


fviz_eig(pca_resultado,
         addlabels = TRUE,
         ylim = c(0, 50),
         main = "Scree Plot - PCA Vulnerabilidad Financiera EH24")

fviz_pca_biplot(pca_resultado,
                repel     = TRUE,
                col.var   = "contrib",
                gradient.cols = c("grey", "blue", "red"),
                label     = "var",
                alpha.ind = 0.1,
                title     = "PCA Biplot - Hogares Bolivia EH24 2024")


print(round(pca_resultado$rotation[, 1:4], 3))


var_exp <- cumsum(pca_resultado$sdev^2 / sum(pca_resultado$sdev^2))
cat("\n--- Varianza acumulada por componente ---\n")
print(round(var_exp, 3))
cat("\nComponentes necesarios para superar 70%:", which(var_exp >= 0.70)[1], "\n")
cat("Componentes necesarios para superar 80%:", which(var_exp >= 0.80)[1], "\n")


saveRDS(pca_resultado, "pca_eh24_fase2.rds")
saveRDS(mat_scaled,    "mat_scaled_eh24.rds")
saveRDS(bd_prep,       "bd_prep_eh24.rds")


fase2_data <- list(
  pca = pca_resultado,
  mat_scaled = mat_scaled,
  bd_prep = bd_prep
)
saveRDS(fase2_data, "bd_final_fase2_completo.rds")

