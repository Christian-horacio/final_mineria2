library(dplyr)
library(haven)
load("C:/Users/HP/Downloads/eh24 (3).RData")
base_jefe <- eh24p %>%
  filter(s01a_05 == 1) %>%
  select(
    folio,
    edad_jefe     = s01a_03,
    sexo_jefe     = s01a_02,
    aestudio_jefe = aestudio,
    niv_ed_g_jefe = niv_ed_g,
    yhog,
    yhogpc
  ) %>%
  mutate(
    edad_jefe = zap_labels(edad_jefe),
    sexo_jefe = case_when(
      zap_labels(sexo_jefe) == 1 ~ "Hombre",
      zap_labels(sexo_jefe) == 2 ~ "Mujer",
      TRUE ~ NA_character_
    ),
    niv_ed_g_jefe = as_factor(niv_ed_g_jefe)
  )


base_vivienda <- eh24v %>%
  select(folio, totper, s06a_02, s06a_18, s06a_19, s06a_20) %>%
  mutate(
    tenencia_vivienda = case_when(
      s06a_02 == 1 ~ "Propia pagada",
      s06a_02 == 2 ~ "Propia en credito",
      s06a_02 %in% c(3, 4, 5) ~ "Alquiler/Anticretico",
      s06a_02 %in% c(6, 7) ~ "Cedida/Prestada",
      s06a_02 == 8 ~ "Otra",
      TRUE ~ NA_character_
    ),
    acceso_internet = if_else(s06a_19 == 1, 1, 0),
    linea_fija      = if_else(s06a_18 == 1, 1, 0)
  ) %>%
  select(folio, totper, tenencia_vivienda, acceso_internet, linea_fija)


base_fies <- eh24s %>%
  mutate(across(
    s07a_01:s07a_08,
    ~ case_when(
      .x == 1 ~ 1,
      .x == 2 ~ 0,
      .x == 3 ~ NA_real_,
      TRUE   ~ NA_real_
    ),
    .names = "{.col}_bin"
  )) %>%
  mutate(
    fies_score   = rowSums(across(ends_with("_bin")), na.rm = TRUE),
    fies_n_items = rowSums(!is.na(across(ends_with("_bin"))))
  ) %>%
  select(folio, fies_score, fies_n_items)

print(summary(base_fies$fies_score))
print(table(base_fies$fies_n_items))

base_gasto_alimentos <- eh24g %>%
  group_by(folio) %>%
  summarise(gasto_alimentos = sum(s08a_04, na.rm = TRUE), .groups = "drop")


base_activos_tech <- eh24e %>%
  filter(item %in% c(6, 7, 8)) %>%
  mutate(posee = if_else(s08b_1 == 1, 1, 0, missing = 0)) %>%
  group_by(folio) %>%
  summarise(
    tiene_computadora = max(if_else(item == 6, posee, 0)),
    tiene_tablet       = max(if_else(item == 7, posee, 0)),
    tiene_celular      = max(if_else(item == 8, posee, 0)),
    indice_tech        = tiene_computadora + tiene_tablet + tiene_celular,
    .groups = "drop"
  )


dataset_final <- base_jefe %>%
  left_join(base_vivienda, by = "folio") %>%
  left_join(base_fies, by = "folio") %>%
  left_join(base_gasto_alimentos, by = "folio") %>%  
  left_join(base_activos_tech, by = "folio") %>%
  mutate(
    ratio_alimentos_ingreso = if_else(yhog > 0, gasto_alimentos / yhog, NA_real_)
  )

saveRDS(dataset_final, "dataset_jefe_hogar_EH24_final.rds")


