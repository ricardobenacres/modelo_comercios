# Librerías
library(sf)
library(dplyr)
library(ggplot2)
library(fixest)
library(tidyr)
# ------------------------------
# Leer datos crudos y transformarlos para los modelos
# ------------------------------
gdf_mzas <- st_read("C:/Users/ricar/Documents/Definir la vocación de un predio/gdf_comercios_arte_vecinos.gpkg", quiet = TRUE)

hist(gdf_mzas$D_COM_ARTE)
hist(gdf_mzas$D_COM_ARTE[gdf_mzas$D_COM_ARTE>0])
table(gdf_mzas$D_COM_ARTE, gdf_mzas$NOM_MUN)
dels_artisticas <- gdf_mzas %>% st_drop_geometry() %>%
  select(NOM_MUN, D_COM_ARTE) %>%
  group_by(NOM_MUN) %>% 
  summarize(
    Cuenta = sum(D_COM_ARTE, na.rm = TRUE)
  )

library(ggspatial)

munis <- c("Cuauhtémoc", "Miguel Hidalgo")

mzas_sel <- gdf_mzas %>%
  filter(NOM_MUN %in% munis, !is.na(D_COM_ARTE), D_COM_ARTE > 0) %>%
  st_make_valid() %>%
  st_transform(3857) # para que coincida con el mapa base

pts <- st_point_on_surface(mzas_sel)

# Un pequeño margen para el encuadre de los puntos en el mapa
bb <- st_bbox(pts) # el cuadro a graficar
pad <- 500
xlim <- c(bb["xmin"] - pad, bb["xmax"] + pad)
ylim <- c(bb["ymin"] - pad, bb["ymax"] + pad)

ggplot() +
  ggspatial::annotation_map_tile() +  # mapa base
  geom_sf(data = pts, size = 1.3, alpha = 1, colour = "red4") +
  facet_wrap(~ NOM_MUN) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(title = "Manzanas con D_COM_ARTE > 0",
       subtitle = "Cuauhtémoc y Miguel Hidalgo",
       caption = "Puntos = centroides de manzana") +
  theme_minimal()

centroides <- st_centroid(gdf_mzas$geom)

# Extraer coordenadas X e Y
coords <- st_coordinates(centroides)
gdf_mzas$centroid_x <- coords[, 1]
gdf_mzas$centroid_y <- coords[, 2]

# Variables a nivel MANZANAS -----------------
X_num_model_mzas <- c( 'VIVTOT',
                       
                       'metrobs',   'mtrbs_1',   'mtrbs_2',   'stc_mtr',   'stc_m_1',   'stc_m_2',  
                       'ste_trl',   'st_trl_1',  'st_trl_2',  'ste_cbl',   'st_cb_1',   'st_cb_2',   'ste_trn',   'st_trn_1',  'st_trn_2',
                       
                       'min_met',   'ag_gs_c',   'constrc',  'com_beb',  'com_bb_',
                       'inst_h_',   'el_p_al',  'com_mod',   'fab_mq_',   'fa_co_h',   'impresi',   'r_m_meq',   'com_ind',  
                       'electr',    'com_med',   'joyas',     'com_dep',   'otros',    'papeler',   'com_lbr',   'com_mq_',  
                       'telecom',   'com_aut',   'com_tec',   'org',       'transp',    's_prof',    'pub_med',   'bodega',    'dis_edc',  
                       'muses_b',   'alq_bin',   'alq_mq_',   'laborat',   'ed_bms_',   'ed_b__1',   'ed_eyo',    'ed_s_pr',   'ed_s_pu',  
                       'educ_xt',   'educ_sp',   'hsp_c_p',   'serv_ss',   'gurd_py',   'com_rcr',   'hoteles',   'r_auto',    'cerrajr',  
                       'sanit',     'estac_s',   'ne',        'entr_jg',   'banca',     'residus',   'homicid',   'les_arm',   'robo_cs',  
                       'robo_ng',   'robo_tr',   'robo_vh',   'robo_mb',   'robo_mt',   'violaci',   'robo_rp',   'robo_ct',   'robo_tx',  
                       'rb_tr_1',   'secustr',   'bajo_mp',
                       
                       'dist_cn',   'dist_pr',  
                       'dist_sc',   'dist_tr',   'dist_Mt',   'dst_STC',
                       
                       'POBTOT','POB0_14',  'P15A29A',  'P30A59A',  'P_60YMAS',  'PRESOE1', 'PNACOE', 'GRAPROES', 'POCUPAD',   'PDER_SS', 
                       
                       'clstr_1',   'clstr_2',   'clstr_3',   'clstr_4',   'clstr_5',   'clstr_6',   'clstr_7',   'clstr_8',   'clstr_9',
                       
                       "D_ACT_DEPO","D_ADMIN_PUR","D_ALQ_MAEQ","D_ALQ_VEST_D","D_AQL_HOEV","D_ARELIGIOS","D_ASORG_RH","D_BANCA",   "D_BODEGAS",
                       "D_CAF_BEB", "D_CASUM_AG","D_CATE_COM","D_CERRAJ",  "D_COMM_DESECH","D_COMM_MAEQ","D_COMM_MATCO","D_COMM_MODA","D_COM_COLU","D_COM_DEPEN","D_COM_EQTE","D_COM_INSTC",
                       "D_COM_LENT","D_COM_MATHE","D_COM_MODA","D_COM_MUDE","D_COM_PMED","D_COM_PRIND","D_COM_PSAL","D_COM_PVET","D_COM_RALL","D_COM_VEHYP","D_CONF_PACC","D_CONMED_PRI",
                       "D_CONMED_PUB","D_CONSTRUCC","D_CONSULT", "D_CREAC_ART","D_DISAB_MAY","D_DIS_EDIC","D_EDUC_EXTRA","D_ED_BMS_PR","D_ED_BMS_PU","D_ED_ESP",  "D_ED_OF",   "D_ED_S_PR",
                       "D_ED_S_PU", "D_ENTR_NOCTU","D_ENV_PP",  "D_EQ_MOBOF","D_ESP_RECR","D_ESTACIO", "D_FAB_MADOT","D_FAB_MAEQ","D_FAB_MUDE","D_FAB_PCON","D_FAB_QUIH","D_FAB_UTHO",
                       "D_FARMACIAS","D_FOTO_FAX","D_GUARD_PYP","D_HOSPEDAJE","D_HOSP_PRI","D_HOSP_PUB","D_IMPRESION","D_LABS",    "D_LAVANTIN","D_LIBRPUB", "D_MANEJ_RECN","D_MRESIDUOS",
                       "D_MUS_BIB", "D_ORGCIV",  "D_PAN_REP", "D_PAPELER", "D_PROD_TALI","D_PROD_TRANS","D_PROM_ESPEC","D_PURIF_AG","D_REP_ARHP","D_REP_AUTO","D_REP_MAQ", "D_RESTAURANTE",
                       "D_SALO_BEPE","D_SANITARIOS","D_SEG_FIA", "D_SERV_ADMC","D_SERV_AM", "D_SERV_ASS","D_SERV_AUDIO","D_SERV_AXTS","D_SERV_CONST","D_SERV_EDCA","D_SERV_FUNC",
                       "D_SERV_IID","D_SERV_INFTE","D_SERV_INMO","D_SERV_VET","D_TELECOM", "D_TIENDAS_DEP","D_TIEND_ABMS","D_TRANS_CARF","D_TRANS_CARL","D_VENTA_ALBE","D_VIAJES_EVE","D_D14",    
                       "D_J10",     "D_J12",     "D_J13",     "D_M11",     "D_SF", "centroid_x", "centroid_y",
                       "D_COM_ARTE",
                       "n_vecinos",        "POB0_14_vecinos", 
                       "P15A29A_vecinos",  "P30A59A_vecinos",  "P_60YMAS_vecinos", "PRESOE1_vecinos",  "POCUPAD_vecinos",  "GRAPROES_vecinos")

# Agregar a las variables predictoras
X_num_model_mzas <- c(X_num_model_mzas)
X_num_model_mzas <- setdiff(X_num_model_mzas, "D_COM_ARTE")
X_cat_mzas <- c('NOM_MUN', 'RECUCALL_', 'RAMPAS_D', 'BANQUETA_', 'GUARNICI_',
                'ALUMPUB__', 'ARBOLES__', 'DRENAJEP_', 'cluster', 
                'TRANSCOL_', 'ACESOPER_', 'ACESOAUT_', 'PUESSEMI_', 'PUESAMBU_')

socio_vars <- c('P30A59A', 'P_60YMAS','PRESOE1', 'POCUPAD', 'GRAPROES')

# ------------------------------
# XGBOOST para P(Y>0|X)
# ------------------------------
library(dplyr); library(sf); library(xgboost); library(fastDummies); library(caret)

columna_objetivo <- "D_COM_ARTE"   # <-- usar ARTE
X_num <- setdiff(X_num_model_mzas, "D_COM_ARTE")
X_cat <- X_cat_mzas
X_vars <- c(X_num, X_cat)

# Comprobación rápida: que existan todas las numéricas
difs <- setdiff(X_num_model_mzas, colnames(gdf_mzas))
if (length(difs) > 0) stop("Faltan columnas en gdf_mzas: ", paste(difs, collapse=", "))

# y binaria
gdf_mzas <- gdf_mzas %>%
  mutate(y_bin = as.integer(.data[[columna_objetivo]] > 0))

# Imput & scale numéricas (sin tocar la y de conteo)
gdf_mzas <- gdf_mzas %>%
  mutate(across(all_of(X_num), ~ {
    x <- suppressWarnings(as.numeric(.))
    m <- mean(x, na.rm = TRUE)
    s <- sd(x, na.rm = TRUE)
    x[is.na(x)] <- m
    if (is.na(s) || s == 0) return(x*0) else return((x - m)/s)
  }, .names = "{.col}"))

df_model <- gdf_mzas %>%
  st_drop_geometry() %>%
  select(all_of(X_vars), y_bin, all_of(columna_objetivo)) %>%
  na.omit()

# ---- Dummies para categóricas
dummies <- dummy_cols(
  df_model %>% select(all_of(X_cat)),
  remove_first_dummy = TRUE,
  remove_selected_columns = TRUE
)

X_all <- bind_cols(
  df_model %>% select(-all_of(c(X_cat, "y_bin", columna_objetivo))),
  dummies
)

# ---- Partición
set.seed(123)
idx <- createDataPartition(df_model$y_bin, p = 0.80, list = FALSE)
X_tr <- as.matrix(X_all[idx, , drop = FALSE])
X_te <- as.matrix(X_all[-idx, , drop = FALSE])
y_tr_bin <- df_model$y_bin[idx]
y_te_bin <- df_model$y_bin[-idx]

# ====== ETAPA 1: CLASIFICACIÓN (presencia)
pos <- sum(y_tr_bin==1); neg <- sum(y_tr_bin==0)
w <- ifelse(pos > 0, neg/pos, 1)

dtrain_bin <- xgb.DMatrix(X_tr, label = y_tr_bin)
dtest_bin  <- xgb.DMatrix(X_te, label = y_te_bin)

params_bin <- list(
  objective = "binary:logistic", eval_metric = "auc",
  max_depth = 6, eta = 0.1, subsample = 0.8, colsample_bytree = 0.8,
  scale_pos_weight = w
)

bst_bin <- xgb.train(params_bin, dtrain_bin, nrounds = 600,
                     watchlist = list(val=dtest_bin), verbose = 0)

p_hat <- predict(bst_bin, dtest_bin)  # probabilidad de presencia

# ====== ETAPA 2: INTENSIDAD (solo positivos en train)
keep_pos <- which(df_model$y_bin == 1)
idx_pos_tr <- intersect(idx, keep_pos)

X_tr_pos <- as.matrix(X_all[idx_pos_tr, , drop = FALSE])
y_tr_cnt <- df_model[[columna_objetivo]][idx_pos_tr]  # conteo original (>0)

dtrain_cnt <- xgb.DMatrix(X_tr_pos, label = y_tr_cnt)
params_cnt <- list(objective="count:poisson", eval_metric="rmse",
                   max_depth=6, eta=0.05, subsample=0.8, colsample_bytree=0.8)

bst_cnt <- xgb.train(params_cnt, dtrain_cnt, nrounds=1200, verbose=0)

# Predicción en test (intensidad condicional) usando las mismas columnas que en train
lambda_hat_test <- predict(bst_cnt, xgb.DMatrix(X_te))

# ====== EXPECTATIVA TOTAL en test
mu_hat_test <- p_hat * lambda_hat_test


# ------------------------------
# XGBOOST para P(Y=y|X)
# ------------------------------

# 1) Construir numéricas para full (NAs -> 0 en predicción)
num_full <- gdf_mzas %>%
  st_drop_geometry() %>%
  select(all_of(X_num)) %>%
  mutate(across(everything(), ~ {
    x <- suppressWarnings(as.numeric(.))
    x[is.na(x)] <- 0
    x
  }))

# 2) Categóricas -> dummies
cat_full <- gdf_mzas %>% st_drop_geometry() %>% select(all_of(X_cat))

dummies_full <- dummy_cols(
  cat_full,
  remove_first_dummy = TRUE,
  remove_selected_columns = TRUE
)

# 3) Concatenar
X_full_df <- bind_cols(num_full, dummies_full)

# 4) Alinear columnas con entrenamiento
feat_train <- colnames(X_tr)
missing_in_full <- setdiff(feat_train, colnames(X_full_df))
extra_in_full   <- setdiff(colnames(X_full_df), feat_train)

# Agrega faltantes en 0
if (length(missing_in_full) > 0) {
  for (nm in missing_in_full) X_full_df[[nm]] <- 0
}
# Quita extras
if (length(extra_in_full) > 0) {
  X_full_df <- X_full_df[, setdiff(colnames(X_full_df), extra_in_full), drop = FALSE]
}
# Reordenar exactamente como en train
X_full_df <- X_full_df[, feat_train, drop = FALSE]

# 5) DMatrix con mismos nombres
dmat_full <- xgb.DMatrix(as.matrix(X_full_df))
colnames(dmat_full) <- feat_train

# 6) Predicciones completas
p_full   <- predict(bst_bin, dmat_full)
lam_full <- predict(bst_cnt, dmat_full)
mu_full  <- p_full * lam_full

# 7) Mapear resultados
gmap <- gdf_mzas %>% mutate(p_arte = p_full, mu_arte = mu_full)

# Ruta base (misma carpeta que usaste antes)
ruta_base <- "C:/Users/ricar/Documents/Definir la vocación de un predio/"

# Leer alcaldías y alinear CRS con gdf_mzas
gdf_alcaldias <- st_read(file.path(ruta_base, "alcaldias.geojson"), quiet = TRUE) %>%
  st_make_valid() %>%
  st_transform(st_crs(gdf_mzas))

# Filtro de interés
munis <- c("Cuauhtémoc", "Miguel Hidalgo")

alcs_sel <- gdf_alcaldias %>%
  filter(nomgeo %in% munis)

gmap_sel <- gmap %>%            # gmap viene de tu paso previo (gdf_mzas con p_arte/mu_arte)
  filter(NOM_MUN %in% munis)

# Enfoque del mapa al bbox de las alcaldías seleccionadas
bb <- st_bbox(alcs_sel)

ggplot() +
  geom_sf(data = gmap_sel, aes(fill = p_arte), color = NA) +
  geom_sf(data = alcs_sel, fill = NA, color = "red", linewidth = 1) +
  coord_sf(xlim = c(bb["xmin"], bb["xmax"]),
           ylim = c(bb["ymin"], bb["ymax"]),
           expand = FALSE) +
  scale_fill_viridis_c(option = "C") +
  labs(title = "Probabilidad de observar al menos un comercio de arte en la manzana",
       subtitle = "Cuauhtémoc y Miguel Hidalgo",
       fill = "Probabilidad") +
  theme_minimal()


# ------------------------------
# K-Medias con distancia del coseno
# ------------------------------
library(dplyr)
library(proxy)
library(cluster)
use_skmeans <- requireNamespace("skmeans", quietly = TRUE)

# --- 0) Selección espacial de manzanas dentro de las alcaldías
munis <- c("Cuauhtémoc", "Miguel Hidalgo")
alcs_sel <- gdf_alcaldias %>% filter(nomgeo %in% munis) %>% st_make_valid() %>% st_transform(st_crs(gdf_mzas))
gdf_mzas  <- st_make_valid(gdf_mzas) %>% st_transform(st_crs(alcs_sel))

# índice de manzanas DENTRO (TRUE/FALSE) usando relación espacial
idx_in <- lengths(sf::st_within(gdf_mzas, alcs_sel)) > 0
stopifnot(any(idx_in))  # debe haber al menos una manzana dentro

# --- 1) Matriz de features SOLO para las manzanas dentro
feat_clust <- X_full_df[idx_in, , drop = FALSE]

# quitar columnas de varianza cero (en el SUBCONJUNTO)
nzv <- apply(feat_clust, 2, sd, na.rm = TRUE) > 0
feat_clust <- feat_clust[, nzv, drop = FALSE]
feat_clust[!is.finite(as.matrix(feat_clust))] <- 0

# --- 2) Normalizar filas (L2=1) -> distancia coseno
row_norm <- sqrt(rowSums(feat_clust^2))
row_norm[row_norm == 0] <- 1
feat_unit <- sweep(feat_clust, 1, row_norm, "/")
feat_unit <- as.matrix(feat_unit)
storage.mode(feat_unit) <- "double"
# --- 3) Picker de K (codo + silhouette rápida en muestra del subconjunto)
set.seed(123)
Ks <- 2:12

# 3a) Codo (WSS) en TODO el subconjunto
wss_vec <- sapply(Ks, function(k) {
  if (use_skmeans) {
    sum(skmeans::skmeans(feat_unit, k = k, method = "pclust",
                         control = list(nruns = 10))$withindist)
  } else {
    stats::kmeans(feat_unit, centers = k, nstart = 10, iter.max = 100)$tot.withinss
  }
})

# 3b) Silhouette promedio (coseno) en MUESTRA del subconjunto
n_sil <- min(3000, nrow(feat_unit))
idx_sil <- sample(seq_len(nrow(feat_unit)), n_sil)
feat_sil <- feat_unit[idx_sil, , drop = FALSE]

sil_vec <- sapply(Ks, function(k) {
  cl <- if (use_skmeans) {
    skmeans::skmeans(feat_sil, k = k, method = "pclust",
                     control = list(nruns = 5))$cluster
  } else {
    stats::kmeans(feat_sil, centers = k, nstart = 10, iter.max = 100)$cluster
  }
  D <- proxy::dist(feat_sil, method = "cosine", by_rows = TRUE)  # 1 - cos_sim
  mean(cluster::silhouette(cl, D)[, 3])
})

# --- 4) Elegir K
k_sil <- Ks[which.max(sil_vec)]
cands  <- Ks[sil_vec == max(sil_vec)]
#k_best <- if (length(cands) > 1) cands[which.min(wss_vec[match(cands, Ks)])] else k_sil
k_best <- 6 #imponer después de investigación económica

cat("K elegido (dentro de alcaldías):", k_best, "\n")

# --- 5) Clustering final SOLO en el subconjunto
if (use_skmeans) {
  skm <- skmeans::skmeans(feat_unit, k = k_best, method = "pclust",
                          control = list(nruns = 20))
  cl_labels_sub <- as.integer(skm$cluster)
  wss_final <- sum(skm$withindist)
} else {
  km <- stats::kmeans(feat_unit, centers = k_best, nstart = 25, iter.max = 200)
  cl_labels_sub <- km$cluster
  wss_final <- km$tot.withinss
}
cat("WSS final (subconjunto):", wss_final, "\n")

# --- 6) Escribir etiquetas en el sf: solo adentro; afuera = NA
labels_all <- rep(NA_integer_, nrow(gdf_mzas))
labels_all[idx_in] <- cl_labels_sub
gdf_mzas$cl_cos_in <- factor(labels_all)
colnames(gdf_mzas)

# (Opcional) mapa rápido del subconjunto
bb <- sf::st_bbox(alcs_sel)
ggplot() +
  geom_sf(data = gdf_mzas %>% filter(idx_in), aes(fill = cl_cos_in), color = NA, alpha = 0.96) +
  geom_sf(data = alcs_sel, fill = NA, color = "red", linewidth = 1) +
  coord_sf(xlim = c(bb["xmin"], bb["xmax"]), ylim = c(bb["ymin"], bb["ymax"]), expand = FALSE) +
  scale_fill_brewer(palette = "Set2", name = paste0("Clúster (K=", k_best, ")")) +
  labs(title = "Clusters (coseno) solo dentro de las alcaldías seleccionadas",
       subtitle = paste(munis, collapse = " + ")) +
  theme_minimal()

# Gráficos diagnósticos para K óptima
#par(mfrow = c(1,2))
#plot(Ks, wss_vec, type="b", xlab="K", ylab="WSS (menor mejor)", main="Codo (coseno, esfera)")
#plot(Ks, sil_vec, type="b", xlab="K", ylab="Silhouette promedio", main="Silhouette (muestra)")
#par(mfrow = c(1,1))

# ------------------------------
# Análisis de Clusters
# ------------------------------
library(sf)
library(dplyr)
library(gt)

# === 0) Releer datos crudos (no escalados) y pegar el clúster ===
ruta <- "C:/Users/ricar/Documents/Definir la vocación de un predio/gdf_comercios_arte_vecinos.gpkg"

gdf_raw <- st_read(ruta, quiet = TRUE) %>%
  st_make_valid() %>%
  st_transform(st_crs(gdf_mzas))  # mismo CRS que gdf_mzas (donde está el cluster)

# Intento 1: empatar por geometría exacta
pegado <- suppressWarnings(st_join(gdf_raw, gdf_mzas[, c("cl_cos_in")], join = st_equals, left = TRUE))

# Fallback: vecino más cercano si quedaron NAs
if (any(is.na(pegado$cl_cos_in))) {
  idx_na <- which(is.na(pegado$cl_cos_in))
  nn <- st_nearest_feature(pegado[idx_na, ], gdf_mzas)
  pegado$cl_cos_in[idx_na] <- gdf_mzas$cl_cos_in[nn]
}

# === 1) Filtrar solo las dos alcaldías de interés (usa la col que corresponda, NOM_MUN o nomgeo) ===
munis <- c("Cuauhtémoc", "Miguel Hidalgo")
gdf_in <- pegado %>%
  filter(NOM_MUN %in% munis, !is.na(cl_cos_in))     # cambia a nomgeo si aplica

# === 2) Variables numéricas y renombres (PDER_SS fuera) ===
num_vars <- c(
  "POBTOT","POB0_14","P15A29A","P30A59A","P_60YMAS","PRESOE1","PNACOE","GRAPROES","POCUPAD",
  "dist_cn","dist_pr","dist_sc","dist_tr","dist_Mt","dst_STC"
)

rename_num <- c(
  POBTOT   = "Población Total",
  POB0_14  = "Pob. 0 a 14 años",
  P15A29A  = "Pob. 15 a 29 años",
  P30A59A  = "Pob. 30 a 59 años",
  P_60YMAS = "Pob. 60+",
  PRESOE1  = "Migrantes residentes 2015",
  PNACOE   = "Migrantes originarios 2015",
  GRAPROES = "Grado prom. de escolaridad",
  POCUPAD  = "Pob. empleada",
  dist_cn  = "Distancia al Centro",
  dist_pr  = "Distancia a Av. primaria",
  dist_sc  = "Distancia a Av. secundaria",
  dist_tr  = "Distancia a Av. terciaria",
  dist_Mt  = "Distancia a Metrobús",
  dst_STC  = "Distancia a Metro"
)

# Asegurar numéricas (sin tocar unidades crudas)
gdf_in <- gdf_in %>%
  mutate(across(all_of(num_vars), ~ suppressWarnings(as.numeric(.))))

num_summary <- gdf_in %>%
  st_drop_geometry() %>%
  group_by(Cluster = cl_cos_in) %>%
  summarise(across(all_of(num_vars), ~ mean(., na.rm = TRUE))) %>%
  rename(any_of(rename_num))

# === 3) Categóricas: moda + %  (renombres amigables) ===
cat_vars <- c("ACESOPER_","ACESOAUT_","ALUMPUB__","ARBOLES__","DRENAJEP_","PUESSEMI_","PUESAMBU_")
rename_cat <- c(
  ACESOPER_ = "Acceso Peatón",
  ACESOAUT_ = "Acceso Auto",
  ALUMPUB__ = "Alumbrado Público",
  ARBOLES__ = "Árboles en banqueta",
  DRENAJEP_ = "Drenaje Pluvial",
  PUESSEMI_ = "Puestos Semifijos",
  PUESAMBU_ = "Puestos Ambulantes"
)

mode_with_pct <- function(x) {
  x <- as.character(x); x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  tb <- sort(table(x), decreasing = TRUE)
  sprintf("%s (%.0f%%)", names(tb)[1], 100*tb[1]/sum(tb))
}

cat_summary <- gdf_in %>%
  st_drop_geometry() %>%
  group_by(Cluster = cl_cos_in) %>%
  summarise(across(all_of(cat_vars), mode_with_pct)) %>%
  rename(any_of(rename_cat))

# === 4) Unir y formatear tabla bonita ===
tab <- num_summary %>% left_join(cat_summary, by = "Cluster")

fmt_pop  <- c("Población Total","Pob. 0 a 14 años","Pob. 15 a 29 años",
              "Pob. 30 a 59 años","Pob. 60+","Migrantes residentes 2015",
              "Migrantes originarios 2015","Pob. empleada")

fmt_dist <- c("Distancia al Centro","Distancia a Av. primaria","Distancia a Av. secundaria",
              "Distancia a Av. terciaria","Distancia a Metrobús","Distancia a Metro")

gt_tab <- tab %>%
  gt() %>%
  tab_header(
    title = md("**Clusters de manzanas (K = 6)**"),
    subtitle = "Promedios por clúster en Cuauhtémoc y Miguel Hidalgo; categóricas muestran la moda (frecuencia)."
  ) %>%
  fmt_number(columns = any_of(fmt_pop), decimals = 0, use_seps = TRUE) %>%
  fmt_number(columns = any_of("Grado prom. de escolaridad"), decimals = 2) %>%
  fmt_number(columns = any_of(fmt_dist), decimals = 0, use_seps = TRUE) %>%
  cols_label(Cluster = "Clúster") %>%
  tab_options(table.font.names = "Inter, Roboto, Arial",
              data_row.padding = px(6))

gt_tab


# ------------------------------
# Visuales: XGBOOST + CLUSTERS JUNTOS
# ------------------------------

library(dplyr)
library(sf)
library(ggplot2)

# --- Asumo que ya tienes:
# gmap        : gdf_mzas con columnas p_arte / mu_arte
# gdf_mzas    : sf original con cl_cos_in
# gdf_alcaldias: sf de alcaldías
# munis       : c("Cuauhtémoc","Miguel Hidalgo")

# Subconjuntos y bbox
alcs_sel <- gdf_alcaldias %>% filter(nomgeo %in% munis)
gprob    <- gmap %>% filter(NOM_MUN %in% munis)
gclus_in <- gdf_mzas %>% filter(NOM_MUN %in% munis, !is.na(cl_cos_in))

# Contornos por clúster (disolver por clúster)
cl_outlines <- gclus_in %>%
  st_make_valid() %>%
  group_by(cl_cos_in) %>%
  summarise(.groups = "drop")  # st_union implícito en summarise de sf

bb <- st_bbox(alcs_sel)

ggplot() +
  # Probabilidad como mapa de calor
  geom_sf(data = gprob, aes(fill = p_arte), color = NA) +
  # Contornos de clúster encima
  geom_sf(data = cl_outlines, aes(color = cl_cos_in), fill = NA, linewidth = 0.4, alpha = 0.95) +
  # Contorno de alcaldías
  geom_sf(data = alcs_sel, fill = NA, color = "black", linewidth = 0.7) +
  coord_sf(xlim = c(bb["xmin"], bb["xmax"]),
           ylim = c(bb["ymin"], bb["ymax"]), expand = FALSE) +
  scale_fill_viridis_c(name = "Probabilidad", option = "C") +
  scale_color_brewer(name = "Clúster", palette = "Set2") +
  labs(title = "Probabilidad de observar al menos un comercio de arte en la manzana",
       subtitle = paste(munis, collapse = " + ")) +
  theme_minimal() +
  theme(legend.position = "right")

ggplot() +
  # Panel 1: Clusters
  geom_sf(data = gclus_in, aes(fill = cl_cos_in), color = NA) +
  geom_sf(data = alcs_sel, fill = NA, color = "black", linewidth = 0.3) +
  facet_wrap(~ "Clusters (K=6)") +
  scale_fill_brewer(palette = "Set2", name = "Clúster") +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold")) +
  # Usamos patchwork para unir con el panel de prob.
  NULL -> p_clusters

ggplot() +
  geom_sf(data = gprob, aes(fill = p_arte), color = NA, alpha = 0.3) +
  geom_sf(data = alcs_sel, fill = NA, color = "black", linewidth = 0.3) +
  facet_wrap(~ "Prob. arte > 0") +
  scale_fill_viridis_c(option = "C", name = "Probabilidad") +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold")) ->
  p_prob


library(patchwork)
p_clusters + p_prob + plot_layout(guides = "collect")


# ------------------------------------------------------------------------------------------
# Análisis de Competencia Espacial (Hotelling) y Modelos de localización óptima
# ------------------------------------------------------------------------------------------
# Cargar POIs categorizados con oferta
ruta_pois <- "C:/Users/ricar/Documents/Definir la vocación de un predio/pois_categorizados_cdmxoct25.gpkg"

# Leemos solo el grupo relevante
gdf_galerias <- st_read(ruta_pois, quiet = TRUE) %>%
  filter(grupo == "com_arte") %>%
  st_make_valid() %>%
  st_transform(st_crs(gdf_mzas))  # CRS igual que gdf_mzas

# Visualización básica
ggplot() +
  geom_sf(data = alcs_sel, fill = NA, color = "black") +
  geom_sf(data = gdf_galerias, color = "blue", size = 1.3, alpha = 0.9) +
  labs(title = "Galerías de arte existentes (com_arte)",
       subtitle = "Oferta actual en CDMX") +
  theme_minimal()

# Distancia al punto más cercano (tipo Hotelling)
# Calculamos para cada manzana su distancia al punto más cercano (galería existente).
library(nngeo)

# Solo manzanas dentro de alcaldías de interés
gdf_mzas_in <- gdf_mzas %>% filter(NOM_MUN %in% munis)

# Calculamos la distancia al vecino más cercano
d_nearest <- st_nn(gdf_mzas_in, gdf_galerias, k = 1, returnDist = TRUE)
gdf_mzas_in$dist_min_galeria <- unlist(d_nearest$dist)

# Mapa: zonas blancas vs. saturadas
ggplot() +
  geom_sf(data = gdf_mzas_in, aes(fill = dist_min_galeria), color = NA) +
  geom_sf(data = gdf_galerias, color = "red", size = 1.2) +
  geom_sf(data = alcs_sel, fill = NA, color = "black") +
  scale_fill_viridis_c(option = "C", name = "Dist. a galería más cercana (m)") +
  labs(title = "Distancia mínima a galería de arte",
       subtitle = "Hotelling: zonas desatendidas = oportunidad") +
  theme_minimal()

# Preparar insumo para p-medianas u optimización
# Creamos un set básico con la demanda (manzanas con población de NSE alto, empleada, etc.) y lo dejaremos listo para un análisis de localización.
# Variables socioeconómicas de interés para ponderar demanda
gdf_mzas_in <- gdf_mzas_in %>%
  mutate(
    demanda_peso = P30A59A + PRESOE1 + GRAPROES,
    centroid = st_centroid(geom)
  )

# Solo las manzanas con datos válidos
pts_demanda <- gdf_mzas_in %>%
  filter(!is.na(demanda_peso)) %>%
  select(demanda_peso, centroid) %>%
  st_set_geometry("centroid")

# Visual quick check
ggplot() +
  geom_sf(data = alcs_sel, fill = NA, color = "black") +
  geom_sf(data = pts_demanda, aes(size = demanda_peso), alpha = 0.5, color = "darkgreen") +
  labs(title = "Demanda potencial (suma de edad media + NSE alto + escolaridad)",
       subtitle = "Input para análisis de localización óptima") +
  theme_minimal()

# Esqueleto para modelo de localización óptima (p-median)
# Puedes implementar esto con un cl_medoids() (Rápido), o resolver el problema entero como programación entera. Te doy aquí el ejemplo simple con clue::cl_medoids.
library(clue)
library(cluster)

# Distancia entre puntos de demanda
mat_dist <- st_distance(pts_demanda)  # usa centroides

# p-median: encontrar 2 ubicaciones ideales (medoids)
k <- 2

# pam requiere matriz de disimilitud (distancia)
cl_meds <- pam(mat_dist, k = k, diss = TRUE)

# Etiquetas de clúster
cl_labels <- cl_meds$clustering

# Medoides (índices)
medoid_indices <- cl_meds$id.med
# Ubicaciones sugeridas
medoid_pts <- pts_demanda[medoid_indices, ]

ggplot() +
  geom_sf(data = alcs_sel, fill = NA, color = "black") +
  geom_sf(data = pts_demanda, size = 0.5, alpha = 0.3, color = "gray") +
  geom_sf(data = gdf_galerias, color = "red", size = 1.5) +
  geom_sf(data = medoid_pts, color = "blue", size = 3) +
  labs(
    title = "Ubicaciones óptimas sugeridas (p-median, k = 2)",
    subtitle = "Puntos azules = medoides (zonas ideales); rojo = galerías actuales"
  ) +
  theme_minimal()


