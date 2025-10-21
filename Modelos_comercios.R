# Librerías
library(sf)
library(dplyr)
library(ggplot2)
library(fixest)

# ------------------------------
# 1. Leer datos crudos y transformarlos para el modelo
# ------------------------------
gdf_mzas <- st_read("C:/Users/ricar/Documents/Definir la vocación de un predio/gdf_comercios_D.gpkg", quiet = TRUE)
gdf_mzas$D_RESTAURA[is.na(gdf_mzas$D_RESTAURA)] <- 0 
gdf_mzas$outlier_rest[is.na(gdf_mzas$outlier_rest)] <- 0
# Truncar valores extremos a un máximo de 10
gdf_mzas$D_RESTAURA <- pmin(gdf_mzas$D_RESTAURA, 10)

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
                       
                       "D_",        "D_ACT_DEPO","D_ADMIN_PU","D_ALQ_MAEQ","D_ALQ_VEST","D_AQL_HOEV","D_ARELIGIO","D_ASORG_RH","D_BANCA",   "D_BODEGAS",
                       "D_CAF_BEB", "D_CASUM_AG","D_CATE_COM","D_CERRAJ",  "D_COMM_DES","D_COMM_MAE","D_COMM_MAT","D_COMM_MOD","D_COM_COLU","D_COM_DEPE","D_COM_EQTE","D_COM_INST",
                       "D_COM_LENT","D_COM_MATH","D_COM_MODA","D_COM_MUDE","D_COM_PMED","D_COM_PRIN","D_COM_PSAL","D_COM_PVET","D_COM_RALL","D_COM_VEHY","D_CONF_PAC","D_CONMED_P",
                       "D_CONMED_1","D_CONSTRUC","D_CONSULT", "D_CREAC_AR","D_DISAB_MA","D_DIS_EDIC","D_EDUC_EXT","D_ED_BMS_P","D_ED_BMS_1","D_ED_ESP",  "D_ED_OF",   "D_ED_S_PR",
                       "D_ED_S_PU", "D_ENTR_NOC","D_ENV_PP",  "D_EQ_MOBOF","D_ESP_RECR","D_ESTACIO", "D_FAB_MADO","D_FAB_MAEQ","D_FAB_MUDE","D_FAB_PCON","D_FAB_QUIH","D_FAB_UTHO",
                       "D_FARMACIA","D_FOTO_FAX","D_GUARD_PY","D_HOSPEDAJ","D_HOSP_PRI","D_HOSP_PUB","D_IMPRESIO","D_LABS",    "D_LAVANTIN","D_LIBRPUB", "D_MANEJ_RE","D_MRESIDUO",
                       "D_MUS_BIB", "D_ORGCIV",  "D_PAN_REP", "D_PAPELER", "D_PROD_TAL","D_PROD_TRA","D_PROM_ESP","D_PURIF_AG","D_REP_ARHP","D_REP_AUTO","D_REP_MAQ", "D_RESTAURA",
                       "D_SALO_BEP","D_SANITARI","D_SEG_FIA", "D_SERV_ADM","D_SERV_AM", "D_SERV_ASS","D_SERV_AUD","D_SERV_AXT","D_SERV_CON","D_SERV_EDC","D_SERV_FIA","D_SERV_FUN",
                       "D_SERV_IID","D_SERV_INF","D_SERV_INM","D_SERV_VET","D_TELECOM", "D_TIENDAS_","D_TIEND_AB","D_TRANS_CA","D_TRANS__1","D_VENTA_AL","D_VIAJES_E","D_D14",    
                       "D_J10",     "D_J12",     "D_J13",     "D_M11",     "D_SF", "centroid_x", "centroid_y",
                       
                       "n_vecinos",        "POB0_14_vecinos", 
                       "P15A29A_vecinos",  "P30A59A_vecinos",  "P_60YMAS_vecinos", "PRESOE1_vecinos",  "POCUPAD_vecinos",  "GRAPROES_vecinos")

# Agregar a las variables predictoras
X_num_model_mzas <- c(X_num_model_mzas)
X_num_model_mzas <- setdiff(X_num_model_mzas, "D_RESTAURA")
X_cat_mzas <- c('NOM_MUN', 'RECUCALL_', 'RAMPAS_D', 'BANQUETA_', 'GUARNICI_',
                'ALUMPUB__', 'ARBOLES__', 'DRENAJEP_', 'cluster', "outlier_rest", 
                'TRANSCOL_', 'ACESOPER_', 'ACESOAUT_', 'PUESSEMI_', 'PUESAMBU_')

socio_vars <- c('P30A59A', 'P_60YMAS','PRESOE1', 'POCUPAD', 'GRAPROES')

# ------------------------------
# Definir variables del modelo
# ------------------------------
columna_objetivo <- "D_RESTAURA"
X_vars <- c(
  setdiff(X_num_model_mzas, columna_objetivo),
  X_cat_mzas
)

# Formatear y escalar variables numéricas y generar cuadrados
gdf_mzas <- gdf_mzas %>%
  mutate(across(all_of(X_num_model_mzas), ~ as.numeric(as.character(.)), .names = "{.col}"))
scaling_params <- list()
mean_y <- mean(gdf_mzas[[columna_objetivo]], na.rm = TRUE)
sd_y <- sd(gdf_mzas[[columna_objetivo]], na.rm = TRUE)
gdf_mzas[[columna_objetivo]] <- (gdf_mzas[[columna_objetivo]] - mean_y) / sd_y

# Crear función para desnormalizar predicciones después
desnormalizar <- function(x, media, sd) {
  return(x * sd + media)
}

# Escalar variables numéricas
for (var in setdiff(X_num_model_mzas, columna_objetivo)) { # ojo: no escala D_RESTAURA
  media_var <- mean(gdf_mzas[[var]], na.rm = TRUE)
  gdf_mzas[[var]][is.na(gdf_mzas[[var]])] <- media_var
  m <- mean(gdf_mzas[[var]])
  s <- sd(gdf_mzas[[var]])
  scaling_params[[var]] <- list(mean = m, sd = s)
  gdf_mzas[[var]] <- (gdf_mzas[[var]] - m) / s
  gdf_mzas[[paste0(var, "_sq")]] <- gdf_mzas[[var]]^2
}

# ------------------------------
# Combinar en un dataframe sin geometría
# ------------------------------
df_model <- gdf_mzas %>%
  filter(!is.na(.data[[columna_objetivo]])) %>%
  st_drop_geometry() %>%
  select(all_of(X_vars), all_of(columna_objetivo))

df_model[X_vars]


# ------------------------------
# XGBOOST 
# ------------------------------
library(caret)
library(xgboost)
library(fastDummies)

set.seed(123)
idx_train <- createDataPartition(df_model[[columna_objetivo]], p = 0.8, list = FALSE)
df_train <- df_model[idx_train, ]
df_test  <- df_model[-idx_train, ]

# Crear dummies para el xgboost
df_train_dummies <- dummy_cols(df_train %>% select(all_of(X_cat_mzas)), 
                               remove_first_dummy = TRUE, 
                               remove_selected_columns = TRUE)

df_test_dummies <- dummy_cols(df_test %>% select(all_of(X_cat_mzas)), 
                              remove_first_dummy = TRUE, 
                              remove_selected_columns = TRUE)

# Reemplazar categóricas por dummies
train_set <- df_train %>% select(-all_of(X_cat_mzas)) %>% bind_cols(df_train_dummies)
test_set  <- df_test  %>% select(-all_of(X_cat_mzas)) %>% bind_cols(df_test_dummies)

# Crear xbg matrix para el modelo
columna_objetivo <- "D_RESTAURA"
posicion <- which(names(train_set) == columna_objetivo)

train_matrix <- xgb.DMatrix(as.matrix(train_set[,-posicion]), label = train_set[,posicion])
test_matrix <- xgb.DMatrix(as.matrix(test_set[,-posicion]), label = test_set[,posicion])

# ------------------------------
# Definir hiperparámetros
# ------------------------------
etas <- c(0.001, 0.1)
depths <- c(4, 6, 8)
subsamples <- c(0.6, 0.8)
colsamples <- c(0.6, 0.8)
rounds_to_test <- c(2000, 2400)
lambdas <- c(0.5, 1)   # regularización L2
alphas  <- c(0.1, 0.5) # L1

# ------------------------------
# Entrenamiento de modelos XGBOOST
# ------------------------------
results_xgb <- data.frame()
best_rmse <- Inf
best_model <- NULL
best_params <- list()

start_time <- Sys.time()
for (nrounds in rounds_to_test) {
  for (max_depth in depths) {
    for (eta in etas) {
      for (subsample in subsamples) {
        for (colsample_bytree in colsamples) {
          for (lambda in lambdas) {
            for (alpha in alphas) {
              
              params <- list(
                objective = "reg:squarederror",
                eta = eta,
                max_depth = max_depth,
                subsample = subsample,
                colsample_bytree = colsample_bytree,
                lambda = lambda,
                alpha = alpha
              )
              
              cat(paste0("Entrenando: eta=", eta,
                         ", max_depth=", max_depth,
                         ", subsample=", subsample,
                         ", colsample_bytree=", colsample_bytree,
                         ", lambda=", lambda,
                         ", alpha=", alpha,
                         ", nrounds=", nrounds, "\n"))
              
              modelo <- xgb.train(
                params = params,
                data = train_matrix,
                nrounds = nrounds
              )
              
              pred <- predict(modelo, test_matrix)
              pred_desnorm <- desnormalizar(pred, mean_y, sd_y)
              
              y_true <- test_set[[columna_objetivo]]
              y_true_desnorm <- desnormalizar(y_true, mean_y, sd_y)
              
              SS_res <- sum((y_true_desnorm - pred_desnorm)^2)
              SS_tot <- sum((y_true_desnorm - mean(y_true_desnorm))^2)
              r_squared <- 1 - SS_res / SS_tot
              RMSE <- sqrt(mean((pred_desnorm - y_true_desnorm)^2))
              MSE <- mean((pred_desnorm - y_true_desnorm)^2)
              
              cat(sprintf("RMSE=%.4f | R²=%.4f\n", RMSE, r_squared))
              
              result <- data.frame(
                Rounds = nrounds,
                Max_Depth = max_depth,
                Eta = eta,
                Subsample = subsample,
                ColSample = colsample_bytree,
                Lambda = lambda,
                Alpha = alpha,
                RMSE = RMSE,
                MSE = MSE,
                R2 = r_squared
              )
              
              results_xgb <- rbind(results_xgb, result)
              
              if (RMSE < best_rmse) {
                best_rmse <- RMSE
                best_model <- modelo
                best_params <- result
              }
            }
          }
        }
      }
    }
  }
}

end_time <- Sys.time()
tiempo_xgb <- as.numeric(difftime(end_time, start_time, units = "secs"))
tiempo_xgb
# ------------------------------
# Mostrar resultados
# ------------------------------
cat("\nMejor RMSE:", best_rmse, "\n")
print(best_params)

resultados_tiempo <- rbind(
  resultados_tiempo,
  data.frame(Modelo = "XGBoost", TiempoSegundos = tiempo_xgb)
)

# Filtrar el mejor resultado
best_xgb <- results_xgb[which.min(results_xgb$RMSE), ]


# ------------------------------
# 6. Guardar modelo final
# ------------------------------
saveRDS(best_model, "modelo_xgb_comercios.rds")
saveRDS(best_params, "params_xgb_comercios.rds")
saveRDS(results_xgb, "resultados_gridsearch_xgb_comercios.rds")



## TEST CROSS VALIDATION

# ------------------------------
# Crear DMatrix completa
# ------------------------------
columna_objetivo <- "D_RESTAURA"
posicion <- which(names(df_model) == columna_objetivo)

dtrain <- xgb.DMatrix(
  data = as.matrix(df_model[,-posicion]),
  label = df_model[,posicion]
)

# ------------------------------
# Definir hiperparámetros
# ------------------------------
etas <- c(0.001, 0.01, 0.1)
depths <- c(4, 6, 8)
subsamples <- c(0.6, 0.8)
colsamples <- c(0.6, 0.8)
rounds_to_test <- c(100, 600, 800)

# ------------------------------
# Cross-validation XGBoost
# ------------------------------
results_xgb <- data.frame()
best_rmse <- Inf
best_params <- list()

start_time <- Sys.time()

for (nrounds in rounds_to_test) {
  for (max_depth in depths) {
    for (eta in etas) {
      for (subsample in subsamples) {
        for (colsample_bytree in colsamples) {
          
          params <- list(
            objective = "reg:squarederror",
            eta = eta,
            max_depth = max_depth,
            subsample = subsample,
            colsample_bytree = colsample_bytree
          )
          
          cat(paste0("CV: eta=", eta,
                     ", max_depth=", max_depth,
                     ", subsample=", subsample,
                     ", colsample_bytree=", colsample_bytree,
                     ", nrounds=", nrounds, "\n"))
          
          cv <- xgb.cv(
            params = params,
            data = dtrain,
            nrounds = nrounds,
            nfold = 5,
            early_stopping_rounds = 20,
            verbose = 0,
            metrics = "rmse"
          )
          
          best_iter <- cv$best_iteration
          rmse <- cv$evaluation_log[best_iter, "test_rmse_mean"]
          
          cat(sprintf("CV RMSE=%.4f at round %d\n", rmse, best_iter))
          
          result <- data.frame(
            Rounds = best_iter,
            Max_Depth = max_depth,
            Eta = eta,
            Subsample = subsample,
            ColSample = colsample_bytree,
            RMSE = rmse
          )
          
          results_xgb <- rbind(results_xgb, result)
          
          if (rmse < best_rmse) {
            best_rmse <- rmse
            best_params <- result
          }
        }
      }
    }
  }
}

end_time <- Sys.time()
tiempo_xgb <- as.numeric(difftime(end_time, start_time, units = "secs"))

# ------------------------------
# Entrenar modelo final con mejor combinación
# ------------------------------
cat("\nMejor combinación por CV:\n")
print(best_params)

# Entrena modelo final con todos los datos y `best_params$Rounds`
best_model <- xgb.train(
  params = list(
    objective = "reg:squarederror",
    eta = best_params$Eta,
    max_depth = best_params$Max_Depth,
    subsample = best_params$Subsample,
    colsample_bytree = best_params$ColSample
  ),
  data = dtrain,
  nrounds = best_params$Rounds
)

# ------------------------------
# Guardar resultados
# ------------------------------
resultados_tiempo <- rbind(
  resultados_tiempo,
  data.frame(Modelo = "XGBoost CV", TiempoSegundos = tiempo_xgb)
)

saveRDS(best_model, "modelo_xgb_comercios_cv.rds")
saveRDS(best_params, "params_xgb_comercios_cv.rds")
saveRDS(results_xgb, "resultados_cv_xgb_comercios.rds")
