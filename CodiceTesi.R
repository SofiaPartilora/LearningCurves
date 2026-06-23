
rm(list = ls())


library(dplyr)
library(synthpop)

setwd("C:\\Users\\Sofia Partilora\\OneDrive\\Desktop")
raw_data <- readxl::read_xlsx('strategy_wide_solo_event.xlsx')
raw_data <- raw_data[raw_data$record_id >= 68, ] # per ora rimaniamo fino al 68

# MMSE resa numerica
raw_data$totale_mmse_t0_arm_1 <- as.numeric(raw_data$totale_mmse_t0_arm_1)
raw_data$totale_mmse_t1_dimissione_56_arm_1 <- as.numeric(raw_data$totale_mmse_t1_dimissione_56_arm_1)
raw_data$totale_mmse_t1_dimissione_ex_2_arm_1 <- as.numeric(raw_data$totale_mmse_t1_dimissione_ex_2_arm_1)

# prendo sindromi lacunari come reference 
raw_data$ictus_ischemico_circ_post_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 2, 1, 0)
raw_data$ictus_ischemico_compl_circ_ant_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 3, 1, 0)
raw_data$ictus_ischemico_parz_circ_ant_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 4, 1, 0)

# nessun lato come reference
raw_data$lato_lesione_destro_t0  <- ifelse(raw_data$lato_t0_arm_1 == 1, 1, 0)
raw_data$lato_lesione_sinistro_t0 <- ifelse(raw_data$lato_t0_arm_1 == 2, 1, 0)
raw_data$lato_lesione_bilaterale_t0 <- ifelse(raw_data$lato_t0_arm_1 == 3, 1, 0)

# Dividere in due la variabile: sede lesione
# 1 se tronco e cerello (sede da 7 a 10) <- lesione sotto tentoriale
# 1 tutto il resto <- lesione sopra tentoriale
raw_data$lesione_sopratentoriale <- ifelse(
  rowSums(raw_data[, paste0("sede_lesione___", 1:6, "_t0_arm_1")], na.rm = TRUE) > 0,
  1, 0
)
raw_data$lesione_sottotentoriale <- ifelse(
  rowSums(raw_data[, paste0("sede_lesione___", 7:10, "_t0_arm_1")], na.rm = TRUE) > 0,
  1, 0
)


# coalesce prende il primo valore non NA tra le variabili, quindi guarda prima se ho un valore al 
# codice 26 e poi sennò prende quello con codice 56

raw_data <- raw_data %>%
  mutate(
    
    mbi_t1   = coalesce(totale_mbi_t1_dimissione_ex_2_arm_1,   totale_mbi_t1_dimissione_56_arm_1),
    
    tct_t1   = coalesce(totale_tct_t1_dimissione_ex_2_arm_1,   totale_tct_t1_dimissione_56_arm_1),
    
    mmse_t1  = coalesce(totale_mmse_t1_dimissione_ex_2_arm_1,  totale_mmse_t1_dimissione_56_arm_1),
    
    fac_t1   = coalesce(fac_t1_dimissione_ex_2_arm_1,          fac_t1_dimissione_56_arm_1),
    
    sppb_t1  = coalesce(totale_sppb_t1_dimissione_ex_2_arm_1,  totale_sppb_t1_dimissione_56_arm_1),
    
    mrs_t1   = coalesce(mrs_t1_dimissione_ex_2_arm_1,          mrs_t1_dimissione_56_arm_1),
    
    scala_instabilita_clinica_1_t1 = coalesce(scala_instabilit_clinica___1_t1_dimissione_ex_2_arm_1,
                                              scala_instabilit_clinica___1_t1_dimissione_56_arm_1),
    
    scala_instabilita_clinica_2_t1 = coalesce(scala_instabilit_clinica___2_t1_dimissione_ex_2_arm_1,
                                              scala_instabilit_clinica___2_t1_dimissione_56_arm_1),
    
    dimissione_presso_t1 = coalesce(dimissione_presso_t1_dimissione_ex_2_arm_1,
                                    dimissione_presso_t1_dimissione_56_arm_1)
    
  )


# codebook summary of the variables
codebook.syn(raw_data)$tab 


# ripuliamo le variabili che non ci interessano più:
var_to_omit <- c( 
                  'totale_mbi_t1_dimissione_ex_2_arm_1', 'totale_mbi_t1_dimissione_56_arm_1',
                  'mrs_t1_dimissione_ex_2_arm_1', 'mrs_t1_dimissione_56_arm_1',
                  'fac_t1_dimissione_ex_2_arm_1', 'fac_t1_dimissione_56_arm_1',
                  'totale_sppb_t1_dimissione_ex_2_arm_1', 'totale_sppb_t1_dimissione_56_arm_1',
                  'totale_mmse_t1_dimissione_ex_2_arm_1', 'totale_mmse_t1_dimissione_56_arm_1',
                  'lato_t0_arm_1', 'tipologia_ictus_ischemico_2_t0_arm_1',
                  'totale_tct_t1_dimissione_ex_2_arm_1', 'totale_tct_t1_dimissione_56_arm_1',
                  'dimissione_presso_t1_dimissione_ex_2_arm_1', 'dimissione_presso_t1_dimissione_56_arm_1',
                  'tct_t1', 'mmse_t1', 'fac_t1', 'sppb_t1', 'mrs_t1', 'scala_instabilita_clinica_1_t1', 
                  'scala_instabilita_clinica_2_t1', 'dimissione_presso_t1', 'mrs_fu_t2_arm_1', 'fac_fu_t2_arm_1', 
                  'totale_mbi_fu_t2_arm_1', 'fwc_fu_t2_arm_1', 'fai_tot_t3_arm_1', 'mrs_fu_t3_arm_1', 'fac_fu_t3_arm_1',
                  'totale_mbi_fu_t3_arm_1', 'fwc_fu_t3_arm_1', "sede_lesione___1_t0_arm_1", "sede_lesione___2_t0_arm_1",
                  "sede_lesione___3_t0_arm_1", "sede_lesione___4_t0_arm_1", "sede_lesione___5_t0_arm_1", "sede_lesione___6_t0_arm_1",
                  "sede_lesione___7_t0_arm_1", "sede_lesione___8_t0_arm_1", "sede_lesione___9_t0_arm_1","sede_lesione___10_t0_arm_1"
)


# tolgo tutte le variabili non utili + elimino osservazioni con arrivo <0 o >40
clean_data <- raw_data %>%
  select(-all_of(var_to_omit)) %>%
  filter(is.na(arr_evento_t0_arm_1) | 
           (arr_evento_t0_arm_1 >= 0 & arr_evento_t0_arm_1 <= 40))



# --------------
# imputo valori:

id_imp <- c(85, 187, 378, 402, 411, 414, 422, 430, 444, 459, 489)
mbi_imp <- c(87, 91, 67, 67, 85, 100, 43, 95, 100, 98, 100)

for (i in seq_along(id_imp)){
  
  clean_data$mbi_t1[clean_data$record_id == id_imp[i]] <- mbi_imp[i]
  
}


# elimino le variabili con più del 50% di missing 
perc_missing <- colMeans(is.na(clean_data)) * 100
vars_da_rimuovere <- names(perc_missing[perc_missing >= 50])

clean_data <- clean_data[, !(names(clean_data) %in% vars_da_rimuovere)]


# DATASET PULITO
write.csv(clean_data, "clean_dataset.csv")

# ================================================================================================ #
#                                         SPLIT & IMPUTE                                           #
# ================================================================================================ #

# libraries:
library(tidyverse)
library(caret)
library(synthpop)
library(recipes)

set.seed(2026)

# --------------------------------------------------------------------------------------------------

# import dataset
original <- read_csv('clean_dataset.csv')[,-c(1,2)]


# ------------------ #
# HOLD-OUT SPLITTING #
# ------------------ #
dir.create('hold_out', showWarnings = F)

split_random <- function(df, p = 0.70, seed = 1) {
  set.seed(seed)
  n <- nrow(df)
  idx <- sample(seq_len(n), size = floor(p * n))
  list(
    train = df[idx, ],
    test  = df[-idx, ]
  )
}

split <- split_random(original, p = .8, seed = 2026)

develop <- split$train
test <- split$test

write.csv(develop, "hold_out/development.csv", row.names=F)
write.csv(test, "hold_out/test.csv", row.names=F)


# ------------------ #
#  CROSS VALIDATION  #
# ------------------ #


folds <- createFolds(rownames(develop), k = 5, list = T, returnTrain = F)

dir.create('folds_csv', showWarnings = F)

folds_spl <- lapply(folds,
                    function(x){
                      validation <- develop[x,]
                      train <- develop[-x,]
                      list(train = train, validation = validation) 
                    }
)

for (i in seq_along(folds_spl)) {
  write.csv(folds_spl[[i]]$train,      paste0("folds_csv/train_fold", i, ".csv"), row.names = F)
  write.csv(folds_spl[[i]]$validation, paste0("folds_csv/val_fold",   i, ".csv"), row.names = F)
}


# ------------------ #
#     IMPUTATION     #
# ------------------ #


dir.create('folds_imputed', showWarnings = F)

k = 5 # neighbours to include, between 5-10

for (i in seq_along(folds_spl)){
  
  fold_train <- folds_spl[[i]]$train
  fold_val <- folds_spl[[i]]$validation
  
  rec <- recipe(~., data=fold_train) %>%
    step_impute_knn(everything(), neighbors = k) %>%
    prep(training = fold_train)
  
  
  train_imp <- bake(rec, new_data=NULL)
  val_imp <- bake(rec, new_data = fold_val)
  
  write.csv(train_imp, paste0("folds_imputed/train_fold", i, ".csv"), row.names = F)
  write.csv(val_imp,   paste0("folds_imputed/val_fold",   i, ".csv"), row.names = F)
  
}

## Imputing development and test set

dir.create('hold_out_imputed', showWarnings = F)

rec_dev <- recipe(~., data=develop) %>%
  step_impute_knn(everything(), neighbors = k) %>%
  prep(training = develop)

dev_imp <- bake(rec_dev, new_data=NULL)
test_imp <- bake(rec_dev, new_data = test)

write.csv(dev_imp, paste0("hold_out_imputed/development.csv"), row.names = F)
write.csv(test_imp,   paste0("hold_out_imputed/test.csv"), row.names = F)


# ------------------ #
#     SYNTHETIZE     #
# ------------------ #

dir.create('folds_synthetic', showWarnings = F)

for ( i in seq_along(folds_spl)) {
  
  train_imp <- read_csv(paste0("folds_imputed/train_fold", i, ".csv"))
  
  n_real <- nrow(train_imp)
  n_synth <- 2000 - n_real
  
  synth <- syn(train_imp, k= n_synth, seed=2026)
  
  train_augmented <- rbind(train_imp, synth$syn)
  
  write.csv(train_augmented, paste0("folds_synthetic/train_syn_fold", i, ".csv"), row.names = F)
  
  cat("Fold", i, "- real:", n_real, "| synthetic:", n_synth, 
      "| totale:", nrow(train_augmented), "\n")
  
}


## synthetize also development
dir.create("development_synthetic", showWarnings = F)

dev_imp <- read_csv("hold_out_imputed/development.csv")

n_real <- nrow(dev_imp)
n_synth <- 10000 - n_real

synth <- syn(dev_imp, k= n_synth, seed=2026)

dev_augmented <- rbind(dev_imp, synth$syn)
write.csv(dev_augmented, "development_synthetic/development_syn.csv", row.names = F)

cat("Development:", n_real, "| synthetic:", n_synth, "| totale:", nrow(dev_augmented), "\n")



# ======================================================= #
#                    ANALISI DESCRITTIVA                  #
# ======================================================= #

library(tidyverse)
library(dplyr)
library(tableone)


dev_data <- read_csv('hold_out/development.csv')
test_data <- read_csv('hold_out/test.csv')

train1 <- read_csv('folds_imputed/train_fold1.csv')
train2 <- read_csv('folds_imputed/train_fold2.csv')
train3 <- read_csv('folds_imputed/train_fold3.csv')
train4 <- read_csv('folds_imputed/train_fold4.csv')
train5 <- read_csv('folds_imputed/train_fold5.csv')

train_imp <- rbind(train1, train2, train3, train4, train5)

syn_train1 <- read_csv('folds_synthetic/train_syn_fold1.csv')
syn_train2 <- read_csv('folds_synthetic/train_syn_fold2.csv')
syn_train3 <- read_csv('folds_synthetic/train_syn_fold3.csv')
syn_train4 <- read_csv('folds_synthetic/train_syn_fold4.csv')
syn_train5 <- read_csv('folds_synthetic/train_syn_fold5.csv')

syn_train <- rbind(syn_train1, syn_train2, syn_train3, syn_train4, syn_train5)



get_bin_vars <- function(df) {
  names(df)[sapply(df, function(x) {
    ux <- unique(na.omit(x))
    all(ux %in% c(0,1))
  })]
}

make_tableone <- function(df1, df2, label1, label2) {
  
  df1 <- df1 %>% mutate(group = label1)
  df2 <- df2 %>% mutate(group = label2)
  
  combined <- bind_rows(df1, df2)
  
  bin_vars <- get_bin_vars(combined)
  
  tab <- CreateTableOne(
    vars = setdiff(names(combined), "group"),
    strata = "group",
    data = combined,
    factorVars = bin_vars,
    test = TRUE
  )
  
  print(tab, test = TRUE)
}
extract_tableone <- function(tab) {
  df <- print(
    tab,
    nonnormal = TRUE,
    quote = FALSE,
    noSpaces = TRUE,
    test = TRUE,
    printToggle = FALSE
  )
  
  df <- as.data.frame(df)
  df <- tibble::rownames_to_column(df, "variable")
  df
}
raw_data <- raw_data %>%
  mutate(across(where(is.character),
                ~ suppressWarnings(as.numeric(gsub(",", ".", .)))))


# table 1: raw vs clean dataset

raw_clean_table <- make_tableone(raw_data, clean_data, "raw", "clean")
View(raw_clean_table)

# --------
# table 2: dev vs test

dev_test_table <- make_tableone(dev_data, test_data, "dev", "test_set")
View(dev_test_table)

# --------
# table 3: imp vs syn trains

train_compare_table <- make_tableone(train_imp, syn_train, "imputed", "synthetic")
View(train_compare_table)


# ======================================================= #
#              CARICAMENTO FOLD PER TUNING                #
# ======================================================= #


#Carichiamo i 5 fold in una lista. Ogni elemento contiene una coppia train (sintetico aumentato) e val (imputato)
load_folds <- function(n = 5) {
  lapply(1:n, function(i) {
    train <- read_csv(paste0("folds_synthetic/train_syn_fold", i, ".csv"), show_col_types = FALSE)
    val   <- read_csv(paste0("folds_imputed/val_fold",         i, ".csv"), show_col_types = FALSE)
    list(train = train, val = val)
  })
}

folds_data <- load_folds()


development_syn <- read_csv("development_synthetic/development_syn.csv")
test_imp <- read_csv("hold_out_imputed/test.csv")

#Output continuo considerato
outcome <- "mbi_t1"

#Usiamo l'RMSE come misura di errore 
rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}



# ======================================================= #
#         FUNZIONE GENERICA DI GRID SEARCH                #
# ======================================================= #

# per ogni riga della griglia:
#   1. addestra il modello sui 5 fold sintetici
#   2. valida sui rispettivi 5 fold imputati
#   3. calcola i 5 RMSE e ne fa la media
# restituisce il dataframe ordinato per mean_rmse crescente



library(e1071)
library(rpart)
library(ranger)
library(xgboost)
library(tidyverse)

#Cuore del tuning: per ogni riga della griglia di iperparametri prende una combinazione 
#di iperparametri, addestra il modello sui 5 fold di training sintetici, lo valida sui 5 fold di validation imputati
#calcola i 5 RMSE e ne fa la media e la deviazione standard, salva il risultato
run_grid <- function(param_grid, fit_fn, predict_fn,
                     folds = folds_data, out = outcome) {
  
  results <- vector("list", nrow(param_grid))
  
  for (g in seq_len(nrow(param_grid))) {
    
    params     <- param_grid[g, , drop = FALSE]
    fold_rmses <- numeric(length(folds))
    
    for (i in seq_along(folds)) {
      train <- folds[[i]]$train
      val   <- folds[[i]]$val
      model <- fit_fn(params, train, out)
      pred  <- predict_fn(model, val, out)
      fold_rmses[i] <- rmse(val[[out]], pred)
    }
    
    results[[g]] <- cbind(params,
                          mean_rmse = mean(fold_rmses),
                          sd_rmse   = sd(fold_rmses))
    
    cat(sprintf("Grid %d/%d | mean RMSE = %.4f\n",
                g, nrow(param_grid), mean(fold_rmses)))
  }
  
  bind_rows(results) %>% arrange(mean_rmse)
}
#restituisce la griglia ordinata per RMSE crescente, quindi la riga 1 è la configurazione migliore


#Per ognuno dei 3 algoritmi facciamo: 
#_grid: per definire la griglia degli iperparametri (expand.grid crea automaticamente tutte le combinazioni di iperparametri)
#_fit: per definire come fittare il modello
#_predict: per definire come predire
#run_grid prova tutte le combinazioni e le salva in un csv

# ======================================================= #
#                        SVM                              #
# ======================================================= #

svm_grid <- expand.grid(
  cost  = c(0.1, 1, 10, 100),
  gamma = c(0.001, 0.01, 0.1, 1)
)

svm_fit <- function(params, train, out) {
  svm(as.formula(paste(out, "~ .")), data = train,
      kernel = "radial",
      cost   = params$cost,
      gamma  = params$gamma)
}

svm_predict <- function(model, val, out) {
  as.numeric(predict(model, val))
}

cat("\n=== SVM ===\n")
svm_results <- run_grid(svm_grid, svm_fit, svm_predict)
write_csv(svm_results, "tuning_svm.csv")
cat("Migliore SVM:\n"); print(head(svm_results, 1))


# ======================================================= #
#                    RANDOM FOREST                        #
# ======================================================= #


#controllare che non rifaccia ottimizzazione interna !!!
rf_grid <- expand.grid(
  num.trees     = c(100, 300, 500),
  mtry          = c(5, 10, 20),
  min.node.size = c(1, 5, 10)
)

rf_fit <- function(params, train, out) {
  ranger(as.formula(paste(out, "~ .")), data = train,
         num.trees     = params$num.trees,
         mtry          = params$mtry,
         min.node.size = params$min.node.size,
         seed          = 2026)
}

rf_predict <- function(model, val, out) {
  predict(model, val)$predictions
}

cat("\n=== RANDOM FOREST ===\n")
rf_results <- run_grid(rf_grid, rf_fit, rf_predict)
write_csv(rf_results, "tuning_random_forest.csv")
cat("Migliore Random Forest:\n"); print(head(rf_results, 1))


# ======================================================= #
#                       XGBOOST                           #
# ======================================================= #

xgb_grid <- expand.grid(
  eta              = c(0.01, 0.1, 0.3),
  max_depth        = c(3, 5, 7),
  nrounds          = c(100, 300, 500),
  subsample        = c(0.7, 1.0),
  colsample_bytree = c(0.7, 1.0)
)

xgb_fit <- function(params, train, out) {
  xgboost(data             = as.matrix(train %>% select(-all_of(out))),
          label            = train[[out]],
          eta              = params$eta,
          max_depth        = params$max_depth,
          nrounds          = params$nrounds,
          subsample        = params$subsample,
          colsample_bytree = params$colsample_bytree,
          objective        = "reg:squarederror",
          verbose          = 0)
}

xgb_predict <- function(model, val, out) {
  predict(model, as.matrix(val %>% select(-all_of(out))))
}

cat("\n=== XGBOOST ===\n")
xgb_results <- run_grid(xgb_grid, xgb_fit, xgb_predict)
write_csv(xgb_results, "tuning_xgboost.csv")
cat("Migliore XGBoost:\n"); print(head(xgb_results, 1))



# ======================================================= #
#            RIEPILOGO MIGLIORI PER ALGORITMO             #
# ======================================================= #

#Prendiamo ora la migliore configurazione di ciascun algoritmo (riga 1 di ogni risultato già ordinato)
#e le mette in un'unica tabella
#Si seleziona poi il vincitore assoluto come il minimo tra i 3

#Creiamo una tabella con 3 righe, una per ciascun algoritmo. 
#Con mutate aggiungiamo una colonna nel dataframe chiamata "algorithm" con il valore "SVM"...
#.before=1 dice dove posizionare la nuova colonna, che nel nostro caso vogliamo come prima
# %>% vuol dire "prendi il risultato di sinistra e passalo come input alla funzione di destra"
best_summary <- bind_rows(
  head(svm_results, 1) %>% mutate(algorithm = "SVM",           .before = 1),
  head(rf_results,  1) %>% mutate(algorithm = "Random Forest", .before = 1),
  head(xgb_results, 1) %>% mutate(algorithm = "XGBoost",       .before = 1)
)

write_csv(best_summary, "tuning_best_summary.csv")
cat("\n=== MIGLIORE CONFIGURAZIONE PER ALGORITMO ===\n")
print(best_summary)


# algoritmo vincitore = quello con mean_rmse minimo tra i 3
winner <- best_summary %>% slice_min(mean_rmse, n = 1)
cat(sprintf("\nAlgoritmo vincitore: %s (mean CV RMSE = %.4f)\n",
            winner$algorithm, winner$mean_rmse))



# ======================================================= #
#        FIT DEL VINCITORE SU UN TRAINING SET             #
# ======================================================= #

#Funzione generica che sa come addestrare qualsiasi dei 3 algoritmi
#Prende in input l'algoritmo migliore, i suoi iperparametri migliori, 
#un training set e un test set e restituisce il modello, 
#le predizioni e l'RMSE


fit_winner <- function(algorithm, params, train, test, out = outcome) {
  
  f      <- as.formula(paste(out, "~ ."))
  actual <- test[[out]]
  
  if (algorithm == "SVM") {
    model     <- svm(f, data = train, kernel = "radial",
                     cost  = params$cost,
                     gamma = params$gamma)
    predicted <- as.numeric(predict(model, test))
  } 
  else if (algorithm == "Random Forest") {
    model     <- ranger(f, data = train,
                        num.trees     = params$num.trees,
                        mtry          = params$mtry,
                        min.node.size = params$min.node.size,
                        seed          = 2026)
    predicted <- predict(model, test)$predictions
  } 
  else if (algorithm == "XGBoost") {
    model     <- xgboost(
      data             = as.matrix(train %>% select(-all_of(out))),
      label            = train[[out]],
      eta              = params$eta,
      max_depth        = params$max_depth,
      nrounds          = params$nrounds,
      subsample        = params$subsample,
      colsample_bytree = params$colsample_bytree,
      objective        = "reg:squarederror",
      verbose          = 0)
    predicted <- predict(model, as.matrix(test %>% select(-all_of(out))))
  }
  list(model     = model,
       predicted = predicted,
       actual    = actual,
       rmse      = rmse(actual, predicted))
}


# ======================================================= #
#                   LEARNING CURVE                        #
# ======================================================= #

#Sequenza di dimensioni campionarie da testare
sample_sizes <- c(1, 25, 50, 75, 100,
                  seq(150, 1000, by = 50),
                  seq(1100, 2000, by = 100))

learning_curve <- vector("list", length(sample_sizes))

for (s_idx in seq_along(sample_sizes)) {
  
  n_sub     <- sample_sizes[s_idx]
  fold_rmses <- numeric(length(folds_data))
  
  for (i in seq_along(folds_data)) {
    
    train_fold <- folds_data[[i]]$train
    val_fold   <- folds_data[[i]]$val
    
    # se n_sub > righe disponibili nel fold, usa tutto il fold
    n_sample <- min(n_sub, nrow(train_fold))
    
    set.seed(2026 + i + s_idx * 100)
    idx_sub    <- sample(seq_len(nrow(train_fold)), size = n_sample)
    train_sub  <- train_fold[idx_sub, ]
    fit_sub <- fit_winner(
      algorithm = winner$algorithm,
      params    = winner,
      train     = train_sub,
      test      = val_fold
    )
    
    fold_rmses[i] <- fit_sub$rmse
  }
  
  learning_curve[[s_idx]] <- tibble(
    n_train   = n_sub,
    rmse_mean = mean(fold_rmses),
    rmse_sd   = sd(fold_rmses),
    algorithm = winner$algorithm
  )
  
  cat(sprintf("n_train = %4d | mean RMSE = %.4f | sd = %.4f\n",
              n_sub, mean(fold_rmses), sd(fold_rmses)))
}

learning_curve <- bind_rows(learning_curve)
write_csv(learning_curve, "learning_curve.csv")



# ======================================================= #
#                  PLOT LEARNING CURVE                    #
# ======================================================= #

ggplot(learning_curve, aes(x = n_train, y = rmse_mean)) +
  geom_ribbon(aes(ymin = rmse_mean - rmse_sd,
                  ymax = rmse_mean + rmse_sd),
              fill = "#2E6DA4", alpha = 0.15) +
  geom_line(colour = "#2E6DA4", linewidth = 1) +
  geom_point(colour = "#2E6DA4", size = 3) +
  geom_text(aes(label = sprintf("%.2f", rmse_mean)),
            vjust = -1, size = 3.2, colour = "grey30") +
  scale_x_continuous(breaks = learning_curve$n_train) +
  labs(
    title    = paste("Learning Curve –", winner$algorithm),
    subtitle = "Media RMSE sui 5 fold di validation per ogni dimensione campionaria",
    x        = "Dimensione del training set (n)",
    y        = "RMSE medio (validation set)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", colour = "#1B3A5C"),
    plot.subtitle    = element_text(colour = "grey40"),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 9)
  )

ggsave("learning_curve.png", width = 12, height = 6, dpi = 300)



# Basandoci su quanto detto nello studio di Zaloumis et al. (2025), identifichiamo il plateau della curva visivamente
#e definiamo la suturazione come il punto in cui l'RMSE smette di cambiare significativamente 
n_target <- 400


# ======================================================= #
#     REFIT DEL MODELLO VINCITORE SUL CAMPIONE TARGET     #
# ======================================================= #


if (!is.null(n_target)) {
  
  # Carico il development set sintetico
  development_syn <- read_csv("development_synthetic/development_syn.csv", show_col_types = FALSE)
  test_imp <- read_csv("hold_out_imputed/test.csv")
  
  # Estraggo un campione casuale di dimensione n_target dal development
  set.seed(2026)
  idx_target  <- sample(seq_len(nrow(development_syn)), size = min(n_target, nrow(development_syn)))
  dev_target  <- development_syn[idx_target, ]
  
  cat(sprintf("Campione estratto dal development set: %d osservazioni\n", nrow(dev_target)))
  
  # Refit del modello vincitore e valutazione sul test set imputato
  final_fit <- fit_winner(
    algorithm = winner$algorithm,
    params    = winner,
    train     = dev_target,
    test      = test_imp
  )
  
  cat(sprintf("\n=== PERFORMANCE FINALE SUL TEST SET (n_train = %d) ===\n", n_target))
  cat(sprintf("Algoritmo: %s\n", winner$algorithm))
  cat(sprintf("RMSE sul test set: %.4f\n", final_fit$rmse))
  
  # Salvo le predizioni finali
  final_predictions <- tibble(
    actual    = final_fit$actual,
    predicted = final_fit$predicted,
    residual  = final_fit$actual - final_fit$predicted
  )
  write_csv(final_predictions, "final_predictions.csv")
  
  # Plot predetti vs osservati
  ggplot(final_predictions, aes(x = actual, y = predicted)) +
    geom_point(alpha = 0.6, colour = "#2E6DA4", size = 2) +
    geom_abline(slope = 1, intercept = 0,
                colour = "#E05C2A", linetype = "dashed", linewidth = 1) +
    labs(
      title    = paste("Predicted vs Actual –", winner$algorithm),
      subtitle = sprintf("n_train = %d | RMSE = %.4f", n_target, final_fit$rmse),
      x        = "Actual mBI",
      y        = "Predicted mBI"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title       = element_text(face = "bold", colour = "#1B3A5C"),
      plot.subtitle    = element_text(colour = "grey40"),
      panel.grid.minor = element_blank()
    )
  
  ggsave("final_predicted_vs_actual.png", width = 8, height = 6, dpi = 300)
  
} else {
  cat("Imposta n_target manualmente per procedere con il refit.\n")
}


# ======================================================= #
#         R² SUL TEST SET (VALIDAZIONE ESTERNA)           #
# ======================================================= #

# R² = 1 - SS_res / SS_tot
ss_res_test <- sum((final_fit$actual - final_fit$predicted)^2)
ss_tot_test <- sum((final_fit$actual - mean(final_fit$actual))^2)
r2_test     <- 1 - ss_res_test / ss_tot_test

cat(sprintf("R² sul test set: %.4f\n", r2_test))



# ======================================================= #
#              INVERSE POWER LAW FIT                      #
# ======================================================= #

# Fittiamo E(n) = a * n^(-b) + c sulla learning curve
# Usiamo nls() con fallback su nlsLM() (più robusto) se non converge

library(minpack.lm)  

#Valori inziali per l'ottimizzazione. La convergenza di nls() dipende molto da questi valori.
#Se quindi il modello non converge bisogna cambiarli guardando il range dell'RMSE
start_vals <- list(a = 18, b = 0.5, c = 13)

#a: RMSE iniziale (~30) - asintoto (~12) = ~18
#b: tasso di decadimento di default 
#c: asintoto: la curva si stabilizza intorno a 13

#Proviamo con nls(), se non converge usiamo nlsLM() che è più robusto perchè usa 
#l'algoritmo di Levenberg-Marquardt
ipl_fit <- tryCatch(
  nls(
    rmse_mean ~ a * n_train^(-b) + c,
    data    = learning_curve,
    start   = start_vals,
    control = nls.control(maxiter = 2000, tol = 1e-6)
  ),
  error = function(e) {
    cat("nls() non converge, uso nlsLM()...\n")
    nlsLM(
      rmse_mean ~ a * n_train^(-b) + c,
      data    = learning_curve,
      start   = start_vals,
      control = nls.lm.control(maxiter = 2000)
    )
  }
)

summary(ipl_fit)

#Estraiamo i tre parametri stimati dal modello
a_hat <- coef(ipl_fit)["a"]
b_hat <- coef(ipl_fit)["b"]
c_hat <- coef(ipl_fit)["c"]

cat(sprintf("a = %.4f | b = %.4f | c = %.4f\n", a_hat, b_hat, c_hat))

#Calcoliamo l'R² manualmente perchè nls() non lo fornisce direttamente. 
#Misura quanto bene la curva fittata riproduce i punti osservatu
ss_res <- sum((learning_curve$rmse_mean -
                 (a_hat * learning_curve$n_train^(-b_hat) + c_hat))^2)
ss_tot <- sum((learning_curve$rmse_mean - mean(learning_curve$rmse_mean))^2)
r2     <- 1 - ss_res / ss_tot
cat(sprintf("R² = %.4f\n", r2))
#Valori prossimi ad 1 indicano un buon adattamento 


# ======================================================= #
#         STIMA DELLA DIMENSIONE CAMPIONARIA              #
# ======================================================= #

#Dobbiamo scegliere il valore di rms_target che indica il target di RMSE che vogliamo raggiungere.
#In genere si sceglie il valore di RMSE ottenuto nello studio di riferimento (Campagnini)
#oppure come il punto visivo di plateau delle curva empirica.
rmse_target <- 13
cat(sprintf("RMSE target: %.4f\n", rmse_target))

#Invertiamo: n = (a / (target - c))^(1/b)
#Il controllo target > c_hat è fondamentale: se il target è inferiore all'asintoto c
#il modello non raggiungerà mai quella prestazione indipendentemente dalla dimensione del campione
#e il target è fisicamente irraggiungibile 
if (rmse_target > c_hat) {
  n_required <- (a_hat / (rmse_target - c_hat))^(1 / b_hat)
  cat(sprintf("Dimensione campionaria stimata: %.0f osservazioni\n", n_required))
} else {
  cat("Il target RMSE è inferiore all'asintoto c: target irraggiungibile.\n")
  n_required <- NA
}


# ======================================================= #
#         PLOT CON CURVA FITTATA SOVRAPPOSTA               #
# ======================================================= #

n_seq     <- seq(1, max(learning_curve$n_train), length.out = 500)
rmse_pred <- a_hat * n_seq^(-b_hat) + c_hat
ipl_curve <- tibble(n_train = n_seq, rmse_fitted = rmse_pred)


#geom_ribbon è la banda grigia che rappresenta la variabilità tra i 5 fold
#geom_line è la curva fittata sovrapposta ai punti empirici
p <- ggplot() +
  geom_ribbon(data = learning_curve,
              aes(x = n_train,
                  ymin = rmse_mean - rmse_sd,
                  ymax = rmse_mean + rmse_sd),
              fill = "#2E6DA4", alpha = 0.15) +
  geom_point(data = learning_curve,
             aes(x = n_train, y = rmse_mean),
             colour = "#2E6DA4", size = 3) +
  geom_line(data = learning_curve,
            aes(x = n_train, y = rmse_mean),
            colour = "#2E6DA4", linewidth = 1) +
  geom_line(data = ipl_curve,
            aes(x = n_train, y = rmse_fitted),
            colour = "#E05C2A", linewidth = 1, linetype = "dashed") +
  labs(
    title    = paste("Inverse Power Law Fit –", winner$algorithm),
    subtitle = sprintf("E(n) = %.3f · n^(-%.3f) + %.3f  |  R² = %.3f  |  RMSE target = %.3f",
                       a_hat, b_hat, c_hat, r2, rmse_target),
    x        = "Dimensione del training set (n)",
    y        = "RMSE medio (validation set)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", colour = "#1B3A5C"),
    plot.subtitle    = element_text(colour = "grey40"),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 9)
  )


#geom_vline è la linea verticale tratteggiata che indica n* sull'asse delle ascisse
if (!is.na(n_required)) {
  p <- p +
    geom_vline(xintercept = n_required,
               colour = "#E05C2A", linetype = "dotted", linewidth = 0.8) +
    annotate("text",
             x     = n_required + 30,
             y     = max(learning_curve$rmse_mean) * 0.95,
             label = sprintf("n = %.0f", n_required),
             colour = "#E05C2A", size = 3.5, hjust = 0)
}

p + scale_x_continuous(breaks = learning_curve$n_train)

ggsave("learning_curve_ipl.png", width = 12, height = 6, dpi = 300)





# ======================================================= #
#   RILEY ET AL. (2019) — con i tuoi valori               #
# ======================================================= #


p      <- 70      # parametri stimati dal modello lineare proxy
R2_app <- 0.837^2  # R² dello studio di campagnini 
sd_y   <- sd(development_syn$mbi_t1)   # deviazione standard del mBI nel tuo dataset
mean_y <- mean(development_syn$mbi_t1) # media del mBI nel tuo dataset
delta  <- 3      # margine di errore accettabile in punti mBI
#È la scelta più difendibile nella tesi perché puoi giustificarla citando la letteratura sulla MCID del mBI 
#in pazienti post-ictus, anziché scegliere un valore arbitrario. In pratica stai dicendo: 
#voglio stimare la media del mBI con una precisione di ±3 punti, 
#che è la soglia al di sotto della quale la differenza diventa clinicamente significativa.
opt    <- 0.05    # ottimismo massimo accettabile in R²

cat(sprintf("sd_y   = %.2f\n", sd_y))
cat(sprintf("mean_y = %.2f\n", mean_y))

# ── C(i): shrinkage >= 0.9 ────────────────────────────
# R2_app = R2_adj = 0.634 (da validazione esterna)
#R2_app <- 0.796^2
R2_app <- r2_test
S_target <- 0.90
shrinkage_fn <- function(n, p, R2_app) {
  1 + (p - 2) / (n * log(1 - R2_app))
}
n_C1 <- p + 2
while (shrinkage_fn(n_C1, p, R2_app) < S_target) n_C1 <- n_C1 + 1
cat(sprintf("C(i)   - Shrinkage >= 0.90:           n = %d\n", n_C1))



# ---- C(ii): |R²app - R²adj| <= 0.05 ----
# Funzione per calcolare R²_adj dato n
R2_adj_fn <- function(n, p, R2_app) {
  (R2_app * (n - 1) - p) / (n - p - 1)
}
# Ricerca del minimo n che soddisfa il criterio
n_C2 <- p + 2   # valore minimo possibile
while (abs(R2_app - R2_adj_fn(n_C2, p, R2_app)) > opt) {
  n_C2 <- n_C2 + 1
}
cat(sprintf("C(ii) - |R²app - R²adj| <= 0.05: n = %d\n", n_C2))


# ── C(iii): MMOE <= 1.1 → n = 234 + p ──────────────────
n_C3 <- 234 + p
cat(sprintf("C(iii) - MMOE <= 1.1:                n = %d\n", n_C3))


# ── Criterio 4: Precisione sulla media dell’esito (± delta punti mBI) ─
# Richiedo che l’IC al 95% per la media abbia semi-ampiezza ≤ delta:
# SE(mean) = sd_y / sqrt(n) ≤ delta / z_(1-α/2)
alpha <- 0.05
z_975 <- qnorm(1 - alpha/2)

n_C4 <- ceiling((z_975 * sd_y / delta)^2)
cat(sprintf("Criterio 4 - Precisione ±%d punti mBI: n = %d\n", delta, n_C4))


# ── Dimensione campionaria finale secondo Riley (outcome continuo) ───
n_Riley <- max(n_C1, n_C2, n_C3, n_C4)
cat(sprintf("n finale (max criteri 1–4):           n = %d\n", n_Riley))
